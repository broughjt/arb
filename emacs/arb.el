;;; -*- lexical-binding: t; -*-

(require 'seq)
(require 'subr-x)
(require 'treesit)

(defconst arb--project-marker "arb.toml"
  "The manifest, at the root of an arb project.")

;;; Project discovery and config

(defun arb--project-root (&optional directory)
  "Return the arb project root containing DIRECTORY.
DIRECTORY defaults to `default-directory'. Signal `user-error' when not
inside an arb project."
  (let ((root (locate-dominating-file (or directory default-directory)
                                      arb--project-marker)))
    (unless root
      (user-error "Not inside an arb project (no %s in this or any parent directory)"
                  arb--project-marker))
    (file-name-as-directory (expand-file-name root))))

;;; Calling arb

(defun arb--call (root &rest arguments)
  "Run the `arb' program in ROOT with ARGUMENTS and return its parsed JSON.
ARGUMENTS should include `--json'.  Objects are returned as alists and
arrays as lists.  Signal a `user-error' with what arb printed when it fails.

The output goes to a buffer that is never current, since `exec-path' can
be local to the buffer the command was run from, as it is with envrc."
  (let ((output (generate-new-buffer " *arb*" t)))
    (unwind-protect
        (let* ((default-directory root)
               (status (apply #'call-process "arb" nil output nil arguments)))
          (with-current-buffer output
            (unless (eq status 0)
              (user-error "%s" (string-trim (buffer-string))))
            (goto-char (point-min))
            (json-parse-buffer :object-type 'alist :array-type 'list)))
      (kill-buffer output))))

(defun arb--next-id (root)
  "Return the next free node id in ROOT."
  (car (arb--call root "next-id" "--json")))

(defun arb--toml-string-value (node)
  "Return the value of TOML string NODE, a one-line string without escapes."
  ;; The only children of such a string are its two delimiters.
  (let ((delimiter (and (string= (treesit-node-type node) "string")
                        (= (treesit-node-child-count node) 2)
                        (treesit-node-type (treesit-node-child node 0)))))
    (unless (member delimiter '("\"" "'"))
      (user-error "%s: sources must be an array of one-line strings without escapes"
                  arb--project-marker))
    (substring (treesit-node-text node t) 1 -1)))

(defun arb--source-globs (&optional root)
  "Return the source glob strings from ROOT's manifest."
  (let ((file (expand-file-name arb--project-marker
                                (or root (arb--project-root)))))
    (with-temp-buffer
      (insert-file-contents file)
      (treesit-parser-create 'toml)
      (let* ((document (treesit-buffer-root-node 'toml))
             (pair (seq-find
                    (lambda (node)
                      (and (string= (treesit-node-type node) "pair")
                           (string= (treesit-node-text
                                     (treesit-node-child node 0 t) t)
                                    "sources")))
                    (treesit-node-children document t)))
             (sources (and pair (treesit-node-child pair 1 t))))
        (when (treesit-node-check document 'has-error)
          (user-error "%s: syntax error" arb--project-marker))
        (unless (and sources (string= (treesit-node-type sources) "array"))
          (user-error "%s: sources must be an array of strings"
                      arb--project-marker))
        (mapcar #'arb--toml-string-value
                (seq-remove
                 (lambda (node) (string= (treesit-node-type node) "comment"))
                 (treesit-node-children sources t)))))))


;;; Scanning

(defvar arb--scan-file-cache (make-hash-table :test 'equal)
  "Cache of on-disk arb scans.
Keys are absolute file names.  Values are plists with `:stamp' and
`:nodes'.  The stamp is derived from file attributes, so saved files are
rescanned lazily while unchanged files are reused across project scans.")

(defvar-local arb--buffer-scan-cache nil
  "Buffer-local cache of tree-sitter scan data.
Invalidated by `buffer-chars-modified-tick'.  This is for point-local
commands that repeatedly ask about the current buffer; project-wide scans
use `arb--scan-file-cache' because they read from disk.")

(defun arb-clear-cache ()
  "Clear arb's in-memory scan caches."
  (interactive)
  (clrhash arb--scan-file-cache)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (setq arb--buffer-scan-cache nil)))
  (message "arb: cleared scan caches"))

(defun arb--file-stamp (file)
  "Return a cache stamp for FILE based on its file attributes."
  (let ((attrs (file-attributes file)))
    (unless attrs
      (user-error "No such file: %s" file))
    (list (file-attribute-modification-time attrs)
          (file-attribute-size attrs))))

(defun arb--normalize (string)
  "Collapse whitespace in STRING for display."
  (replace-regexp-in-string "[ \t\n]+" " " (string-trim string)))

(defun arb--treesit-root ()
  "Return the Typst tree-sitter root node for the current buffer."
  (unless (treesit-parser-list nil 'typst t)
    (treesit-parser-create 'typst))
  (treesit-buffer-root-node 'typst))

(defun arb--treesit-walk (node fn)
  "Call FN on NODE and every descendant."
  (funcall fn node)
  (dotimes (i (treesit-node-child-count node))
    (arb--treesit-walk (treesit-node-child node i) fn)))

(defun arb--treesit-named-children (node)
  "Return NODE's named children."
  (treesit-node-children node t))

(defun arb--treesit-node-text (node)
  "Return NODE's source text without text properties."
  (treesit-node-text node t))

(defun arb--treesit-string-value (node)
  "Return the unquoted source value of Typst string NODE."
  (when (and node (string= (treesit-node-type node) "string"))
    (let ((text (arb--treesit-node-text node)))
      (if (and (>= (length text) 2)
               (eq (aref text 0) ?\")
               (eq (aref text (1- (length text))) ?\"))
          (substring text 1 -1)
        text))))

(defun arb--treesit-content-text (node)
  "Return the source text inside Typst content NODE's outer brackets."
  (when (and node (string= (treesit-node-type node) "content"))
    (let ((text (arb--treesit-node-text node)))
      (if (and (>= (length text) 2)
               (eq (aref text 0) ?\[)
               (eq (aref text (1- (length text))) ?\]))
          (substring text 1 -1)
        text))))

(defun arb--treesit-call-head (call)
  "Return CALL's innermost function-call header.
For a Typst body application like `subnode(...)[body]', the outer `call'
has the header call as its item and the body content as a later child."
  (let ((item (treesit-node-child-by-field-name call "item")))
    (if (and item (string= (treesit-node-type item) "call"))
        (arb--treesit-call-head item)
      call)))

(defun arb--treesit-call-name (call)
  "Return CALL's callee name as source text, or nil."
  (let* ((head (arb--treesit-call-head call))
         (item (treesit-node-child-by-field-name head "item")))
    (when item
      (arb--treesit-node-text item))))

(defun arb--treesit-call-group (call)
  "Return CALL's argument group node, or nil."
  (let ((head (arb--treesit-call-head call)))
    (seq-find (lambda (child) (string= (treesit-node-type child) "group"))
              (arb--treesit-named-children head))))

(defun arb--treesit-call-body (call)
  "Return CALL's trailing content body node, or nil.
This is the `[body]' in `#subnode(...)[body]' or `#link-node(...)[body]',
not a positional content argument inside the parenthesized group."
  (let ((head (arb--treesit-call-head call)))
    (seq-find (lambda (child)
                (and (string= (treesit-node-type child) "content")
                     (>= (treesit-node-start child) (treesit-node-end head))))
              (arb--treesit-named-children call))))

(defun arb--treesit-arguments (call)
  "Return the named syntax nodes inside CALL's parenthesized argument group."
  (when-let* ((group (arb--treesit-call-group call)))
    (seq-filter (lambda (child)
                  (not (string= (treesit-node-type child) "tagged")))
                (arb--treesit-named-children group))))

(defun arb--treesit-named-argument (call name)
  "Return the value node for CALL's named argument NAME, or nil."
  (when-let* ((group (arb--treesit-call-group call)))
    (seq-some (lambda (child)
                (when (string= (treesit-node-type child) "tagged")
                  (let ((field (treesit-node-child-by-field-name child "field")))
                    (when (and field (string= (arb--treesit-node-text field) name))
                      (seq-find (lambda (grandchild)
                                  (not (treesit-node-eq grandchild field)))
                                (arb--treesit-named-children child))))))
              (arb--treesit-named-children group))))

(defun arb--treesit-string-argument (call name)
  "Return CALL's named string argument NAME, or nil."
  (arb--treesit-string-value (arb--treesit-named-argument call name)))

(defun arb--treesit-tags-argument (call)
  "Return CALL's `tags: (...)' string values, or nil when absent."
  (when-let* ((tags-node (arb--treesit-named-argument call "tags")))
    (let (tags)
      (arb--treesit-walk
       tags-node
       (lambda (node)
         (when (string= (treesit-node-type node) "string")
           (push (arb--treesit-string-value node) tags))))
      (nreverse tags))))

(defun arb--treesit-node-plist (call kind &optional file)
  "Build an arb node plist for Typst CALL of KIND in FILE."
  (let* ((args (arb--treesit-arguments call))
         (id (arb--treesit-string-value (nth 0 args)))
         (title-node (nth 1 args))
         (title (and title-node
                     (arb--normalize
                      (arb--treesit-content-text title-node))))
         (taxon (or (arb--treesit-string-argument call "taxon") "note"))
         (tags (arb--treesit-tags-argument call))
         (supersedes (arb--treesit-string-argument call "supersedes"))
         (head (arb--treesit-call-head call))
         (plist (list :id id :title title :taxon taxon :tags tags
                      :file file :pos (treesit-node-start head) :kind kind)))
    (when supersedes
      (setq plist (plist-put plist :supersedes supersedes)))
    plist))

(defun arb--treesit-node-calls ()
  "Return Typst calls that define arb nodes in the current buffer."
  (let (calls)
    (arb--treesit-walk
     (arb--treesit-root)
     (lambda (node)
       (when (string= (treesit-node-type node) "call")
         (let ((name (arb--treesit-call-name node)))
           (cond
            ((string= name "node.with")
             (push (cons node 'note) calls))
            ((and (string= name "subnode")
                  (arb--treesit-call-body node))
             (push (cons node 'subnode) calls)))))))
    (nreverse calls)))

(defun arb--buffer-scan-data ()
  "Return cached node/link range data for the current buffer."
  (let ((tick (buffer-chars-modified-tick)))
    (if (and arb--buffer-scan-cache
             (eq tick (plist-get arb--buffer-scan-cache :tick)))
        arb--buffer-scan-cache
      (let ((file buffer-file-name)
            node-ranges
            link-ranges)
        (arb--treesit-walk
         (arb--treesit-root)
         (lambda (node)
           (when (string= (treesit-node-type node) "call")
             (let ((name (arb--treesit-call-name node)))
               (cond
                ((string= name "link-node")
                 (let* ((head (arb--treesit-call-head node))
                        (args (arb--treesit-arguments node))
                        (id (arb--treesit-string-value (car args))))
                   (when id
                     (push (list :id id
                                 :start (treesit-node-start head)
                                 :end (treesit-node-end node))
                           link-ranges))))
                ((or (string= name "node.with")
                     (and (string= name "subnode")
                          (arb--treesit-call-body node)))
                 (let* ((kind (if (string= name "node.with") 'note 'subnode))
                        (plist (arb--treesit-node-plist node kind file))
                        (head (arb--treesit-call-head node))
                        (start (treesit-node-start head))
                        (end (if (eq kind 'note)
                                 (point-max)
                               (treesit-node-end node))))
                   (push (list :node plist :start start :end end)
                         node-ranges))))))))
        (setq arb--buffer-scan-cache
              (list :tick tick
                    :node-ranges (nreverse node-ranges)
                    :link-ranges (nreverse link-ranges)))))))

(defun arb--scan-file-uncached (file)
  "Return the list of node plists defined in FILE without consulting caches."
  (with-temp-buffer
    (insert-file-contents file)
    (let (nodes)
      (dolist (entry (arb--treesit-node-calls))
        (pcase-let ((`(,call . ,kind) entry))
          (push (arb--treesit-node-plist call kind file) nodes)))
      (nreverse nodes))))

(defun arb--scan-file (file)
  "Return the list of node plists defined in FILE.
Results are cached per file and invalidated when FILE's modification time
or size changes.  The returned plists describe the on-disk contents; unsaved
buffer edits are intentionally not reflected in this project-wide cache."
  (let* ((file (expand-file-name file))
         (stamp (arb--file-stamp file))
         (cached (gethash file arb--scan-file-cache)))
    (if (equal stamp (plist-get cached :stamp))
        (plist-get cached :nodes)
      (let ((nodes (arb--scan-file-uncached file)))
        (puthash file (list :stamp stamp :nodes nodes) arb--scan-file-cache)
        nodes))))

(defun arb--glob->regexp (glob)
  "Translate a restricted shell GLOB into an anchored regexp over full paths.
`**' matches any number of path components (including none); `*' matches a
run of non-slash characters; `?' matches one non-slash character. Other
characters are matched literally."
  (let ((out "")
        (i 0)
        (n (length glob)))
    (while (< i n)
      (let ((c (aref glob i)))
        (cond
         ((and (eq c ?*) (< (1+ i) n) (eq (aref glob (1+ i)) ?*))
          ;; `**/' collapses an optional run of directories; a trailing `**'
          ;; matches the rest of the path.
          (cond
           ((and (< (+ i 2) n) (eq (aref glob (+ i 2)) ?/))
            (setq out (concat out "\\(?:.*/\\)?")
                  i (+ i 3)))
           (t (setq out (concat out ".*")
                    i (+ i 2)))))
         ((eq c ?*) (setq out (concat out "[^/]*") i (1+ i)))
         ((eq c ??) (setq out (concat out "[^/]") i (1+ i)))
         (t (setq out (concat out (regexp-quote (char-to-string c)))
                  i (1+ i))))))
    (concat "\\`" out "\\'")))

(defun arb--expand-glob (glob)
  "Expand absolute GLOB to a list of matching files.
Unlike `file-expand-wildcards', this supports `**' as a recursive
wildcard matching any number of intervening directories. The `arb'
program expands these same globs with Rust's `glob' crate, so the two
must agree on `**'."
  (if (not (string-match-p "\\*\\*" glob))
      (file-expand-wildcards glob t)
    ;; Walk the tree from the static prefix (everything before the first
    ;; wildcard) and keep the files whose full path matches the glob.
    (let ((base (file-name-directory
                 (substring glob 0 (string-match "[*?]" glob))))
          (regexp (arb--glob->regexp glob)))
      (when (file-directory-p base)
        (seq-filter (lambda (file) (string-match-p regexp file))
                    (directory-files-recursively base ".*"))))))

(defun arb--source-files (&optional root)
  "Return the list of note source files to scan for ROOT.
Source globs are read from the manifest.  Hidden files and files in hidden
directories are left out, as the `arb' program leaves them out."
  (let ((root (arb--project-root root)))
    (delete-dups
     (sort
      (seq-remove
       (lambda (file)
         (string-match-p "\\(?:\\`\\|/\\)\\." (file-relative-name file root)))
       (apply #'append
              (mapcar (lambda (glob)
                        (arb--expand-glob (expand-file-name glob root)))
                      (arb--source-globs root))))
      #'string<))))

(defun arb-nodes (&optional root)
  "Scan all note sources and return a flat list of node plists.
Each plist has :id, :title, :taxon, :file, :pos, and :kind."
  (apply #'append (mapcar #'arb--scan-file (arb--source-files root))))

;;; Completion

(defun arb--candidate (node)
  "Return the completion candidate string for NODE.
The visible text is the title; the id, taxon, and tags are appended as
an `invisible' suffix. The characters stay in the string, so completion
styles match on them (type an id, taxon, or tag to narrow) and the hash
lookup resolves, but the minibuffer hides text carrying a non-nil
`invisible' property, so the displayed list stays titles only. Including
the id makes every candidate unique, which is why identically-titled
nodes no longer need a visible \"(id)\" suffix to disambiguate."
  (let ((title (plist-get node :title))
        (id (plist-get node :id))
        (taxon (plist-get node :taxon))
        (tags (plist-get node :tags)))
    (concat title
            (propertize (concat " " id " " taxon
                                (and tags (concat " " (string-join tags " "))))
                        'invisible t))))

(defun arb--candidate-table (&optional root)
  "Return a hash table mapping candidate strings to node plists for ROOT.
See `arb--candidate' for the candidate format."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (node (arb-nodes root))
      (puthash (arb--candidate node) node table))
    table))

(defun arb--affixation-function (table &optional root)
  "Return an affixation function over TABLE: taxon prefix, file suffix."
  (let ((root (arb--project-root root)))
    (lambda (candidates)
      (mapcar
       (lambda (candidate)
         (let* ((node (gethash candidate table))
                (taxon (plist-get node :taxon))
                (file (file-relative-name (plist-get node :file) root)))
           (list candidate
                 (propertize (format "%-11s " taxon)
                             'face 'completions-annotations)
                 (propertize (concat "  " file)
                             'face 'completions-annotations))))
       candidates))))

(defun arb--read-node (prompt &optional initial-input)
  "Prompt with PROMPT for a node and return its plist.
When INITIAL-INPUT is non-nil, prefill the minibuffer with it."
  (let* ((root (arb--project-root))
         (table (arb--candidate-table root))
         (affix (arb--affixation-function table root))
         (collection
          (lambda (string predicate action)
            (if (eq action 'metadata)
                `(metadata (category . arb-node)
                           (affixation-function . ,affix))
              (complete-with-action action table string predicate))))
         (choice (completing-read prompt collection nil t initial-input)))
    (gethash choice table)))

(defun arb--visit (node)
  "Visit NODE's file and move point to its definition."
  (find-file (plist-get node :file))
  (goto-char (plist-get node :pos)))

(defun arb--link-id-at-point ()
  "Return the target id of the `#link-node' at point, or nil.
Looks for a cached tree-sitter `link-node' range enclosing point first, then
falls back to the nearest link beginning before point."
  (save-excursion
    (save-restriction
      (widen)
      (let ((target (point))
            (containing nil)
            (containing-width nil)
            (previous nil)
            (previous-start -1))
        (dolist (range (plist-get (arb--buffer-scan-data) :link-ranges))
          (let ((id (plist-get range :id))
                (start (plist-get range :start))
                (end (plist-get range :end)))
            (when id
              (when (and (<= start target) (<= target end))
                (let ((width (- end start)))
                  (when (or (not containing-width) (< width containing-width))
                    (setq containing id
                          containing-width width))))
              (when (and (<= start target) (> start previous-start))
                (setq previous id
                      previous-start start)))))
        (or containing previous)))))

(defun arb--node-at-point ()
  "Return the plist of the innermost node or subnode enclosing point.
A top-level `node.with' is the file root fallback; each `#subnode(...)[...]'
encloses its declaration through the end of its body."
  (save-excursion
    (save-restriction
      (widen)
      (let ((target (point))
            (root nil)
            (best nil)
            (best-beg -1))
        (dolist (range (plist-get (arb--buffer-scan-data) :node-ranges))
          (let* ((plist (plist-get range :node))
                 (kind (plist-get plist :kind))
                 (beg (plist-get range :start))
                 (end (plist-get range :end)))
            (cond
             ((eq kind 'note)
              (unless root
                (setq root plist)))
             ((and (<= beg target) (<= target end) (> beg best-beg))
              (setq best plist
                    best-beg beg)))))
        (or best root)))))


;;; Versioning

(defun arb--node-by-id (id &optional root)
  "Return the node plist for ID in ROOT, or nil."
  (seq-find (lambda (node) (equal (plist-get node :id) id))
            (arb-nodes (or root (arb--project-root)))))

(defun arb--file-in-directory-p (file directory)
  "Return non-nil when FILE is in DIRECTORY."
  (file-in-directory-p (file-truename file) (file-truename directory)))

(defun arb--barb-source-root (root)
  "Return Barb's source directory in ROOT."
  (file-name-as-directory (expand-file-name "subtrees/barb/source" root)))

(defun arb--barb-module-path (live-file root)
  "Return the Agda module path for LIVE-FILE under Barb source."
  (let* ((relative (file-relative-name live-file (arb--barb-source-root root)))
         (without-ext (replace-regexp-in-string "\\.lagda\\.typ\\'" "" relative)))
    (replace-regexp-in-string "/" "." without-ext)))

(defun arb--version-files (file root)
  "Return the files `arb version-node' may write for a node in FILE.
For a Barb source these are FILE, its Scratch mirror and Barb.lagda.typ."
  (let ((source (arb--barb-source-root root)))
    (if (arb--file-in-directory-p file source)
        (list file
              (expand-file-name (file-relative-name file source)
                                (expand-file-name "Scratch" source))
              (expand-file-name "Barb.lagda.typ" source))
      (list file))))

(defun arb-version-node (node)
  "Create the next version of NODE with `arb version-node' and visit it.
The program works on saved files, so first save the buffers visiting the
files it may write, without asking, and revert them afterwards."
  (interactive (list (arb--read-node "Version node: ")))
  (let* ((root (arb--project-root))
         (old-id (plist-get node :id))
         (files (arb--version-files (plist-get node :file) root))
         (buffers (delq nil (mapcar #'find-buffer-visiting files))))
    (dolist (buffer buffers)
      (with-current-buffer buffer
        (when (buffer-modified-p)
          (let ((make-backup-files nil))
            (save-buffer)))))
    (let ((id (alist-get 'id (arb--call root "version-node" "--json" old-id))))
      (dolist (buffer buffers)
        (with-current-buffer buffer
          (revert-buffer t t t)))
      (arb--visit (or (arb--node-by-id id root)
                      (error "Could not find the new node %s" id)))
      (message "arb: created %s superseding %s" id old-id))))

;;; Commands

(defun arb-find-note ()
  "Select a node and visit its definition."
  (interactive)
  (arb--visit (arb--read-node "Find node: ")))

(defun arb-insert-node ()
  "Select a node and insert a `#link-node' to it at point.
With an active region, use it as the link description; if the region
matches the node title (or there is no region), insert the wiki-style
bare `#link-node(\"id\")'."
  (interactive)
  (let* ((region (when (use-region-p)
                   (buffer-substring-no-properties
                    (region-beginning) (region-end))))
         (initial-input (and region (arb--normalize region)))
         (node (arb--read-node "Insert link to node: " initial-input))
         (id (plist-get node :id))
         (title (plist-get node :title))
         (description (and region (not (string= region title)) region)))
    (when (use-region-p)
      (delete-region (region-beginning) (region-end)))
    (insert (if description
                (format "#link-node(\"%s\")[%s]" id description)
              (format "#link-node(\"%s\")" id)))))

(defun arb-goto-note-at-point ()
  "Follow the `#link-node' at point to its definition."
  (interactive)
  (let ((id (arb--link-id-at-point)))
    (unless id
      (user-error "No #link-node at point"))
    (let ((node (seq-find (lambda (n) (equal (plist-get n :id) id))
                          (arb-nodes (arb--project-root)))))
      (unless node
        (user-error "No node with id %s" id))
      (arb--visit node))))

(defun arb-new-note (title)
  "Create a new note under notes/ titled TITLE and visit it."
  (interactive "sNote title: ")
  (let* ((root (arb--project-root))
         (new (arb--call root "new" "note" "--json" "--" title)))
    (find-file (expand-file-name (alist-get 'path new) root))
    (goto-char (point-max))))

(defun arb-insert-subnode (title)
  "Insert a `#subnode' skeleton titled TITLE at point, with a fresh id.
Leave the initial body line unindented so literate Agda code blocks can stay
flush-left; prose can still be indented manually or by `typst-ts-mode'."
  (interactive "sSubnode title: ")
  (let ((id (arb--next-id (arb--project-root))))
    (insert (format "#subnode(\"%s\", [%s])[\n\n]\n" id title))
    (forward-line -2)
    (end-of-line)))

(defun arb-new-barb-module (module)
  "Create the Barb module node for the Agda MODULE and visit it.
Prompt with the current live Barb module's parent namespace as initial input.
Leave point on the blank line after the module declaration, where the
imports go.  The new module is not added to Barb.lagda.typ."
  (interactive
   (let* ((root (arb--project-root))
          (file buffer-file-name)
          (current (and file
                        (string-match-p "\\.lagda\\.typ\\'" file)
                        (arb--file-in-directory-p
                         file (arb--barb-source-root root))
                        (arb--barb-module-path file root)))
          (namespace (and current
                          (string-match "\\`\\(.*\\.\\)[^.]+\\'" current)
                          (match-string 1 current))))
     (list (read-string "Barb module: " namespace))))
  (let* ((root (arb--project-root))
         (new (arb--call root "new" "module" "--json" "--" module)))
    (find-file (expand-file-name (alist-get 'path new) root))
    (goto-char (point-min))
    (re-search-forward "^module .* where\n")))

;;; Indentation

(defconst arb--raw-block-indent-rule
  '((node-is "raw_blck") column-0 0)
  "Tree-sitter indentation rule that keeps Typst raw blocks at column zero.")

(defun arb-flush-raw-blocks-in-lagda ()
  "Keep raw blocks flush-left in `.lagda.typ' buffers of arb projects.

Agda's layout checker sees the contents of every Typst raw block in a
`.lagda.typ' file.  Top-level declarations from different blocks must start
in the same column, so code blocks should stay at column zero even when they
occur inside indented `#subnode' prose.  This prepends a buffer-local
`raw_blck' indentation rule while leaving prose, math, lists, and theorem
bodies on the normal `typst-ts-indent-offset' path."
  (when (and buffer-file-name
             (string-match-p "\\.lagda\\.typ\\'" buffer-file-name)
             (locate-dominating-file buffer-file-name arb--project-marker))
    (setq-local
     treesit-simple-indent-rules
     (mapcar
      (lambda (entry)
        (if (and (eq (car entry) 'typst)
                 (not (member arb--raw-block-indent-rule (cdr entry))))
            (cons 'typst (cons arb--raw-block-indent-rule (cdr entry)))
          entry))
      treesit-simple-indent-rules))))

(add-hook 'typst-ts-mode-hook #'arb-flush-raw-blocks-in-lagda)

(provide 'arb)
