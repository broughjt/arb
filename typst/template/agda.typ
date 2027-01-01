#import "model.typ": node-href, node-taxon

// A token is plain text, a span, or a link to the definition of the name it
// refers to. `module-nodes` maps a module's name to the id of its module node,
// whose page transcludes every block of the module, so that each definition
// has an anchor there. A definition in a module without a node (a builtin, say)
// gets a `data-agda-def` attribute instead, from which the popover finds its
// type.
#let render-agda-token(module-nodes, token) = {
  let classes = token.at("a", default: ())
  let attrs = if classes.len() > 0 { (class: classes.join(" ")) } else { (:) }
  let definition = token.at("d", default: none)

  // Bound variables are not linked: they have no type to show, and a node that
  // transcludes only part of a module might not contain their binder.
  if definition == none or "Bound" in classes {
    return if attrs.len() == 0 { token.s } else {
      html.elem("span", attrs: attrs, token.s)
    }
  }

  // Positions are unique only within a module, and a page can hold blocks of
  // several modules. A position of 1 refers to the module itself.
  let (module, position) = definition
  let anchor = module + "-" + str(position)
  if token.at("def", default: false) {
    attrs.insert("id", anchor)
  }

  let node-id = module-nodes.at(module, default: none)
  if node-id != none {
    let fragment = if position > 1 { "#" + anchor }
    attrs.insert("href", node-href(node-id) + fragment)
    html.elem("a", attrs: attrs, token.s)
  } else {
    if position > 1 {
      attrs.insert("data-agda-def", anchor)
    }
    html.elem("span", attrs: attrs, token.s)
  }
}

// Returns a dictionary from module name to a dictionary from the trimmed text
// of each of the module's blocks to the rendered content of the blocks with
// that text, in the order of the file. Nearly always there is one.
//
// Blocks are rendered here, once each, and not in the show rule, because the
// result is passed to every page's render: Typst hashes content cheaply, but
// would hash the token dictionaries structurally at each call.
//
// This is a separate function from `collect-agda-blocks` so that it is
// memoized on its two small arguments. That function reruns whenever the site
// changes, but `module-nodes` rarely changes with it. It takes the path, not
// the decoded annotations, because those are too large to hash.
#let _render-agda-blocks(annotations-path, module-nodes) = {
  let modules = (:)
  for (name, annotations) in json(annotations-path) {
    let blocks = (:)
    for tokens in annotations.blocks {
      let text = tokens.map(token => token.s).join().trim()
      let rendered = html.pre(class: "Agda", html.code(
        tokens.map(token => render-agda-token(module-nodes, token)).join(),
      ))
      blocks.insert(text, blocks.at(text, default: ()) + (rendered,))
    }
    modules.insert(name, blocks)
  }
  modules
}

// Returns a dictionary from the id of each node in an Agda module to the
// rendered blocks of that module, keyed by their text, each an array. A node
// belongs to the module whose source file it is in.
#let collect-agda-blocks(site, annotations-path) = {
  let path-modules = (:)
  for (name, annotations) in json(annotations-path) {
    path-modules.insert(annotations.path, name)
  }

  let node-modules = (:)
  let module-nodes = (:)
  for (id, node) in site.nodes {
    let module = path-modules.at(node.path, default: none)
    if module == none { continue }
    node-modules.insert(id, module)
    if node-taxon(node) == "module" {
      if module in module-nodes {
        panic(
          "two module nodes in " + node.path + ": "
            + module-nodes.at(module) + " and " + id,
        )
      }
      module-nodes.insert(module, id)
    }
  }
  for name in path-modules.values() {
    if name not in module-nodes {
      panic("no module node for the Agda module " + name)
    }
  }

  let modules = _render-agda-blocks(annotations-path, module-nodes)
  node-modules.pairs().map(((id, module)) => (id, modules.at(module))).to-dict()
}

// The counters that tell blocks with the same text apart: how many times the
// body of a node has been rendered, and how many blocks with a given text
// those renderings have held.
#let _agda-bodies(id) = counter("arb-agda-body:" + id)
#let _agda-occurrences(id, text) = counter("arb-agda-block:" + id + ":" + text)

// Whether some text is that of several blocks of the module, given the blocks
// of one of its nodes.
#let has-repeated-agda-blocks(blocks) = blocks.values().any(found => found.len() > 1)

// Counts one rendering of the body of the node `id`. It goes before the body
// wherever the body is rendered, and is nothing unless the node's module has
// blocks with the same text.
#let count-agda-body(id, blocks) = if has-repeated-agda-blocks(blocks) {
  _agda-bodies(id).step()
}

// The body of the show rule for Agda raw blocks, given the id of the node
// whose body the block is in and the blocks of that node's module. A block
// without annotations is left as it is, which happens when the annotations
// are older than the source.
//
// Blocks are matched with their annotations by text. When several blocks of a
// module have the same text, they are matched in order, which is sound only
// if one node's body holds all of them: a body is always rendered whole, so
// its blocks with that text come in the order of the file, over and over. A
// subnode's page shows the subnode's blocks without the rest of the file, so
// blocks with the same text in two nodes of a module cannot be told apart,
// and the check below refuses them.
#let render-agda-block(id, blocks, it) = {
  let text = it.text.trim()
  let found = blocks.at(text, default: ())
  if found.len() == 0 {
    it
  } else if found.len() == 1 {
    found.first()
  } else {
    let occurrences = _agda-occurrences(id, text)
    context {
      let bodies = _agda-bodies(id).final().first()
      if occurrences.final().first() != bodies * found.len() {
        panic(
          "the Agda module of node " + id + " has " + str(found.len())
            + " blocks with the same text, and they are not all in the body "
            + "of that node: blocks are matched with their annotations by "
            + "text, and those with the same text by their order in one body",
        )
      }
      found.at(calc.rem(occurrences.get().first(), found.len()))
    }
    occurrences.step()
  }
}
