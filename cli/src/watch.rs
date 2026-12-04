use std::collections::HashMap;
use std::convert::Infallible;
use std::env;
use std::error::Error;
use std::fs::{self, File, TryLockError};
use std::io::{self, IsTerminal, Write};
use std::net::SocketAddr;
use std::path::PathBuf;

use pagefind::api::SyntheticFile;
use typst::foundations::Bytes;
use typst_bundle::VirtualFs;
use typst_kit::server::{HttpBody, HttpServer};
use typst_kit::watcher::Watcher;

use crate::agda::{AgdaAnnotator, AgdaReport};
use crate::compile::{TypstReport, compile};
use crate::manifest::{MANIFEST_NAME, Manifest, find_project_root};
use crate::search::{SearchReport, index};
use crate::world::SiteWorld;

pub struct WatchReport {
    pub address: SocketAddr,
    /// The run that finished before this compile, or the last one if it failed.
    pub agda: Option<AgdaReport>,
    pub typst: TypstReport,
    /// `None` if Typst failed or the site did not change.
    pub search: Option<SearchReport>,
}

pub fn watch() -> Result<Infallible, Box<dyn Error>> {
    let directory = env::current_dir()?;
    let root = find_project_root(&directory)?;
    let output = root.join("build");
    fs::create_dir_all(&output)?;
    // Hold a lock until we exit. The lock file should never be deleted (see
    // `build`).
    let lock = File::create(output.join("watch.lock"))?;
    match lock.try_lock() {
        Ok(()) => (),
        Err(TryLockError::WouldBlock) => return Err("a watch is running".into()),
        Err(TryLockError::Error(error)) => return Err(error.into()),
    };

    let workspace = output.join("watch");
    if workspace.exists() {
        fs::remove_dir_all(&workspace)?;
    }
    fs::create_dir(&workspace)?;

    let mut world = SiteWorld::new(root, "/build/watch")?;
    let server = HttpServer::new("site.typ", None, true).map_err(String::from)?;
    let mut watcher = Watcher::new(None).map_err(String::from)?;
    let mut site = None;
    let mut agda = None;
    let mut agda_annotator = AgdaAnnotator::new(root, &workspace)?;
    // Watched before the first run starts, which can finish before the first
    // compile does.
    watcher
        .update([agda_annotator.signal()])
        .map_err(String::from)?;
    loop {
        // Either a watched file changed or agda-annotate rewrote the Agda
        // annotations. In either case, time to recompile.
        world.reset();
        // Following `typst watch`, drop anything the last ten compiles did not
        // use.
        comemo::evict(10);

        let manifest = Manifest::read(root)?;
        let sources = manifest.source_paths(root)?;
        fs::write(workspace.join("sources.txt"), sources.join("\n"))?;

        if let Some(report) = agda_annotator.update(&sources)? {
            agda = Some(report);
        }

        let (typst, files) = compile(&world)?;

        let mut paths = world.dependencies();
        paths.retain(|path| !path.starts_with(&workspace));
        paths.extend(manifest.source_directories(root)?);
        paths.push(root.join(MANIFEST_NAME));
        paths.push(agda_annotator.signal());
        watcher.update(paths).map_err(String::from)?;

        let search = match files {
            Some(files) if site.as_ref() != Some(&files) => {
                let (search, index) = index(&files)?;
                server.set_router(router(&files, index, workspace.join("types")));
                site = Some(files);
                Some(search)
            }
            _ => None,
        };
        let report = WatchReport {
            address: server.addr(),
            agda,
            typst,
            search,
        };
        let mut stdout = io::stdout();
        if stdout.is_terminal() {
            // Clear the screen and move the cursor to the top left corner.
            write!(stdout, "\x1B[2J\x1B[1;1H")?;
        }
        report.render(&mut stdout)?;
        // The screen is cleared, so repeat a failure until the next run
        // finishes.
        agda = report.agda.filter(|agda| agda.result.is_err());

        watcher.wait().map_err(String::from)?;
    }
}

fn router(
    files: &VirtualFs,
    index: Vec<SyntheticFile>,
    types: PathBuf,
) -> impl Fn(&str) -> Option<HttpBody> + Send + Sync + 'static {
    let mut site = HashMap::new();
    for (path, contents) in files {
        site.insert(path.get_with_slash().to_string(), contents.clone());
    }
    for file in index {
        let path = format!("/pagefind/{}", file.filename.display());
        site.insert(path, Bytes::new(file.contents));
    }
    move |route| {
        // agda-annotate's `types/` is read from disk. Its files are not nested,
        // so a name with no `/` cannot leave the directory unless it is `..`.
        if let Some(name) = route.strip_prefix("/types/") {
            if name.contains('/') || name == ".." {
                return None;
            }
            return Some(HttpBody::Raw(Bytes::new(fs::read(types.join(name)).ok()?)));
        }
        let contents = site.get(route)?;
        Some(if route.ends_with(".html") {
            HttpBody::Html(contents.as_str().ok()?.to_owned())
        } else {
            HttpBody::Raw(contents.clone())
        })
    }
}
