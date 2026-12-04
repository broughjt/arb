use std::env;
use std::error::Error;
use std::path::{Path, PathBuf};

use typst::diag::{FileError, FileResult, PackageError};
use typst::foundations::{Bytes, Datetime, Duration, IntoValue};
use typst::syntax::{FileId, RootedPath, Source, VirtualPath, VirtualRoot};
use typst::text::{Font, FontBook};
use typst::utils::LazyHash;
use typst::{Feature, Library, LibraryExt, World};
use typst_kit::datetime::Time;
use typst_kit::diagnostics::DiagnosticWorld;
use typst_kit::files::{FileLoader, FileStore, FsRoot};
use typst_kit::fonts::{self, FontStore};
use typst_kit::packages::FsPackages;

pub struct SiteWorld {
    library: LazyHash<Library>,
    fonts: FontStore,
    files: FileStore<SiteFiles>,
    main: FileId,
    now: Time,
}

impl SiteWorld {
    // The `state` argument is the relative path, with respect to the project
    // root, of the directory containing the generated inputs
    // (e.g. `/build/build`).
    pub fn new(root: &Path, state: &str) -> Result<Self, Box<dyn Error>> {
        let inputs = [("state".into(), state.into_value())];
        let library = Library::builder()
            .with_inputs(inputs.into_iter().collect())
            .with_features([Feature::Html, Feature::Bundle].into_iter().collect())
            .build();
        let mut fonts = FontStore::new();
        fonts.extend(fonts::embedded());
        let local = env::var_os("TYPST_PACKAGE_PATH").ok_or("TYPST_PACKAGE_PATH is not set")?;
        let cache =
            env::var_os("TYPST_PACKAGE_CACHE_PATH").ok_or("TYPST_PACKAGE_CACHE_PATH is not set")?;
        let files = FileStore::new(SiteFiles {
            project: FsRoot::new(root.to_path_buf()),
            packages: [FsPackages::new(local), FsPackages::new(cache)],
        });
        let main = RootedPath::new(VirtualRoot::Project, VirtualPath::new("site.typ")?).intern();
        Ok(Self {
            library: LazyHash::new(library),
            fonts,
            files,
            main,
            now: Time::system(),
        })
    }

    pub fn reset(&mut self) {
        self.files.reset();
        self.now.reset();
    }

    pub fn dependencies(&mut self) -> Vec<PathBuf> {
        let (files, ids) = self.files.dependencies();
        ids.filter_map(|id| files.root(id)?.resolve(id.vpath()).ok())
            .collect()
    }
}

impl World for SiteWorld {
    fn library(&self) -> &LazyHash<Library> {
        &self.library
    }

    fn book(&self) -> &LazyHash<FontBook> {
        self.fonts.book()
    }

    fn main(&self) -> FileId {
        self.main
    }

    fn source(&self, id: FileId) -> FileResult<Source> {
        self.files.source(id)
    }

    fn file(&self, id: FileId) -> FileResult<Bytes> {
        self.files.file(id)
    }

    fn font(&self, index: usize) -> Option<Font> {
        self.fonts.font(index)
    }

    fn today(&self, offset: Option<Duration>) -> Option<Datetime> {
        self.now.today(offset)
    }
}

impl DiagnosticWorld for SiteWorld {
    fn name(&self, id: FileId) -> String {
        match id.root() {
            VirtualRoot::Project => id.vpath().get_without_slash().into(),
            VirtualRoot::Package(spec) => format!("{spec}{}", id.vpath().get_with_slash()),
        }
    }
}

/// Files for the project and the directories of the two packages directories we
/// use (i.e. `TYPST_PACKAGE_PATH` and `TYPST_PACKAGE_CACHE_PATH`, see
/// flake.nix). We can just hardcode these and so we can just avoid needing any
/// download code at all. Nice!
struct SiteFiles {
    project: FsRoot,
    packages: [FsPackages; 2],
}

impl SiteFiles {
    /// The directory that holds the file, or `None` for a package we do not
    /// have.
    fn root(&self, id: FileId) -> Option<FsRoot> {
        match id.root() {
            VirtualRoot::Project => Some(self.project.clone()),
            VirtualRoot::Package(spec) => self
                .packages
                .iter()
                .find_map(|packages| packages.obtain(spec)),
        }
    }
}

impl FileLoader for SiteFiles {
    fn load(&self, id: FileId) -> FileResult<Bytes> {
        let VirtualRoot::Package(spec) = id.root() else {
            return self.project.load(id.vpath());
        };
        self.root(id)
            .ok_or_else(|| FileError::Package(PackageError::NotFound(spec.clone())))?
            .load(id.vpath())
    }
}
