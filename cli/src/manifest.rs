use std::error::Error;
use std::fs;
use std::path::{Path, PathBuf};

use glob::{MatchOptions, Pattern};
use serde::Deserialize;

const MANIFEST_NAME: &str = "arb.toml";

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Manifest {
    sources: Vec<String>,
}

/// Find the nearest directory at or above `start` that contains a manifest
/// file.
pub fn find_project_root(start: &Path) -> Result<&Path, Box<dyn Error>> {
    start
        .ancestors()
        .find(|directory| directory.join(MANIFEST_NAME).is_file())
        .ok_or("no arb.toml in this directory or above it".into())
}

impl Manifest {
    pub fn read(root: &Path) -> Result<Self, Box<dyn Error>> {
        let text = fs::read_to_string(root.join(MANIFEST_NAME))?;
        Ok(toml::from_str(&text)?)
    }

    /// Expand the source globs into a list of paths relative to `root`. We
    /// want relative paths because Typst considers everything relative to a
    /// project root, so /home/user/.../file.typ would resolve against the
    /// project root, not the root of the filesystem.
    pub fn source_paths(&self, root: &Path) -> Result<Vec<PathBuf>, Box<dyn Error>> {
        let options = MatchOptions {
            require_literal_separator: true,
            require_literal_leading_dot: true,
            ..MatchOptions::new()
        };
        let escaped_root = Pattern::escape(root.to_str().ok_or("the project path is not UTF-8")?);
        let mut paths = Vec::new();
        for source in &self.sources {
            let matches = glob::glob_with(&format!("{escaped_root}/{source}"), options)?;
            for path in matches {
                paths.push(path?.strip_prefix(root)?.to_path_buf());
            }
        }
        paths.sort();
        paths.dedup();
        Ok(paths)
    }
}
