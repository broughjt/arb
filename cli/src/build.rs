use std::env;
use std::error::Error;
use std::fs::{self, File};

use crate::agda::{AgdaReport, annotate};
use crate::manifest::{Manifest, find_project_root};

pub struct BuildReport {
    pub agda: AgdaReport,
}

impl BuildReport {
    pub fn succeeded(&self) -> bool {
        self.agda.result.is_ok()
    }
}

pub fn build() -> Result<BuildReport, Box<dyn Error>> {
    let directory = env::current_dir()?;
    let root = find_project_root(&directory)?;
    let output = root.join("build");
    fs::create_dir_all(&output)?;
    // Wait for any other build to finish by grabbing a lock on the `build.lock`
    // file. It is important that the lock file is not deleted on `arb clean` or
    // otherwise. Locks are tied to the file itself (its inode), not to its
    // path, and so if the file is deleted, a different process can come along,
    // see that nothing is there, and take a lock on a new file it creates.
    let lock = File::create(output.join("build.lock"))?;
    lock.lock()?;

    // Read the sources only once we hold the lock, since they may change while
    // we wait for it.
    let sources = Manifest::read(root)?.source_paths(root)?;

    let workspace = output.join("build");
    if workspace.exists() {
        fs::remove_dir_all(&workspace)?;
    }
    fs::create_dir(&workspace)?;
    fs::write(workspace.join("sources.txt"), sources.join("\n"))?;

    let agda = annotate(root, &workspace, &sources)?;
    Ok(BuildReport { agda })
}
