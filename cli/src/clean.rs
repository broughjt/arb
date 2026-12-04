use std::env;
use std::error::Error;
use std::fs::{self, File, TryLockError};

use crate::manifest::find_project_root;

pub fn clean() -> Result<(), Box<dyn Error>> {
    let directory = env::current_dir()?;
    let root = find_project_root(&directory)?;
    let output = root.join("build");
    if !output.exists() {
        return Ok(());
    }

    // Both locks are held until we return. The lock files are never deleted
    // (see `build`).
    let build_lock = File::create(output.join("build.lock"))?;
    match build_lock.try_lock() {
        Ok(()) => (),
        Err(TryLockError::WouldBlock) => return Err("a build is running".into()),
        Err(TryLockError::Error(error)) => return Err(error.into()),
    };
    let watch_lock = File::create(output.join("watch.lock"))?;
    match watch_lock.try_lock() {
        Ok(()) => (),
        Err(TryLockError::WouldBlock) => return Err("a watch is running".into()),
        Err(TryLockError::Error(error)) => return Err(error.into()),
    };

    for name in ["site", "build", "watch"] {
        let path = output.join(name);
        if path.exists() {
            fs::remove_dir_all(path)?;
        }
    }

    Ok(())
}
