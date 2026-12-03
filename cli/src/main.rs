mod manifest;

use std::env;
use std::fs::{self, File};
use std::path::{Path, PathBuf};
use std::process::ExitCode;

use anyhow::{Context, Result};
use clap::{Parser, Subcommand};

use crate::manifest::{Manifest, find_project_root};

fn main() -> ExitCode {
    let result = match Arguments::parse().command {
        Command::Build => build(),
        Command::Watch => unimplemented!("arb watch"),
        Command::Clean => unimplemented!("arb clean"),
    };
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("arb: {error:#}");
            ExitCode::FAILURE
        }
    }
}

fn build() -> Result<()> {
    let directory = env::current_dir()?;
    let root = find_project_root(&directory)?;
    let output = root.join("build");
    fs::create_dir_all(&output).context("build")?;
    // Wait for any other build to finish by grabbing a lock on the `build.lock`
    // file. It is important that the lock file is not deleted on `arb clean` or
    // otherwise. Locks are tied to the file itself (its inode), not to its
    // path, and so if the file is deleted, a different process can come along,
    // see that nothing is there, and take a lock on a new file it creates.
    let lock = File::create(output.join("build.lock")).context("build/build.lock")?;
    lock.lock().context("build/build.lock")?;

    // Read the sources only once we hold the lock, since they may change while
    // we wait for it.
    let sources = Manifest::read(root)?.source_paths(root)?;

    let workspace = output.join("build");
    if workspace.exists() {
        fs::remove_dir_all(&workspace).context("build/build")?;
    }
    fs::create_dir(&workspace).context("build/build")?;
    write_sources(&sources, &workspace.join("sources.txt"))?;

    unimplemented!("arb build, after writing the sources")
}

fn write_sources(sources: &[PathBuf], path: &Path) -> Result<()> {
    let mut buffer = String::new();
    for source in sources {
        let string = source
            .to_str()
            .with_context(|| format!("{} is not UTF-8", source.display()))?;
        buffer.push_str(string);
        buffer.push('\n');
    }
    fs::write(path, buffer).with_context(|| path.display().to_string())
}

/// Build and serve an arb site.
#[derive(Parser)]
#[command(version)]
struct Arguments {
    #[command(subcommand)]
    command: Command,
}

#[derive(Subcommand)]
enum Command {
    /// Build the site.
    Build,
    /// Watch the source for changes and incrementally rebuild.
    Watch,
    /// Delete the generated files in build/.
    Clean,
}
