mod manifest;

use std::env;
use std::process::ExitCode;

use anyhow::Result;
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
    let sources = Manifest::read(root)?.source_paths(root)?;
    unimplemented!("arb build, with {} sources", sources.len())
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
    /// Clean up build/ and .arb/.
    Clean,
}
