mod agda;
mod build;
mod clean;
mod compile;
mod manifest;
mod publish;
mod report;
mod search;
mod watch;
mod world;

use std::error::Error;
use std::io;
use std::process::ExitCode;

use clap::{Parser, Subcommand};

use crate::build::build;
use crate::clean::clean;
use crate::watch::watch;

fn main() -> ExitCode {
    let result = match Arguments::parse().command {
        Command::Build => handle_build(),
        Command::Watch => watch().map(|never| match never {}),
        Command::Clean => clean().map(|()| ExitCode::SUCCESS),
    };
    match result {
        Ok(exit_code) => exit_code,
        Err(error) => {
            eprintln!("arb: {error}");
            ExitCode::FAILURE
        }
    }
}

fn handle_build() -> Result<ExitCode, Box<dyn Error>> {
    let report = build()?;
    report.render(&mut io::stdout())?;
    Ok(if report.succeeded() {
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    })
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
