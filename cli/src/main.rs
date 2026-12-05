mod agda;
mod build;
mod check;
mod clean;
mod compile;
mod manifest;
mod new;
mod nodes;
mod publish;
mod report;
mod search;
mod version;
mod watch;
mod world;

use std::error::Error;
use std::io::{self, Write};
use std::process::ExitCode;

use clap::{Parser, Subcommand};

use crate::build::build;
use crate::check::check;
use crate::clean::clean;
use crate::new::{NewNode, new_module, new_note};
use crate::nodes::compute_index;
use crate::version::version;
use crate::watch::watch;

fn main() -> ExitCode {
    let result = match Arguments::parse().command {
        Command::Build => handle_build(),
        Command::Watch => watch().map(|never| match never {}),
        Command::Clean => clean().map(|()| ExitCode::SUCCESS),
        Command::Check { json } => handle_check(json),
        Command::Nodes => handle_nodes().map(|()| ExitCode::SUCCESS),
        Command::NextId { count, json } => handle_next_id(count, json).map(|()| ExitCode::SUCCESS),
        Command::New { command } => handle_new(command).map(|()| ExitCode::SUCCESS),
        Command::VersionNode { id, json } => {
            version(&id).and_then(|node| print_new_node(node, json).map(|()| ExitCode::SUCCESS))
        }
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

fn handle_check(json: bool) -> Result<ExitCode, Box<dyn Error>> {
    let report = check(&compute_index()?);
    if json {
        writeln!(io::stdout(), "{}", serde_json::to_string(&report)?)?;
    } else {
        report.render(&mut io::stdout())?;
    }
    Ok(if report.succeeded() {
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    })
}

fn handle_nodes() -> Result<(), Box<dyn Error>> {
    let index = serde_json::to_string(&compute_index()?)?;
    // Unlike `println!`, this does not panic when the reader closes the pipe.
    writeln!(io::stdout(), "{index}")?;
    Ok(())
}

fn handle_next_id(count: u32, json: bool) -> Result<(), Box<dyn Error>> {
    let ids = compute_index()?.next_ids(count)?;
    let output = if json {
        serde_json::to_string(&ids)?
    } else {
        ids.join("\n")
    };
    writeln!(io::stdout(), "{output}")?;
    Ok(())
}

fn handle_new(command: NewCommand) -> Result<(), Box<dyn Error>> {
    let (node, json) = match command {
        NewCommand::Note {
            title,
            taxon,
            tags,
            json,
        } => (new_note(&title, taxon.as_deref(), &tags)?, json),
        NewCommand::Module {
            module,
            tags,
            import,
            json,
        } => (new_module(&module, &tags, import)?, json),
    };
    print_new_node(node, json)
}

fn print_new_node(node: NewNode, json: bool) -> Result<(), Box<dyn Error>> {
    let output = if json {
        serde_json::to_string(&node)?
    } else {
        let NewNode { id, path } = node;
        format!("{id} {path}")
    };
    writeln!(io::stdout(), "{output}")?;
    Ok(())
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
    /// Print the nodes, links, and transclusions in the sources as JSON.
    Nodes,
    /// Report problems in the sources.
    Check {
        /// Print JSON.
        #[arg(long)]
        json: bool,
    },
    /// Print the next free node IDs, one per line.
    NextId {
        /// How many consecutive IDs to print.
        #[arg(long, default_value_t = 1, value_parser = clap::value_parser!(u32).range(1..))]
        count: u32,
        /// Print a JSON array of strings.
        #[arg(long)]
        json: bool,
    },
    /// Create a node in a new file and then print its ID and path.
    New {
        #[command(subcommand)]
        command: NewCommand,
    },
    /// Create a new version of a node and then print the new ID and path.
    VersionNode {
        /// The ID of the node to version.
        id: String,
        /// Print JSON.
        #[arg(long)]
        json: bool,
    },
}

#[derive(Subcommand)]
enum NewCommand {
    /// Create a note in notes/.
    Note {
        /// The title, as Typst markup.
        title: String,
        #[arg(long)]
        taxon: Option<String>,
        /// A tag. Repeat the option to give several.
        #[arg(long = "tag", value_name = "TAG")]
        tags: Vec<String>,
        /// Print JSON.
        #[arg(long)]
        json: bool,
    },
    /// Create a Barb module node.
    Module {
        /// The name of the Agda module (e.g. Data.Sigma.Core).
        module: String,
        /// A tag. Repeat the option to give several.
        #[arg(long = "tag", value_name = "TAG")]
        tags: Vec<String>,
        /// Import the new module in Barb.lagda.typ.
        #[arg(long)]
        import: bool,
        /// Print JSON.
        #[arg(long)]
        json: bool,
    },
}
