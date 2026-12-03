use std::{env, process::ExitCode};

fn main() -> ExitCode {
    if env::args_os().len() > 1 {
        eprintln!("arb: commands are not implemented yet");
        return ExitCode::FAILURE;
    }

    println!("Hello, world!");
    ExitCode::SUCCESS
}
