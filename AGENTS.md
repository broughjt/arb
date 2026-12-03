# Rust

- The `arb` program is in `cli/`. Run Cargo there from inside the dev shell with `nix develop -c cargo <command>`.
- While working, use `cargo check` and `cargo test`. Run the program with `cargo run -- build`.
- Before committing, run `cargo fmt` and `cargo clippy --all-targets` and fix the warnings.
