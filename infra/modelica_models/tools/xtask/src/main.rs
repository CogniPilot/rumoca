mod collision;
mod process;

use clap::{Parser, Subcommand};
use std::path::Path;

#[derive(Parser)]
#[command(about = "Development tasks for CogniPilot Modelica models")]
struct Cli {
    #[command(subcommand)]
    command: Task,
}

#[derive(Subcommand)]
enum Task {
    /// Build and run native collision benchmarks.
    Collision(collision::Cli),
}

fn main() -> anyhow::Result<()> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()?;
    match Cli::parse().command {
        Task::Collision(cli) => collision::run(&root, cli),
    }
}
