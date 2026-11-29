mod build;
mod distance;
mod recovery;

use std::fs;
use std::path::{Path, PathBuf};
use std::time::Duration;

use anyhow::{Context, Result};
use clap::{Args, Subcommand};
use sha2::{Digest, Sha256};

const BUILD_TIMEOUT: Duration = Duration::from_secs(600);
const RUN_TIMEOUT: Duration = Duration::from_secs(120);

#[derive(Args)]
pub struct Cli {
    #[command(subcommand)]
    command: Suite,
}

#[derive(Subcommand)]
enum Suite {
    /// Compare native signed gaps with an independent geometric reference.
    Distance(distance::Options),
    /// Replay deep overlap and compare separation trajectories.
    Recovery(recovery::Options),
}

pub fn run(root: &Path, cli: Cli) -> Result<()> {
    let tools = build::Tools::new(root);
    match cli.command {
        Suite::Distance(options) => distance::run(&tools, options),
        Suite::Recovery(options) => recovery::run(&tools, options),
    }
}

fn directory(path: &Path) -> Result<PathBuf> {
    fs::create_dir_all(path).with_context(|| format!("create {}", path.display()))?;
    Ok(path.canonicalize()?)
}

fn sha256(bytes: &[u8]) -> String {
    format!("{:x}", Sha256::digest(bytes))
}

fn median(samples: &[f64]) -> f64 {
    let mut sorted = samples.to_vec();
    sorted.sort_unstable_by(f64::total_cmp);
    let middle = sorted.len() / 2;
    if sorted.len().is_multiple_of(2) {
        (sorted[middle - 1] + sorted[middle]) / 2.0
    } else {
        sorted[middle]
    }
}

fn write_json(path: &Path, report: &impl serde::Serialize) -> Result<()> {
    let mut text = serde_json::to_string_pretty(report)?;
    text.push('\n');
    fs::write(path, text).with_context(|| format!("write {}", path.display()))
}
