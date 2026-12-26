//! Build the external reference only for an explicit work–precision comparison.

use crate::{run_status, verify_cmd::cargo_target_dir};
use anyhow::{Context, Result};
use std::path::{Path, PathBuf};
use std::process::Command;

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// Use an existing Rumoca executable instead of building the release CLI.
    #[arg(long)]
    rumoca: Option<PathBuf>,
    /// Number of solves per timed sample.
    #[arg(long)]
    repeats: Option<std::num::NonZeroU32>,
    /// Override the tolerance sweep, for example --tolerances 1e-4 1e-6.
    #[arg(long, num_args = 1..)]
    tolerances: Vec<String>,
    /// Include OrdinaryDiffEq Tsit5 using this Julia executable.
    #[arg(long)]
    julia: Option<PathBuf>,
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let source = root.join("benches/solvers");
    let target = cargo_target_dir(root);
    let work = target.join("bench/solvers");
    let rumoca = match &args.rumoca {
        Some(path) => path
            .canonicalize()
            .with_context(|| format!("resolve {}", path.display()))?,
        None => build(root, &target, "rumoca")?,
    };
    for problem in ["Stiff", "Oscillator"] {
        let mut step = Command::new("bash");
        step.current_dir(root)
            .env("RUMOCA", &rumoca)
            .arg(source.join("build-step-bench.sh"))
            .arg(problem)
            .arg(work.join(problem));
        run_status(step)?;
    }
    let reference = build(
        &source.join("diffsol"),
        &work.join("diffsol"),
        "diffsol-benchmark",
    )?;
    let mut comparison = Command::new("python3");
    comparison
        .current_dir(root)
        .arg(source.join("compare_steps.py"))
        .arg("--stiff")
        .arg(work.join("Stiff/step_bench"))
        .arg("--oscillator")
        .arg(work.join("Oscillator/step_bench"))
        .arg("--diffsol")
        .arg(reference);
    if let Some(count) = args.repeats {
        comparison.arg("--repeats").arg(count.to_string());
    }
    if !args.tolerances.is_empty() {
        comparison.arg("--tolerances").args(&args.tolerances);
    }
    if let Some(julia) = &args.julia {
        comparison.arg("--julia").arg(julia);
    }
    run_status(comparison)
}

fn build(root: &Path, target: &Path, name: &str) -> Result<PathBuf> {
    let mut build = Command::new("cargo");
    build
        .current_dir(root)
        .args([
            "build",
            "--release",
            "--locked",
            "--package",
            name,
            "--bin",
            name,
        ])
        .arg("--target-dir")
        .arg(target);
    run_status(build)?;
    Ok(target
        .join("release")
        .join(format!("{name}{}", std::env::consts::EXE_SUFFIX)))
}
