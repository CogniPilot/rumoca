use anyhow::{Context, Result, ensure};
use std::{
    path::{Path, PathBuf},
    process::Command,
};

const MJLAB_REVISION: &str = "ee7df0329cac999e9dec69415ee2346151fc9be9";

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    mjlab: PathBuf,
    assets: PathBuf,
    policy_signals: PathBuf,
    /// Interpreter in the locked MJLab reference environment.
    #[arg(long)]
    python: PathBuf,
    #[arg(long, num_args = 1.., required = true, value_parser = clap::value_parser!(u32).range(1..))]
    worlds: Vec<u32>,
    #[arg(long, default_value_t = 3, value_parser = clap::value_parser!(u32).range(1..))]
    updates: u32,
    #[arg(long, default_value_t = 3, value_parser = clap::value_parser!(u32).range(1..))]
    repeats: u32,
    /// Measure a short policy rollout without updating the learner.
    #[arg(long, conflicts_with = "updates", value_parser = clap::value_parser!(u32).range(1..))]
    rollout_steps: Option<u32>,
    /// Measure inference, environment, physics and PPO CUDA stream intervals.
    #[arg(long, conflicts_with = "rollout_steps")]
    profile: bool,
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    ensure!(
        super::is_checkout_root(&args.mjlab)?
            && super::git(&args.mjlab, &["rev-parse", "HEAD"])? == MJLAB_REVISION
            && super::git(
                &args.mjlab,
                &["status", "--porcelain", "--untracked-files=no"]
            )?
            .is_empty(),
        "expected a clean MJLab checkout at {MJLAB_REVISION}"
    );
    let fixture = root.join("examples/benchmarks/agibot_speed");
    super::agibot_speed::fixture_protocol(&fixture, &args.assets)?;
    let mut command = Command::new(&args.python);
    command
        .env("MUJOCO_GL", "disable")
        .env("PYTHONPATH", args.mjlab.join("src"))
        .arg("-u")
        .arg(fixture.join("mjlab_reference.py"))
        .arg(args.assets.join("a3_089_rigid_foot_loop.xml"))
        .arg(&args.policy_signals)
        .arg("--repeats")
        .arg(args.repeats.to_string());
    if let Some(steps) = args.rollout_steps {
        command.arg("--rollout-steps").arg(steps.to_string());
    } else {
        command.arg("--updates").arg(args.updates.to_string());
    }
    if args.profile {
        command.arg("--profile");
    }
    let status = command
        .arg("--worlds")
        .args(args.worlds.iter().map(u32::to_string))
        .status()
        .context("start the MJLab CUDA training reference")?;
    ensure!(
        status.success(),
        "MJLab training reference exited with {status}"
    );
    Ok(())
}
