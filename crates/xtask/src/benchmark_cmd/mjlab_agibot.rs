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
    /// Record actor and critic tensors for one complete update outside timing.
    #[arg(long, conflicts_with_all = ["profile", "rollout_steps"])]
    capture_policy: Option<PathBuf>,
    /// Enable all MuJoCo Warp determinism options for the physics witness.
    #[arg(long, requires = "capture_policy")]
    deterministic: bool,
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    if let Some(dir) = &args.capture_policy {
        ensure!(
            matches!(args.worlds.as_slice(), [4..=32]) && args.updates == 1 && args.repeats == 1,
            "policy capture requires --updates 1 --repeats 1 and one world count from 4 to 32"
        );
        ensure!(!dir.try_exists()?, "policy capture needs a fresh directory");
    }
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
    if let Some(dir) = &args.capture_policy {
        command.arg("--capture-policy").arg(dir);
    }
    if args.deterministic {
        command.arg("--deterministic");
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
