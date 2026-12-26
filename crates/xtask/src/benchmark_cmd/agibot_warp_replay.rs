use anyhow::{Context, Result, ensure};
use std::{
    ffi::OsString,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// Checked-out benchmark source used to build the parity artifacts.
    checkout: PathBuf,
    /// Interpreter for the pinned MuJoCo Warp reference.
    python: PathBuf,
    /// Pinned SONIC 089 collision fixture.
    xml: PathBuf,
    /// Options that identify the captured schedule and generated CUDA modules.
    #[arg(last = true, required_unless_present = "capture_prefix")]
    stages: Vec<OsString>,
    /// Number of replicated SONIC 089 worlds.
    #[arg(long, default_value_t = 4, value_parser = clap::value_parser!(u32).range(1..))]
    worlds: u32,
    /// Capture the standalone replay fixture from the reference.
    #[arg(long, conflicts_with = "stages")]
    capture_prefix: Option<PathBuf>,
    /// Include stock collision broadphase in the standalone capture.
    #[arg(long, requires = "capture_prefix")]
    capture_broadphase: bool,
    /// Capture the sampled upper-body contact pose.
    #[arg(long, requires = "capture_broadphase")]
    capture_self_contact: bool,
    /// Bracket a physics step for a CUDA profiler capture.
    #[arg(long, conflicts_with = "capture_prefix", value_parser = clap::value_parser!(u32).range(1..=24))]
    profile_step: Option<u32>,
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let mut command = Command::new(&args.python);
    let worlds = args.worlds.to_string();
    command.env("MUJOCO_GL", "disable").arg("-u");
    if let Some(output) = &args.capture_prefix {
        command
            .arg(root.join("examples/benchmarks/agibot_speed/free_prefix_reference.py"))
            .arg(&args.xml)
            .arg(output)
            .args([
                "--worlds",
                &worlds,
                "--forces",
                "--euler",
                "--inertia",
                "--geometry",
            ]);
        if args.capture_broadphase {
            command.arg("--broadphase");
        }
        if args.capture_self_contact {
            command.arg("--self-contact");
        }
    } else {
        command
            .arg(
                args.checkout
                    .join("examples/benchmarks/agibot_speed/inertia_rollout.py"),
            )
            .arg(&args.xml)
            .args(&args.stages)
            .args([
                "--worlds",
                &worlds,
                "--scene",
                "collision",
                "--self-contact",
                "--action-seed",
                "157",
            ]);
        if let Some(step) = args.profile_step {
            command.arg("--profile-graph-step").arg(step.to_string());
        } else {
            command.arg("--time-graphs");
        }
    }
    let status = command
        .status()
        .context("start the SONIC 089 Warp parity replay")?;
    ensure!(
        status.success(),
        "SONIC 089 Warp parity replay exited with {status}"
    );
    Ok(())
}
