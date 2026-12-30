// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Per-process limits and profiling options for a single hosted CUDA replay.

use crate::Result;
use clap::Parser;
use rumoca_exec_cuda::CudaDriver;
use std::{
    ffi::OsString,
    num::{NonZeroU32, NonZeroUsize},
    path::PathBuf,
    sync::OnceLock,
};

#[derive(Debug, Parser)]
#[command(trailing_var_arg = true)]
pub(crate) struct Config {
    /// Report eligible cyclic maps with a fixed CUDA block width.
    #[arg(long, conflicts_with_all = ["profile_maps","mjlab_launch_profile"])]
    pub(crate) profile_groups: bool,
    /// Probe this many groups of workers per instance, preserving the storage pitch.
    #[arg(long, requires = "profile_groups", conflicts_with = "map_target")]
    pub(crate) probe_map_groups: Option<NonZeroU32>,
    /// Report device-legal partitions of independent maps for timing calibration.
    #[arg(long, conflicts_with = "mjlab_launch_profile")]
    pub(crate) profile_maps: bool,
    /// Probe this width on eligible maps when supported by the loaded kernel.
    #[arg(long, requires = "profile_maps", conflicts_with = "map_target")]
    pub(crate) probe_map_threads: Option<NonZeroU32>,
    /// Use a measured map partition target for this device, shape and reduction mode.
    #[arg(long, conflicts_with = "mjlab_launch_profile")]
    pub(crate) map_target: Option<PathBuf>,
    /// Independent control streams in the staged rollout.
    #[arg(long, default_value_t = 24, value_parser = clap::value_parser!(u32).range(1..=8192))]
    pub(crate) worlds: u32,
    /// Maximum compiled stack usage per thread.
    #[arg(long, default_value = "4096")]
    cuda_stack_bytes: NonZeroU32,
    /// Maximum persistent worker pool allocation in MiB.
    #[arg(long, default_value = "2048")]
    cuda_frame_mib: NonZeroUsize,
    /// Predict elapsed time from a separate calibrated replay.
    #[arg(long)]
    pub(crate) estimate_time: bool,
    /// Sweep the generated gradient with guarded private buffers.
    #[arg(long, conflicts_with = "profile_maps")]
    pub(crate) calibrate_gradient: bool,
    /// Block width in the hosted PPO gradient only.
    #[arg(long, default_value = "128", value_parser = width)]
    pub(crate) gradient_threads: u32,
    /// Record capacity requirements before the timed process.
    #[arg(long)]
    pub(crate) calibrate_scatter: bool,
    /// Compare unordered FP32 additions for AgiBot scatter or MicroDuck gradient norms.
    #[arg(long, conflicts_with = "calibrate_scatter")]
    pub(crate) atomic_scatter: bool,
    /// Record the last synchronized nondeterministic walking update for offline comparison.
    #[arg(long, requires = "atomic_scatter")]
    pub(crate) walking_record_live: Option<PathBuf>,
    /// Separate MicroDuck Newton cubin. Omit for a combined walking contact replay.
    #[arg(long, value_name = "PATH", conflicts_with = "mjlab_update")]
    pub(crate) walking_newton: Option<PathBuf>,
    /// Verify one MJLab PPO update with the supplied generated modules and capture.
    #[arg(long, group = "learner", num_args = 3, value_names = ["BUILD", "CAPTURE", "CUBLAS_LT"],
        conflicts_with_all = ["estimate_time", "calibrate_gradient", "calibrate_scatter"])]
    pub(crate) mjlab_update: Vec<PathBuf>,
    /// Time complete MJLab updates with the native physics graph.
    #[arg(long, requires = "mjlab_update", conflicts_with = "mjlab_recorded_physics",
        required_if_eq_all = [("learner", "mjlab_update"), ("atomic_scatter", "true")],
        value_parser = clap::value_parser!(u32).range(1..=1000))]
    pub(crate) mjlab_samples: Option<u32>,
    /// Consecutive live updates per sample with device RNG. Stay below 1,000 decisions.
    #[arg(long, requires = "mjlab_samples", value_parser = clap::value_parser!(u32).range(1..=41))]
    pub(crate) mjlab_updates: Option<u32>,
    /// Use only the checkpoint and initial state, with independent live trajectories.
    #[arg(long, requires = "mjlab_updates",
        value_parser = clap::value_parser!(u32).range(1..=8192))]
    pub(crate) mjlab_live_worlds: Option<u32>,
    /// Check random streams and ordered task signals against a separate MJLab run.
    #[arg(long, requires = "mjlab_updates")]
    pub(crate) mjlab_check_sampling: Option<PathBuf>,
    /// Save live PPO inputs outside timing after checking the reference learner.
    #[arg(long, requires_all = ["mjlab_live_worlds", "mjlab_check_sampling"])]
    pub(crate) mjlab_record_live: Option<PathBuf>,
    /// Write untimed native physics frames with the same layout as the Warp capture.
    #[arg(long, requires = "mjlab_record_live")]
    pub(crate) mjlab_record_physics: bool,
    /// Sizes from an ordered reference graph for the two sparse Hessians and force transpose.
    #[arg(long, requires_all = ["mjlab_live_worlds", "mjlab_check_sampling"], conflicts_with = "atomic_scatter")]
    pub(crate) mjlab_launch_profile: Option<PathBuf>,
    /// Replay captured physics ticks for MJLab policy diagnostics.
    #[arg(long, requires = "mjlab_update")]
    pub(crate) mjlab_recorded_physics: bool,
    /// Ordered paths and stage selectors supplied by cargo xtask.
    #[arg(value_name = "REPLAY")]
    replay: Vec<OsString>,
}

fn width(value: &str) -> std::result::Result<u32, &'static str> {
    match value.parse() {
        Ok(v @ (32 | 64 | 128)) => Ok(v),
        _ => Err("expected 32, 64 or 128 threads"),
    }
}

pub(crate) static CONFIG: OnceLock<Config> = OnceLock::new();

pub(crate) fn config() -> &'static Config {
    CONFIG.get_or_init(|| {
        if cfg!(test) {
            Config::parse_from(["replay"])
        } else {
            Config::parse()
        }
    })
}

pub(crate) fn args() -> impl Iterator<Item = OsString> {
    config().replay.iter().cloned()
}

pub(crate) fn driver() -> Result<CudaDriver> {
    Ok(CudaDriver::new()?.with_cubin_stack_limit(config().cuda_stack_bytes))
}

pub(crate) fn frame_budget() -> Result<usize> {
    config()
        .cuda_frame_mib
        .get()
        .checked_mul(1 << 20)
        .ok_or_else(|| "CUDA frame budget overflow".into())
}

#[test]
fn walking_solver_path_preserves_positional_contact_and_trace() {
    let args = Config::try_parse_from([
        "test",
        "--walking-newton",
        "solver",
        "--atomic-scatter",
        "contact",
        "trace",
    ])
    .unwrap();
    assert_eq!(args.walking_newton, Some(PathBuf::from("solver")));
    assert!(args.atomic_scatter);
    assert_eq!(args.replay, ["contact", "trace"].map(OsString::from));
    let old = Config::try_parse_from(["test", "combined", "trace"]).unwrap();
    assert!(old.walking_newton.is_none());
    assert_eq!(old.replay[0], "combined");
    assert!(Config::try_parse_from(["test", "--walking-newton"]).is_err());
}

#[test]
fn mjlab_options_precede_the_ordered_stage_paths() {
    let args = Config::try_parse_from([
        "test",
        "--worlds",
        "4",
        "--mjlab-update",
        "build",
        "capture",
        "library",
        "--mjlab-recorded-physics",
        "image",
        "trace",
        "--cooperative-search",
    ])
    .unwrap();
    assert_eq!(args.worlds, 4);
    assert_eq!(
        args.mjlab_update,
        ["build", "capture", "library"].map(PathBuf::from)
    );
    assert!(args.mjlab_recorded_physics);
    assert_eq!(args.replay[0], "image");
    assert_eq!(args.replay[2], "--cooperative-search");
    assert!(Config::try_parse_from(["test", "--mjlab-recorded-physics"]).is_err());
    assert!(
        Config::try_parse_from([
            "test",
            "--mjlab-update",
            "build",
            "capture",
            "library",
            "--atomic-scatter"
        ])
        .is_err()
    );
}

#[test]
fn atomic_mjlab_timing_requires_live_samples() {
    let update = &["test", "--mjlab-update", "build", "capture", "library"][..];
    let timed = &["--mjlab-samples", "8"][..];
    let atomic = &["--atomic-scatter"][..];
    assert!(Config::try_parse_from(["test", "--atomic-scatter"]).is_ok());
    assert!(Config::try_parse_from(["test", "--mjlab-samples", "8"]).is_err());
    assert!(
        Config::try_parse_from([update, timed, &["--mjlab-recorded-physics"]].concat()).is_err()
    );
    for extra in [&[][..], atomic] {
        let args =
            Config::try_parse_from([update, timed, extra, &["image", "trace"]].concat()).unwrap();
        assert_eq!(args.mjlab_samples, Some(8));
        assert_eq!(args.atomic_scatter, !extra.is_empty());
        assert_eq!(args.replay[0], "image");
    }
}

#[test]
fn validate_before_loading_and_keep_ordered_stage_arguments() {
    let args = Config::try_parse_from([
        "test",
        "--worlds",
        "369",
        "--calibrate-scatter",
        "--gradient-threads",
        "32",
        "image",
        "trace",
        "--cooperative-search",
    ])
    .unwrap();
    assert_eq!(args.worlds, 369);
    assert_eq!(args.gradient_threads, 32);
    assert!(args.calibrate_scatter);
    assert_eq!(args.replay[2], "--cooperative-search");
    for (flag, value) in [
        ("--worlds", "0"),
        ("--worlds", "8193"),
        ("--cuda-stack-bytes", "0"),
        ("--cuda-frame-mib", "0"),
        ("--gradient-threads", "96"),
    ] {
        assert!(Config::try_parse_from(["test", flag, value]).is_err());
    }
}
