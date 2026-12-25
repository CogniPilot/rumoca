// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Per-process limits and profiling options for a single hosted CUDA replay.

use crate::Result;
use clap::Parser;
use rumoca_exec_cuda::CudaDriver;
use std::{
    ffi::OsString,
    num::{NonZeroU32, NonZeroUsize},
    sync::OnceLock,
};

#[derive(Debug, Parser)]
#[command(trailing_var_arg = true)]
pub(crate) struct Config {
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
    #[arg(long)]
    pub(crate) calibrate_gradient: bool,
    /// Block width in the hosted PPO gradient only.
    #[arg(long, default_value = "128", value_parser = width)]
    pub(crate) gradient_threads: u32,
    /// Record capacity requirements before the timed process.
    #[arg(long)]
    pub(crate) calibrate_scatter: bool,
    /// AgiBot throughput control with ordinary Hessian and force atomics.
    #[arg(long, conflicts_with = "calibrate_scatter")]
    pub(crate) atomic_scatter: bool,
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

pub(crate) fn config() -> &'static Config {
    static CONFIG: OnceLock<Config> = OnceLock::new();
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
