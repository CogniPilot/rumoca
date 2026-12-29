// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Dispatch a recorded batch search without loading a GPU driver.

use crate::run_status;
use anyhow::Result;
use std::{
    num::{NonZeroU32, NonZeroU64},
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Debug)]
pub(super) struct Args {
    /// A directory of training runs with one execution.toml per child.
    #[arg(long)]
    input: PathBuf,
    /// Write the selected schedule and the candidate table to a fresh TOML file.
    #[arg(long)]
    output: PathBuf,
    /// Exact world count or "auto" for maximum aggregate steps per second.
    #[arg(long, default_value = "auto")]
    worlds: String,
    /// Usable device memory in MiB before setting aside the reserve.
    #[arg(long, value_parser = clap::value_parser!(u32).range(1..))]
    memory_mib: u32,
    /// Extra headroom in MiB for the context, sampling uncertainty and other users.
    #[arg(long, default_value_t = 0)]
    reserve_mib: u32,
    /// Comma-separated legal sizes for auto. Defaults to recorded sizes.
    #[arg(long, value_delimiter = ',')]
    candidates: Vec<NonZeroU32>,
    /// Require a measurement of every eligible schedule at its requested size.
    #[arg(long)]
    measured_only: bool,
    /// Share observations between otherwise identical product-cache variants.
    #[arg(long)]
    pair_caches: bool,
    /// For disjoint counts, pair variants with a measured fixed update cost in ns.
    #[arg(long)]
    fixed_update_ns: Option<NonZeroU64>,
    /// Extra cache bytes per world. Omit to infer from same-count cache toggles.
    #[arg(long)]
    cache_bytes_per_world: Option<NonZeroU64>,
    /// Score a frozen prediction against a separate directory of complete runs.
    #[arg(long)]
    validate: Option<PathBuf>,
    /// Price checkpoint choices for an exact measured deployment. Repeat for other launches.
    #[arg(long, conflicts_with = "measured_only", value_name = "PRICES.toml")]
    activation_costs: Vec<PathBuf>,
    /// Maximum transitions per graph. No partial solution is returned when exhausted.
    #[arg(long, requires = "activation_costs")]
    layout_budget: Option<usize>,
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    let mut cmd = Command::new("cargo");
    cmd.current_dir(root)
        .args([
            "run",
            "--quiet",
            "--locked",
            "--profile",
            "msl-fast",
            "-p",
            "rumoca-exec-cuda",
            "--example",
            "training_schedule",
            "--",
        ])
        .arg("--input")
        .arg(&args.input)
        .arg("--output")
        .arg(&args.output)
        .arg("--worlds")
        .arg(&args.worlds)
        .arg("--memory-mib")
        .arg(args.memory_mib.to_string())
        .arg("--reserve-mib")
        .arg(args.reserve_mib.to_string());
    for worlds in &args.candidates {
        cmd.arg("--candidates").arg(worlds.to_string());
    }
    if args.measured_only {
        cmd.arg("--measured-only");
    }
    if args.pair_caches {
        cmd.arg("--pair-caches");
    }
    if let Some(fixed) = args.fixed_update_ns {
        cmd.arg("--fixed-update-ns").arg(fixed.to_string());
    }
    if let Some(bytes) = args.cache_bytes_per_world {
        cmd.arg("--cache-bytes-per-world").arg(bytes.to_string());
    }
    if let Some(validation) = &args.validate {
        cmd.arg("--validate").arg(validation);
    }
    for path in &args.activation_costs {
        cmd.arg("--activation-costs").arg(path);
    }
    if let Some(budget) = args.layout_budget {
        cmd.arg("--layout-budget").arg(budget.to_string());
    }
    run_status(cmd)
}
