// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Evaluate matched post-compilation measurements on the host.

use super::fit;
use crate::run_status;
use anyhow::{Context, Result};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const MODELS: &[(&str, &str)] = &[
    ("InitializeFit", "initialize_fit"),
    ("FitStep", "fit_step"),
    ("PredictStep", "predict_step"),
    ("StageFootprint", "stage_footprint"),
    ("StageLocalTraffic", "stage_local_traffic"),
    ("LaunchCurve", "launch_curve"),
];

#[derive(clap::Args, Debug)]
pub(super) struct Args {
    /// Rumoca compiler executable.
    #[arg(long)]
    compiler: PathBuf,
    /// Matched observations and optional unmeasured candidates in TSV format.
    #[arg(long)]
    input: PathBuf,
    /// Measured control and matched fit variants at another grid size.
    #[arg(long)]
    reference_grid: Option<PathBuf>,
    /// Rank complete deployments when all stages run in series with shared variant IDs.
    #[arg(long)]
    rank_serial: bool,
    /// Fresh directory for the input, generated estimator and scores.
    #[arg(long)]
    output: PathBuf,
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    fs::create_dir(&args.output).context("expected a fresh output directory")?;
    fs::copy(&args.input, args.output.join("input.tsv"))?;
    if let Some(path) = &args.reference_grid {
        fs::copy(path, args.output.join("reference-grid.tsv"))?;
    }
    fit::stage(root, &args.output, "footprint")?;
    fs::copy(
        root.join("examples/benchmarks/compute_identification/footprint/example.tsv"),
        args.output.join("generated/example.tsv"),
    )?;
    fit::compile(&args.compiler, &args.output, MODELS)?;
    run_status(fit::compiler(root, &args.output)?)?;
    let mut run = Command::new(args.output.canonicalize()?.join("estimator"));
    run.current_dir(&args.output);
    if args.rank_serial {
        run.arg("--rank-serial");
    }
    run_status(run)
}
