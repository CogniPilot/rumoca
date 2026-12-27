// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Refit a prefix of a recorded search without loading device code.

use super::{prepare, rank};
use crate::run_status;
use anyhow::{Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

#[derive(clap::Args, Debug)]
pub(crate) struct Args {
    /// A tuning directory containing trial-NNN and device-overrides.tsv.
    #[arg(long)]
    input: PathBuf,
    /// Fresh directory for the estimator, predicted plan and timings.
    #[arg(long)]
    output: PathBuf,
    /// Number of completed trials visible to the estimator, starting at zero.
    #[arg(long, value_parser = clap::value_parser!(u32).range(1..=512))]
    observed: u32,
    /// Budget of the original experiment, including the baseline.
    #[arg(long, value_parser = clap::value_parser!(u32).range(2..=512))]
    budget: u32,
    /// Number of timed ranking runs after one untimed warmup.
    #[arg(long, default_value_t = 5, value_parser = clap::value_parser!(u32).range(1..=99))]
    repeats: u32,
    /// Score all remaining recorded trials after ranking with a frozen fit.
    #[arg(long)]
    score_remaining: bool,
    /// Compiled Rumoca command, by default found on PATH.
    #[arg(long, default_value = "rumoca")]
    compiler: PathBuf,
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    ensure!(
        args.observed < args.budget,
        "leave at least one trial to propose"
    );
    let input = args.input.canonicalize()?;
    let device = fs::read(input.join("device-overrides.tsv"))?;
    prepare(root, &args.output, &args.compiler)?;
    fs::write(args.output.join("device-overrides.tsv"), device)?;
    let run = || rank(&args.output, &input, args.observed, args.budget);
    let warmup = run()?;
    let mut record = String::from("repeat\telapsed_ns\n");
    let mut times = Vec::new();
    for i in 1..=args.repeats {
        let started = Instant::now();
        let choice = run()?;
        let ns = started.elapsed().as_nanos();
        ensure!(
            choice == warmup,
            "ranking changed for fixed data at repeat {i}"
        );
        record.push_str(&format!("{i}\t{ns}\n"));
        times.push(ns);
    }
    fs::write(args.output.join("ranking.tsv"), record)?;
    times.sort_unstable();
    let midpoint = (times[(times.len() - 1) / 2] + times[times.len() / 2]) as f64 / 2e6;
    println!(
        "Median rank time {midpoint:.3} ms with {} observed trials",
        args.observed
    );
    println!("Next plan {}", warmup.trim_end());
    if args.score_remaining {
        let mut score = Command::new(args.output.canonicalize()?.join("estimator"));
        score
            .current_dir(&args.output)
            .arg(args.observed.to_string())
            .arg(args.budget.to_string())
            .arg(input)
            .arg("--score-remaining");
        run_status(score)?;
    }
    Ok(())
}
