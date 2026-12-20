//! `cargo xtask repo compile-ceilings`: the tools of the one compile-time line
//! ([`rumoca_msl_quality::compile_ceiling`]).

use anyhow::{Context, Result};
use clap::{Args, Subcommand};
use rumoca_msl_quality::compile_ceiling::{
    COMPILE_CEILINGS_FILE_REL, CompileCeilings, CompileTiming, compile_observations,
};
use rumoca_msl_quality::speed::{model_shards, shard_speed_frame};
use std::path::{Path, PathBuf};

use crate::library_compile_times::{self, LibraryCompileTimesArgs};

#[derive(Debug, Args, Clone)]
pub(crate) struct CompileCeilingsArgs {
    #[command(subcommand)]
    pub(crate) command: CompileCeilingsCommand,
}

#[derive(Debug, Subcommand, Clone)]
pub(crate) enum CompileCeilingsCommand {
    /// Time every runnable Rumoca library model cold, source to first step, and
    /// fail any over the compile-time line
    Library(LibraryCompileTimesArgs),
    /// Print the exception list a downloaded MSL run would record, judged as
    /// the MSL gate judges it, to seed or review the committed list
    RecordMsl(RecordMslArgs),
}

#[derive(Debug, Args, Clone)]
pub(crate) struct RecordMslArgs {
    /// The run's results (`msl_results.json`, with `model_results`).
    #[arg(long, value_name = "FILE")]
    results: PathBuf,
    /// The merged OMC reference of the same run (`omc_simulation_reference.json`).
    #[arg(long, value_name = "FILE")]
    reference: PathBuf,
    /// The promoted baseline that fixes the runner-speed frame.
    #[arg(long, value_name = "FILE")]
    baseline: PathBuf,
}

pub(crate) fn run(args: CompileCeilingsArgs, root: &Path) -> Result<()> {
    match args.command {
        CompileCeilingsCommand::Library(args) => library_compile_times::run(args, root),
        CompileCeilingsCommand::RecordMsl(args) => record_msl(&args, root),
    }
}

fn read_json(path: &Path, what: &str) -> Result<serde_json::Value> {
    let bytes = std::fs::read(path).with_context(|| format!("{what} {}", path.display()))?;
    serde_json::from_slice(&bytes).with_context(|| format!("{what} {}", path.display()))
}

fn record_msl(args: &RecordMslArgs, root: &Path) -> Result<()> {
    let results = read_json(&args.results, "MSL results")?;
    let timings: Vec<CompileTiming> = serde_json::from_value(results["model_results"].clone())
        .with_context(|| format!("model_results in {}", args.results.display()))?;
    let reference = read_json(&args.reference, "OMC reference")?;
    let baseline = read_json(&args.baseline, "baseline")?;
    let gauge = shard_speed_frame(&reference, &baseline, None)
        .map_err(anyhow::Error::msg)?
        .map(|(_, gauge)| gauge);
    let observations = compile_observations(
        &timings,
        gauge.as_ref().map_err(String::as_str),
        &model_shards(&reference),
    );
    let committed = root.join(COMPILE_CEILINGS_FILE_REL);
    let ceilings = CompileCeilings::load(&committed)
        .map_err(|why| anyhow::anyhow!("{}: {why}", committed.display()))?;
    for line in &ceilings.judge(&observations).inconclusive {
        eprintln!("inconclusive: {line}");
    }
    println!(
        "{}",
        serde_json::to_string_pretty(&ceilings.recorded_from(&observations))?
    );
    Ok(())
}
