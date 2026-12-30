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
    /// Count what a change costs the compiler on the slowest models, in user
    /// instructions per phase, against another checkout
    Compare(crate::compile_cost::CompareArgs),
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
        CompileCeilingsCommand::Compare(args) => crate::compile_cost::run(args),
        CompileCeilingsCommand::RecordMsl(args) => {
            let (recorded, inconclusive) = record_msl(&args, root)?;
            for line in &inconclusive {
                eprintln!("inconclusive: {line}");
            }
            println!("{}", serde_json::to_string_pretty(&recorded)?);
            Ok(())
        }
    }
}

fn read_json(path: &Path, what: &str) -> Result<serde_json::Value> {
    let bytes = std::fs::read(path).with_context(|| format!("{what} {}", path.display()))?;
    serde_json::from_slice(&bytes).with_context(|| format!("{what} {}", path.display()))
}

/// The exception list the run would record, and the models its gauge could
/// not judge.
fn record_msl(args: &RecordMslArgs, root: &Path) -> Result<(CompileCeilings, Vec<String>)> {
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
    )
    .map_err(anyhow::Error::msg)?;
    let committed = root.join(COMPILE_CEILINGS_FILE_REL);
    let ceilings = CompileCeilings::load(&committed)
        .map_err(|why| anyhow::anyhow!("{}: {why}", committed.display()))?;
    let inconclusive = ceilings.judge(&observations).inconclusive;
    Ok((ceilings.recorded_from(&observations), inconclusive))
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_msl_quality::speed::CALIBRATION_MODELS;
    use serde_json::{Value, json};

    fn write(path: &Path, value: &Value) {
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, serde_json::to_vec(value).unwrap()).unwrap();
    }

    /// A downloaded run with no MSL: shard 1's runner is twice as slow as the
    /// frame the baseline stores, `Slow` takes 36 s raw (18 s normalized),
    /// `Component` only compiles (24 s raw), `Fast` 1 s, `Stray` has no shard,
    /// `Failed` never compiled. The committed table lists only `Retired`.
    fn downloaded_run(dir: &Path) -> RecordMslArgs {
        let calibration: serde_json::Map<String, Value> = CALIBRATION_MODELS
            .iter()
            .map(|model| {
                let timing = json!({ "status": "success", "omc_wall_seconds": 6.0 });
                ((*model).to_string(), timing)
            })
            .collect();
        let references: serde_json::Map<String, Value> = CALIBRATION_MODELS
            .iter()
            .map(|model| ((*model).to_string(), json!(3.0)))
            .collect();
        let args = RecordMslArgs {
            results: dir.join("msl_results.json"),
            reference: dir.join("omc_simulation_reference.json"),
            baseline: dir.join("baseline.json"),
        };
        write(
            &args.results,
            &json!({ "model_results": [
                { "model_name": "Component", "phase_reached": "Success",
                  "compile_shard": 1, "compile_seconds": 24.0 },
                { "model_name": "Slow", "phase_reached": "Success",
                  "compile_seconds": 30.0, "sim_build_seconds": 6.0,
                  "ic_status": "ic_ok", "sim_status": "sim_ok" },
                { "model_name": "Fast", "phase_reached": "Success",
                  "compile_seconds": 1.0, "sim_build_seconds": 0.5,
                  "ic_status": "ic_ok", "sim_status": "sim_ok" },
                { "model_name": "Stray", "phase_reached": "Success",
                  "compile_seconds": 2.0, "sim_build_seconds": 1.0,
                  "ic_status": "ic_ok", "sim_status": "sim_ok" },
                { "model_name": "Failed", "phase_reached": "Typecheck",
                  "compile_seconds": null, "sim_build_seconds": null },
                // Stopped at Flatten's time budget: when it stopped is not a
                // compile time, so it is never recorded.
                { "model_name": "Killed", "phase_reached": "Flatten",
                  "compile_seconds": 34.48, "sim_build_seconds": null,
                  "timeout_phase": "Flatten", "timeout_seconds": 20.0 },
            ]}),
        );
        write(
            &args.reference,
            &json!({
                "models": { "Slow": { "shard": 1 }, "Fast": { "shard": 1 }, "Killed": { "shard": 1 } },
                "calibration_by_shard": { "1": { "fresh": true, "models": calibration } },
            }),
        );
        write(
            &args.baseline,
            &json!({ "omc_calibration_references": references }),
        );
        write(
            &dir.join(COMPILE_CEILINGS_FILE_REL),
            &json!({ "line_seconds": 10.0, "regression_factor": 1.5, "removable_fraction": 0.5,
                     "models": { "Retired": 40.0 } }),
        );
        args
    }

    #[test]
    fn record_msl_records_the_models_over_the_line_at_their_normalized_time() {
        let dir = tempfile::tempdir().unwrap();
        let args = downloaded_run(dir.path());
        let (recorded, inconclusive) = record_msl(&args, dir.path()).unwrap();
        let expected = CompileCeilings {
            line_seconds: 10.0,
            regression_factor: 1.5,
            removable_fraction: 0.5,
            models: [("Slow".to_string(), 18.0), ("Component".to_string(), 12.0)]
                .into_iter()
                .collect(),
            cannot_finish: std::collections::BTreeMap::new(),
        };
        assert_eq!(recorded, expected);
        assert_eq!(inconclusive, ["Stray: no shard recorded for this model"]);

        let command = CompileCeilingsCommand::RecordMsl(args);
        run(CompileCeilingsArgs { command }, dir.path()).unwrap();
    }

    #[test]
    fn record_msl_names_the_file_it_cannot_read() {
        let dir = tempfile::tempdir().unwrap();
        let mut args = downloaded_run(dir.path());
        args.reference = dir.path().join("missing.json");
        let error = format!("{:#}", record_msl(&args, dir.path()).unwrap_err());
        assert!(error.starts_with("OMC reference "), "{error}");
        assert!(error.contains("missing.json"), "{error}");

        std::fs::write(&args.results, b"{ not json").unwrap();
        let error = format!("{:#}", record_msl(&args, dir.path()).unwrap_err());
        assert!(error.starts_with("MSL results "), "{error}");
    }
}
