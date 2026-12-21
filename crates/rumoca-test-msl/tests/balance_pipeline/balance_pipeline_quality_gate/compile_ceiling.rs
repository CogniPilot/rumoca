//! The MSL quality gate's half of the compile-time ceiling
//! ([`rumoca_msl_quality::compile_ceiling`]): each model's source-to-first-step
//! time, normalized by its shard's runner speed (rule B's gauge).

use super::*;
use rumoca_msl_quality::compile_ceiling::{
    COMPILE_CEILINGS_FILE_REL, CompileCeilings, CompileTiming, compile_observations,
};
use rumoca_msl_quality::speed::{model_shards, shard_speed_frame};

/// The compile ceiling's reasons to fail this run, after printing the models
/// it could not judge. The table is required: a missing one is an error, never
/// an empty list that would hold every model to the line unannounced.
pub(super) fn compile_ceiling_reasons(summary: &MslSummary) -> io::Result<Vec<String>> {
    let path = msl_workspace_root().join(COMPILE_CEILINGS_FILE_REL);
    let ceilings = CompileCeilings::load(&path)
        .map_err(|why| io::Error::other(format!("{}: {why}", path.display())))?;
    let reference = read_required_json(&omc_simulation_reference_path(), "OMC reference")?;
    let own = read_required_json(&msl_quality_baseline_path(), "compile ceiling baseline")?;
    let promoted = promoted_baseline_file()
        .map(|path| read_required_json(&path, "compile ceiling promoted baseline"))
        .transpose()?;
    let gauge = shard_speed_frame(&reference, &own, promoted.as_ref())
        .map_err(io::Error::other)?
        .map(|(_, gauge)| gauge);
    let timings = summary
        .model_results
        .iter()
        .map(|result| CompileTiming {
            model_name: result.model_name.clone(),
            phase_reached: result.phase_reached.clone(),
            compile_seconds: result.compile_seconds,
            sim_build_seconds: result.sim_build_seconds,
            timeout_phase: result.timeout_phase.map(|phase| phase.to_string()),
            timeout_seconds: result.timeout_seconds,
        })
        .collect::<Vec<_>>();
    let observations = compile_observations(
        &timings,
        gauge.as_ref().map_err(String::as_str),
        &model_shards(&reference),
    )
    .map_err(io::Error::other)?;
    let outcome = ceilings.judge(&observations);
    println!(
        "MSL compile ceiling: {} models judged against the {} s line, {} on the exception list, {} inconclusive",
        observations.len() - outcome.inconclusive.len(),
        ceilings.line_seconds,
        ceilings.models.len(),
        outcome.inconclusive.len()
    );
    for line in &outcome.inconclusive {
        println!("MSL compile ceiling inconclusive: {line}");
    }
    for line in &outcome.removable {
        println!("MSL compile ceiling warning: {line}");
    }
    Ok(outcome.failures)
}
