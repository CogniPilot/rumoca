//! The MSL quality gate's half of the compile-time ceiling
//! ([`rumoca_msl_quality::compile_ceiling`]): each model's source-to-first-step
//! time, normalized by its shard's runner speed (rule B's gauge).

use super::*;
use rumoca_msl_quality::compile_ceiling::{
    COMPILE_CEILINGS_FILE_REL, CompileCeilings, CompileObservation,
};
use rumoca_msl_quality::speed::SpeedGauge;

/// Each measured model's source-to-first-step time and its shard's speed.
pub(super) fn compile_observations(
    results: &[MslModelResult],
    gauge: Result<&SpeedGauge, &str>,
    shards: &BTreeMap<String, u32>,
) -> Vec<CompileObservation> {
    results
        .iter()
        .filter_map(|result| {
            let compile = result.compile_seconds?;
            let seconds = compile + result.sim_build_seconds.unwrap_or(0.0);
            let speed = match (gauge, shards.get(&result.model_name)) {
                (Err(why), _) => Err(why.to_string()),
                (Ok(_), None) => Err("no shard recorded for this model".to_string()),
                (Ok(gauge), Some(&shard)) => gauge.speed_for(&result.model_name, shard),
            };
            Some(CompileObservation {
                model: result.model_name.clone(),
                seconds,
                speed,
            })
        })
        .collect()
}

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
    let gauge = shard_speed_frame(&reference, &own, promoted.as_ref())?.map(|(_, gauge)| gauge);
    let observations = compile_observations(
        &summary.model_results,
        gauge.as_ref().map_err(String::as_str),
        &model_shards(&reference),
    );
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
    Ok(outcome.failures)
}

/// Print the exception list a downloaded MSL artifact would record, using the
/// gate's own normalization. Run by hand to seed or review the list:
/// `MSL_RECORD_RESULTS=<msl_results.json> MSL_RECORD_REFERENCE=<omc_simulation_reference.json>
/// MSL_RECORD_BASELINE=<promoted baseline> cargo test ... record_compile_ceilings -- --ignored`.
#[test]
#[ignore = "reads a downloaded MSL artifact named by MSL_RECORD_* variables"]
fn record_compile_ceilings() -> io::Result<()> {
    let path = |name: &str| {
        std::env::var_os(name)
            .map(PathBuf::from)
            .ok_or_else(|| io::Error::other(format!("{name} is not set")))
    };
    let results = read_required_json(&path("MSL_RECORD_RESULTS")?, "MSL results")?;
    let results: Vec<MslModelResult> = serde_json::from_value(results["model_results"].clone())
        .map_err(|error| io::Error::other(format!("model_results: {error}")))?;
    let reference = read_required_json(&path("MSL_RECORD_REFERENCE")?, "OMC reference")?;
    let baseline = read_required_json(&path("MSL_RECORD_BASELINE")?, "baseline")?;
    let gauge = shard_speed_frame(&reference, &baseline, None)?.map(|(_, gauge)| gauge);
    let observations = compile_observations(
        &results,
        gauge.as_ref().map_err(String::as_str),
        &model_shards(&reference),
    );
    let committed = msl_workspace_root().join(COMPILE_CEILINGS_FILE_REL);
    let ceilings = CompileCeilings::load(&committed)
        .map_err(|why| io::Error::other(format!("{}: {why}", committed.display())))?;
    let recorded = ceilings.recorded_from(&observations);
    let outcome = ceilings.judge(&observations);
    for line in &outcome.inconclusive {
        eprintln!("inconclusive: {line}");
    }
    println!(
        "{}",
        serde_json::to_string_pretty(&recorded).map_err(io::Error::other)?
    );
    Ok(())
}
