//! Rule B's calibration pass: the pinned calibration set
//! (`rumoca_msl_quality::speed::CALIBRATION_MODELS`), OMC-timed fresh on every
//! shard after the shard's own timed pass, so every shard's runner speed is
//! measured on the same work and the speeds compare directly. A cached section
//! is reused only when it was taken in this same CI run, attempt and runner
//! (the refresh that follows a re-measure, on the shard that just timed it);
//! any other cached timing was taken on another runner and is timed again.

use super::*;
use rumoca_msl_quality::speed::CALIBRATION_MODELS;

/// The context a timing of this process is taken under: the worker count, OMC
/// threads, host, and the CI run and runner.
pub(super) fn timing_context(args: &Args, workers: usize) -> Value {
    json!({
        "workers": workers,
        "omc_threads": args.omc_threads,
        "host": output::host_description(),
        "run": output::run_provenance(),
    })
}

/// The calibration section `cached` already holds when this same CI run,
/// attempt and runner (`current`) took it; outside CI (`current` null) nothing
/// is reused.
pub(super) fn reusable_calibration(cached: &Value, current: &Value) -> Option<Value> {
    if current.is_null() {
        return None;
    }
    let section = cached
        .get("calibration_timings")
        .filter(|section| !section.is_null())?;
    let taken_in = section
        .get("context")
        .and_then(|context| context.get("run"))?;
    (taken_in == current).then(|| section.clone())
}

/// The calibration section this run records: the timings this runner took
/// earlier in this same CI run (`current_run`), when the valid cached
/// reference at `omc_ref_json` holds them, or else a fresh pass (`time_fresh`).
pub(super) fn calibration_section(
    omc_ref_json: &Path,
    cache_valid: bool,
    current_run: &Value,
    time_fresh: impl FnOnce() -> Result<Value>,
) -> Result<Value> {
    let reused = cache_valid
        .then(|| std::fs::read_to_string(omc_ref_json).ok())
        .flatten()
        .and_then(|text| serde_json::from_str::<Value>(&text).ok())
        .and_then(|cached| reusable_calibration(&cached, current_run));
    match reused {
        Some(section) => {
            println!(
                "OMC calibration pass: reusing the timings this runner took earlier in this run"
            );
            Ok(section)
        }
        None => time_fresh(),
    }
}

/// Time the calibration set in a session pool of `workers`, like the timed
/// pass, and return the section the reference file records.
pub(super) fn time_calibration_set(args: &Args, workers: usize, paths: &MslPaths) -> Result<Value> {
    let models = CALIBRATION_MODELS
        .iter()
        .map(|model| (*model).to_string())
        .collect::<Vec<_>>();
    let config = session_pool_config(args, workers, paths, models.len())?;
    let job = TimedSimulation {
        stop_time: args.stop_time,
        use_experiment: args.use_experiment_stop_time,
        sim_timeout: Duration::from_secs(args.batch_timeout_seconds.max(1)),
        stop_starting_after: args.stop_starting_after,
    };
    let start = Instant::now();
    let mut timings = serde_json::Map::new();
    run_session_pool(&models, &config, &job, |idx, outcome| {
        timings.insert(
            models[idx].clone(),
            json!({
                "status": outcome.result.status,
                "omc_wall_seconds": outcome.result.omc_wall_seconds,
                "timed_out": outcome.timed_out,
            }),
        );
    });
    let elapsed = start.elapsed().as_secs_f64();
    println!(
        "OMC calibration pass: {} models in {elapsed:.1} s",
        models.len()
    );
    Ok(json!({
        "context": timing_context(args, workers),
        "elapsed_seconds": elapsed,
        "models": timings,
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cached_with_run(run: Value) -> Value {
        json!({ "calibration_timings": { "context": { "run": run }, "models": {} } })
    }

    /// The section is read from a valid cache when this run took it, and
    /// timed afresh otherwise: an invalid cache, a missing file or another
    /// run's section.
    #[test]
    fn the_section_is_reused_from_this_run_or_timed_afresh() {
        let dir = std::env::temp_dir().join(format!("msl-calibration-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("omc_simulation_reference.json");
        let here = json!({ "run_id": "1", "run_attempt": "1", "runner": "r1" });
        std::fs::write(&file, cached_with_run(here.clone()).to_string()).unwrap();
        let fresh = || Ok(json!("fresh"));
        assert_eq!(
            calibration_section(&file, true, &here, fresh).unwrap(),
            cached_with_run(here.clone())["calibration_timings"]
        );
        assert_eq!(
            calibration_section(&file, false, &here, fresh).unwrap(),
            json!("fresh")
        );
        let elsewhere = json!({ "run_id": "2", "run_attempt": "1", "runner": "r1" });
        assert_eq!(
            calibration_section(&file, true, &elsewhere, fresh).unwrap(),
            json!("fresh")
        );
        let missing = dir.join("missing.json");
        assert_eq!(
            calibration_section(&missing, true, &here, fresh).unwrap(),
            json!("fresh")
        );
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn a_calibration_from_this_run_attempt_and_runner_is_reused() {
        let here = json!({ "run_id": "1", "run_attempt": "1", "runner": "r1" });
        let cached = cached_with_run(here.clone());
        assert_eq!(
            reusable_calibration(&cached, &here),
            Some(cached["calibration_timings"].clone())
        );
    }

    #[test]
    fn any_other_calibration_is_timed_again() {
        let here = json!({ "run_id": "1", "run_attempt": "1", "runner": "r1" });
        for other in [
            json!({ "run_id": "1", "run_attempt": "1", "runner": "r2" }),
            json!({ "run_id": "1", "run_attempt": "2", "runner": "r1" }),
            json!({ "run_id": "2", "run_attempt": "1", "runner": "r1" }),
            Value::Null,
        ] {
            assert_eq!(reusable_calibration(&cached_with_run(other), &here), None);
        }
        // Outside CI nothing identifies the runner, so nothing is reused.
        assert_eq!(
            reusable_calibration(&cached_with_run(Value::Null), &Value::Null),
            None
        );
        // No section, or a null one, is nothing to reuse.
        assert_eq!(reusable_calibration(&json!({}), &here), None);
        assert_eq!(
            reusable_calibration(&json!({ "calibration_timings": null }), &here),
            None
        );
    }
}
