use super::*;
use tempfile::tempdir;

#[cfg(test)]
fn model_result(name: &str) -> MslModelResult {
    let mut result = phase_error_result(name.to_string(), "Success", None, None);
    result.is_balanced = Some(true);
    result.initial_balance_ok = Some(true);
    result.ir_solve_file = Some(format!("ir_solve/{name}.json"));
    result.ic_status = Some("ic_ok".to_string());
    result.sim_status = Some("sim_ok".to_string());
    result
}

#[test]
fn merge_shard_summaries_concatenates_and_sums() {
    let mut a = empty_summary(100, 2);
    a.total_models = 3;
    a.sim_target_models = vec!["A".into(), "C".into()];
    a.model_results = vec![model_result("A"), model_result("C")];

    let mut b = empty_summary(100, 2);
    b.total_models = 2;
    b.sim_target_models = vec!["B".into()];
    b.model_results = vec![model_result("B")];

    let merged = merge_shard_summaries(vec![a, b]).expect("merge");
    assert_eq!(merged.total_models, 5, "total_models summed across shards");
    assert_eq!(
        merged.total_mo_files, 100,
        "full-set discovery carried over"
    );
    assert_eq!(merged.parse_errors, 2, "full-set discovery carried over");
    assert_eq!(
        merged.model_results.len(),
        3,
        "model_results concatenated (stripes tile the set)"
    );
    assert_eq!(merged.sim_target_models.len(), 3, "sim targets unioned");
    assert_eq!(merged.sim_attempted, 3, "sim statuses recomputed");
    assert_eq!(merged.sim_ok, 3, "sim successes recomputed");
}

#[test]
fn merge_shard_summaries_rejects_discovery_mismatch() {
    // Shards from different source roots (differing full-set discovery) must not
    // silently merge into a bogus aggregate.
    let a = empty_summary(100, 2);
    let b = empty_summary(999, 2);
    assert!(merge_shard_summaries(vec![a, b]).is_err());
    assert!(
        merge_shard_summaries(vec![]).is_err(),
        "empty input rejected"
    );
}

fn shard_summary(name: &str) -> MslSummary {
    let mut summary = empty_summary(100, 2);
    summary.total_models = 1;
    summary.sim_target_models = vec![name.to_string()];
    summary.model_results = vec![model_result(name)];
    summary
}

#[test]
fn compiler_only_rows_keep_their_origin_when_shard_summaries_merge() {
    let root = tempdir().unwrap();
    let dir = root.path().join("shard-7");
    fs::create_dir(&dir).unwrap();
    let path = dir.join("msl_results.json");
    let mut summary = shard_summary("Component");
    summary.sim_target_models.clear();
    summary.model_results[0].sim_status = None;
    summary.model_results[0].ic_status = None;
    let original = serde_json::to_value(&summary).unwrap();
    assert!(original["model_results"][0].get("compile_shard").is_none());
    write_json_fixture(&path, &original);
    let shards = load_shard_summaries(root.path()).unwrap();
    let merged = merge_shard_summaries(shards).unwrap();
    assert!(merged.sim_target_models.is_empty());
    let report = serde_json::to_value(&merged).unwrap();
    assert_eq!(report["model_results"][0]["compile_shard"], 7);

    summary.model_results[0].compile_shard = Some(3);
    write_json_fixture(&path, &serde_json::to_value(&summary).unwrap());
    let error = load_shard_summaries(root.path()).unwrap_err();
    assert!(error.contains("Component records shard 3"), "{error}");
}

fn write_json_fixture(path: &Path, payload: &Value) {
    fs::write(
        path,
        serde_json::to_vec_pretty(payload).expect("serialize fixture JSON"),
    )
    .expect("write fixture JSON");
}

fn shard_timing_fixture() -> Value {
    json!({
        "workers_used": 3,
        "omc_threads": 1,
        "batches_total": 1,
        "batches_ran": 1,
        "batches_skipped": 0,
        "batch_details": []
    })
}

fn shard_ratio_stats_fixture() -> Value {
    json!({
        "sample_count": 1,
        "min_ratio": 2.0,
        "median_ratio": 2.0,
        "mean_ratio": 2.0,
        "max_ratio": 2.0
    })
}

fn shard_trace_initial_condition_fixture() -> Value {
    json!({
        "models_compared": 1,
        "models_with_accurate_initial_conditions": 1,
        "models_with_initial_condition_deviation": 0,
        "models_with_unmeasured_initial_conditions": 0,
        "total_channels_compared": 1,
        "high_channels_total": 1,
        "near_channels_total": 0,
        "deviation_channels_total": 0,
        "severe_channels_total": 0,
        "violation_mass_total": 0.0,
        "mean_channel_bounded_normalized_error": 0.0,
        "max_channel_bounded_normalized_error": 0.0
    })
}

fn shard_trace_state_selection_fixture() -> Value {
    json!({
        "models_compared": 1,
        "exact_state_set_match_models": 1,
        "state_count_match_models": 1,
        "total_rumoca_states": 1,
        "total_omc_states": 1,
        "total_matching_states": 1,
        "total_rumoca_only_states": 0,
        "total_omc_only_states": 0,
        "max_model_state_set_difference": 0
    })
}

fn shard_flat_trace_summary_fixture() -> Value {
    json!({
        "models_compared": 1,
        "missing_trace_models": 0,
        "skipped_models": 0,
        "policy_excluded_models": 0,
        "trace_nonidentifiable_models": 0,
        "agreement_high": 1,
        "agreement_minor": 0,
        "agreement_deviation": 0,
        "total_channels_compared": 2,
        "bad_channels_total": 0,
        "severe_channels_total": 0,
        "violation_mass_total": 0.0,
        "models_with_any_channel_deviation": 0,
        "models_with_bad_channel": 0,
        "models_with_severe_channel": 0,
        "max_model_channel_deviation_percent": 0.0,
        "initial_condition": shard_trace_initial_condition_fixture(),
        "state_selection": shard_trace_state_selection_fixture()
    })
}

#[test]
fn collect_flat_trace_counts_sums_typed_boundaries() {
    let mut first = shard_flat_trace_summary_fixture();
    first["policy_excluded_models"] = json!(3);
    first["trace_nonidentifiable_models"] = json!(1);
    let mut second = shard_flat_trace_summary_fixture();
    second["policy_excluded_models"] = json!(2);
    second["trace_nonidentifiable_models"] = json!(4);

    let counts = collect_flat_trace_counts(&[&first, &second]).expect("merge trace counts");

    assert_eq!(counts.policy_excluded, 5);
    assert_eq!(counts.trace_nonidentifiable, 5);
}

fn shard_omc_model_fixture() -> Value {
    json!({
        "status": "success",
        "sim_system_seconds": 2.0,
        "total_system_seconds": 5.0,
        "omc_wall_seconds": 3.0,
        "rumoca_status": "sim_ok",
        "rumoca_sim_seconds": 1.0,
        "rumoca_sim_run_seconds": 1.0,
        "rumoca_sim_build_seconds": 0.5,
        "rumoca_sim_wall_seconds": 1.5
    })
}

fn shard_omc_reference_fixture(model: &str) -> Value {
    json!({
        "msl_version": "v4.1.0",
        "omc_version": "OpenModelica 1.26.1",
        "total_models": 1,
        "timing": shard_timing_fixture(),
        "runtime_comparison": { "ratio_stats": {
            "system_ratio_both_success": shard_ratio_stats_fixture(),
            "wall_ratio_both_success": shard_ratio_stats_fixture()
        }},
        "trace_comparison": shard_flat_trace_summary_fixture(),
        "models": { model: shard_omc_model_fixture() },
        "omc_assertion_failures": {
            "model_count": 0,
            "assertion_count": 0,
            "examples": [],
            "models": []
        }
    })
}

fn shard_trace_model_fixture(model: &str) -> Value {
    use rumoca_sim::sim_trace_compare::InitialConditionStats;

    json!({
        "model_name": model,
        "compared_variables": 2,
        "samples_compared": 10,
        "bounded_normalized_l1_score": 0.0,
        "mean_channel_bounded_normalized_l1": 0.0,
        "max_channel_bounded_normalized_l1": 0.0,
        "channel_high_count": 2,
        "channel_minor_count": 0,
        "channel_deviation_count": 0,
        "channel_severe_count": 0,
        "channel_high_percent": 1.0,
        "channel_minor_percent": 0.0,
        "channel_deviation_percent": 0.0,
        "channel_severe_percent": 0.0,
        "channel_violation_mass": 0.0,
        "initial_condition": InitialConditionStats {
            channels_compared: 1,
            high_count: 1,
            high_percent: 100.0,
            ..InitialConditionStats::default()
        },
        "worst_variables": [{
            "name": "x",
            "shape": "within_tolerance",
            "samples": 10,
            "integral_duration": 1.0,
            "integral_abs_error": 0.0,
            "mean_abs_error": 0.0,
            "normalization_scale": 1.0,
            "normalized_l1_error": 0.0,
            "bounded_normalized_l1_error": 0.0,
            "normalized_max_abs_error": 0.0
        }],
        "rumoca_sim_wall_seconds": 1.5,
        "rumoca_sim_seconds": 1.0,
        "rumoca_sim_build_seconds": 0.5,
        "rumoca_sim_run_seconds": 1.0,
        "omc_sim_system_seconds": 2.0,
        "omc_total_system_seconds": 5.0,
        "omc_wall_seconds": 3.0
    })
}

fn shard_trace_comparison_fixture(model: &str) -> Value {
    json!({
        "models_candidate": 1,
        "shape_counts": { "within_tolerance": 1 },
        "models": { model: shard_trace_model_fixture(model) },
        "missing_trace": {},
        "skipped": {},
        "trace_nonidentifiable": {}
    })
}

fn write_shard_fixture(dir: &Path, shard: usize, model: &str) {
    let shard_dir = dir.join(format!("shard-{shard}"));
    fs::create_dir_all(&shard_dir).expect("create shard dir");
    write_json_fixture(
        &shard_dir.join("msl_results.json"),
        &serde_json::to_value(shard_summary(model)).expect("serialize summary"),
    );
    write_json_fixture(
        &shard_dir.join(SHARD_OMC_REFERENCE_FILE),
        &shard_omc_reference_fixture(model),
    );
    write_json_fixture(
        &shard_dir.join(SHARD_TRACE_COMPARISON_FILE),
        &shard_trace_comparison_fixture(model),
    );
}

#[test]
fn merge_shard_parity_artifacts_writes_full_omc_and_trace_inputs() {
    use rumoca_sim::sim_trace_compare::{TraceCertificationProfile, TraceRandomOpKind};

    let temp = tempdir().expect("tempdir");
    let shard_root = temp.path().join("shards");
    let results_dir = temp.path().join("results");
    write_shard_fixture(&shard_root, 1, "Modelica.Blocks.Examples.A");
    write_shard_fixture(&shard_root, 2, "Modelica.Blocks.Examples.B");
    let second = shard_root.join("shard-2");
    let nonidentifiable = "Modelica.Blocks.Examples.C";
    let exit = TraceExitRecord::trace_nonidentifiable(TraceCertificationProfile::stochastic(vec![
        TraceRandomOpKind::ImpureRandom,
    ]));
    let mut second_omc = read_shard_json(&second, SHARD_OMC_REFERENCE_FILE).unwrap();
    second_omc["total_models"] = json!(2);
    second_omc["models"][nonidentifiable] = shard_omc_model_fixture();
    second_omc["trace_comparison"]["trace_nonidentifiable_models"] = json!(1);
    write_json_fixture(&second.join(SHARD_OMC_REFERENCE_FILE), &second_omc);
    let mut second_trace = read_shard_json(&second, SHARD_TRACE_COMPARISON_FILE).unwrap();
    second_trace["models_candidate"] = json!(2);
    second_trace["trace_nonidentifiable_models"] = json!(1);
    second_trace["trace_nonidentifiable"][nonidentifiable] = json!(exit);
    write_json_fixture(&second.join(SHARD_TRACE_COMPARISON_FILE), &second_trace);

    merge_shard_parity_artifacts(&shard_root, &results_dir).expect("merge parity artifacts");

    let omc = read_shard_json(&results_dir, SHARD_OMC_REFERENCE_FILE).expect("read merged OMC");
    let trace =
        read_shard_json(&results_dir, SHARD_TRACE_COMPARISON_FILE).expect("read merged trace");
    assert_eq!(json_usize(&omc, &["total_models"]), Some(3));
    assert_eq!(
        omc.get("omc_version").and_then(Value::as_str),
        Some("OpenModelica 1.26.1")
    );
    assert_eq!(
        json_usize(
            &omc,
            &[
                "runtime_comparison",
                "ratio_stats",
                "system_ratio_both_success",
                "sample_count"
            ]
        ),
        Some(3)
    );
    assert_eq!(
        json_usize(&omc, &["trace_comparison", "models_compared"]),
        Some(2)
    );
    assert_eq!(json_usize(&trace, &["models_compared"]), Some(2));
    assert_eq!(trace["models_candidate"], json!(3));
    assert_eq!(trace["shape_counts"], json!({ "within_tolerance": 2 }));
    assert_eq!(
        TraceExitRecord::deserialize(&trace["trace_nonidentifiable"][nonidentifiable]).unwrap(),
        exit
    );
    for (field, count) in [
        ("policy_excluded_models", 0),
        ("trace_nonidentifiable_models", 1),
    ] {
        assert_eq!(
            json_usize(&omc, &["trace_comparison", field]),
            Some(count),
            "merged OMC summary must retain typed trace boundary `{field}`"
        );
        assert_eq!(
            json_usize(&trace, &[field]),
            Some(count),
            "merged trace report must retain typed trace boundary `{field}`"
        );
    }
    assert_eq!(
        trace.get("models").and_then(Value::as_object).map(Map::len),
        Some(2)
    );
}

#[test]
fn trace_candidate_validation_refuses_duplicate_missing_and_unexpected_outcomes() {
    let first = "A".to_string();
    let second = "B".to_string();
    let other = "C".to_string();
    let omc_models = Map::from_iter([
        (first.clone(), shard_omc_model_fixture()),
        (second.clone(), shard_omc_model_fixture()),
        (other.clone(), json!({ "rumoca_status": "sim_failed" })),
    ]);
    assert_eq!(
        validate_trace_candidate_outcomes(&omc_models, [&first, &second]),
        Ok(2)
    );
    for (names, error) in [
        (vec![&first, &first], "multiple trace outcomes for 'A'"),
        (vec![&first], "trace candidate 'B' has no outcome"),
        (vec![&first, &other], "trace outcome for non-candidate 'C'"),
    ] {
        let problem = validate_trace_candidate_outcomes(&omc_models, names).unwrap_err();
        assert!(problem.ends_with(error), "{problem}");
    }
}

/// Each shard ran its own OMC pool and its own rumoca simulation pool, so the
/// merged timing keeps the per-shard worker counts and records the shard
/// count; summing them would report contention no host saw.
#[test]
fn merged_omc_timing_keeps_per_shard_worker_counts() {
    let shard = json!({
        "timing": {
            "workers_used": 2,
            "rumoca_sim_workers": 2,
            "omc_threads": 1,
            "batches_total": 3,
            "batches_ran": 3,
            "batches_skipped": 0,
            "batch_details": []
        }
    });
    let merged = merge_timing_payload(&[shard.clone(), shard.clone(), shard]);
    assert_eq!(merged["workers_used"], json!(2));
    assert_eq!(merged["rumoca_sim_workers"], json!(2));
    assert_eq!(merged["shards"], json!(3));
    assert_eq!(merged["batches_ran"], json!(9));
}

/// The merged runtime statistics count exactly the models that have a runtime
/// ratio, the ones the gate records per model: otherwise a snapshot's
/// `sample_count` and medians disagree with its own `runtime_model_ratios`.
#[test]
fn merged_runtime_stats_count_exactly_the_models_with_a_runtime_ratio() {
    let timed = |run: f64, wall: Option<f64>| {
        let mut model = json!({
            "status": "success", "rumoca_status": "sim_ok",
            "rumoca_sim_run_seconds": run, "rumoca_sim_seconds": 0.8,
            "rumoca_sim_wall_seconds": 1.0, "sim_system_seconds": 2.0,
        });
        if let Some(wall) = wall {
            model["omc_wall_seconds"] = json!(wall);
        }
        model
    };
    let mut models = Map::new();
    models.insert("Timed".into(), timed(0.5, Some(4.0)));
    // A run phase that rounds to zero falls back to the simulation time.
    models.insert("ZeroRunPhase".into(), timed(0.0, Some(4.0)));
    // No OMC wall time: no ratio at all, so in neither statistic.
    models.insert("NoOmcWall".into(), timed(0.5, None));
    models.insert("NoOmcWallEither".into(), timed(0.5, None));
    let with_ratio = models
        .values()
        .filter(|model| model_runtime_ratio(&RuntimeSeconds::from_model_json(model)).is_some())
        .count();
    assert_eq!(with_ratio, 2);
    let comparison = build_runtime_comparison(&models);
    for bucket in ["system_ratio_both_success", "wall_ratio_both_success"] {
        assert_eq!(
            json_usize(&comparison, &["ratio_stats", bucket, "sample_count"]),
            Some(with_ratio),
            "{bucket}"
        );
    }
}

/// A shard's runner class is taken from its own timings, and only when it
/// recorded both its CPU and its subnormal multiply cost.
#[test]
fn a_shard_runner_class_needs_its_cpu_and_its_multiply_cost() {
    let timings = json!({
        "runner_cpu": "Intel(R) Xeon(R) 6975P-C",
        "subnormal_multiply_ratio": 245.0,
        "window": {},
    });
    assert_eq!(
        shard_runner_class(&timings),
        Some(json!({ "cpu": "Intel(R) Xeon(R) 6975P-C", "r_s": 245.0 }))
    );
    assert_eq!(shard_runner_class(&json!({ "runner_cpu": "x" })), None);
    assert_eq!(
        shard_runner_class(&json!({ "subnormal_multiply_ratio": 1.0 })),
        None
    );
}

#[test]
fn each_shard_reports_its_two_timing_windows_and_their_gap() {
    let rumoca = json!({ "started_unix_seconds": 100.0, "finished_unix_seconds": 400.0 });
    let omc = json!({ "started_unix_seconds": 460.0, "finished_unix_seconds": 900.0 });
    let windows = shard_timing_windows(&[(3, Some(&rumoca), Some(&omc)), (4, None, Some(&omc))]);
    assert_eq!(windows[0]["shard"], 3);
    assert_eq!(windows[0]["gap_seconds"], 60.0);
    assert_eq!(windows[1]["gap_seconds"], Value::Null);
}
