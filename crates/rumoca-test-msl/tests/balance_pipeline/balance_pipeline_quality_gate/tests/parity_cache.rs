use super::*;
use std::collections::BTreeMap;

mod init_xml;

const OMC_INIT_XML: &[u8] =
    br#"<ModelVariables><ScalarVariable name="x" classType="rSta"/></ModelVariables>"#;

fn write_omc_init_xml(root: &Path, model: &str, xml: &[u8]) -> PathBuf {
    let relative = Path::new("omc_sim_work").join(
        rumoca_test_msl::msl_tools::common::omc_init_xml_file_name(model),
    );
    fs::create_dir_all(root.join("omc_sim_work")).expect("mkdir OMC work");
    fs::write(root.join(&relative), xml).expect("write exact OMC init XML");
    relative
}

fn valid_simulation_parity_payload() -> Value {
    json!({
        "total_models": 7,
        "runtime_comparison": { "ratio_stats": {
            "system_ratio_both_success": {
                "sample_count": 5,
                "min_ratio": 0.5,
                "median_ratio": 0.9,
                "mean_ratio": 1.0,
                "max_ratio": 1.3
            },
            "wall_ratio_both_success": {
                "sample_count": 5,
                "min_ratio": 0.4,
                "median_ratio": 0.8,
                "mean_ratio": 0.9,
                "max_ratio": 1.4
            }
        }},
        "trace_comparison": {
            "models_compared": 7,
            "missing_trace_models": 0,
            "skipped_models": 0,
            "agreement_high": 5,
            "agreement_minor": 1,
            "agreement_deviation": 1,
            "min_model_bounded_normalized_l1": 0.01,
            "median_model_bounded_normalized_l1": 0.02,
            "mean_model_bounded_normalized_l1": 0.03,
            "max_model_bounded_normalized_l1": 0.08,
            "state_selection": {
                "models_compared": 7,
                "exact_state_set_match_models": 7,
                "state_count_match_models": 7,
                "exact_state_set_match_percent": 100.0,
                "state_count_match_percent": 100.0,
                "total_rumoca_states": 7,
                "total_omc_states": 7,
                "total_matching_states": 7,
                "total_rumoca_only_states": 0,
                "total_omc_only_states": 0,
                "max_model_state_set_difference": 0
            }
        },
        "omc_assertion_failures": { "model_count": 0, "models": [] }
    })
}

#[test]
fn simulation_parity_cache_requires_runtime_and_trace_metrics() {
    fn write_payload(path: &Path, payload: &Value) {
        std::fs::write(
            path,
            serde_json::to_vec(payload).expect("serialize payload"),
        )
        .expect("write payload");
    }
    fn assert_cache_metric_check(path: &Path, payload: Value, expected: bool) {
        write_payload(path, &payload);
        let actual = simulation_parity_cache_has_required_metrics(path)
            .expect("check parity metrics payload");
        assert_eq!(actual, expected);
    }

    let dir = tempdir().expect("tempdir");
    let path = dir.path().join("omc_simulation_reference.json");

    let missing = json!({
        "runtime_comparison": { "ratio_stats": {
            "system_ratio_both_success": null,
            "wall_ratio_both_success": null
        }},
        "trace_comparison": { "models_compared": 0 }
    });
    assert_cache_metric_check(&path, missing, false);
    assert_cache_metric_check(&path, valid_simulation_parity_payload(), true);

    let assertion_failure = |model: &str| {
        let mut payload = valid_simulation_parity_payload();
        payload["omc_assertion_failures"] = json!({
            "model_count": 1,
            "models": [{ "model_name": model, "assertions": ["assert | error | x > 0"] }]
        });
        payload
    };
    assert_cache_metric_check(&path, assertion_failure("ModelicaTest.AssertDemo"), false);
    // A payload without the block, or without its count or list, is not read as none.
    let mut without = valid_simulation_parity_payload();
    without
        .as_object_mut()
        .unwrap()
        .remove("omc_assertion_failures");
    assert_cache_metric_check(&path, without.clone(), false);
    without["pipeline_progress"] = json!({ "omc_assertion_failure_models": 0 });
    assert_cache_metric_check(&path, without, false);
    for key in ["model_count", "models"] {
        let mut incomplete = valid_simulation_parity_payload();
        incomplete["omc_assertion_failures"]
            .as_object_mut()
            .unwrap()
            .remove(key);
        assert_cache_metric_check(&path, incomplete, false);
    }
    // A merged run keeps the first shard's `pipeline_progress`; its count is not read.
    let mut first_shard_says_none = assertion_failure("ModelicaTest.AssertDemo");
    first_shard_says_none["pipeline_progress"] = json!({ "omc_assertion_failure_models": 0 });
    assert_cache_metric_check(&path, first_shard_says_none, false);
    // The tracked list records this one's failure as a reference failure.
    assert_cache_metric_check(&path, assertion_failure(HEATING_SYSTEM), true);
}

const HEATING_SYSTEM: &str = "Modelica.Fluid.Examples.HeatingSystem";

fn assertion_parity(count: usize, models: &[&str]) -> MslParityGateInput {
    MslParityGateInput {
        total_models: None,
        omc_version: None,
        runtime_context: None,
        runtime_ratio_stats: None,
        runtime_model_ratios: IndexMap::new(),
        trace_accuracy_stats: None,
        omc_assertion_failure_models: count,
        omc_assertion_failures: Some(
            models
                .iter()
                .map(|model| OmcAssertionFailure {
                    model_name: (*model).to_string(),
                    assertions: vec![
                        "LOG_ASSERT | info | terminated at initialization".to_string(),
                    ],
                })
                .collect(),
        ),
    }
}

fn tracked_as(
    model: &str,
    kind: rumoca_msl_quality::TraceExceptionKind,
) -> BTreeMap<String, rumoca_test_msl::msl_tools::common::TraceException> {
    use rumoca_test_msl::msl_tools::common::{TraceException, TraceExceptionEvidence};
    BTreeMap::from([(
        model.to_string(),
        TraceException {
            kind,
            reason: "r".to_string(),
            evidence: TraceExceptionEvidence {
                facts: vec!["f".to_string()],
                commit: None,
                artifact: None,
            },
            retired_by: None,
        },
    )])
}

/// An OMC assertion failure passes the gate only as a tracked reference
/// failure; an untracked model, one tracked under another kind, and a run that
/// lists fewer models than it counts each refuse.
#[test]
fn only_a_tracked_reference_failure_excuses_an_omc_assertion() {
    use rumoca_msl_quality::TraceExceptionKind::{ModelIssue, ReferenceFailure};
    let tracked = tracked_as("A", ReferenceFailure);
    assert_eq!(
        omc_assertion_failure_refusal(&assertion_parity(0, &[]), &tracked),
        None
    );
    assert_eq!(
        omc_assertion_failure_refusal(&assertion_parity(1, &["A"]), &tracked),
        None
    );

    let refusal = omc_assertion_failure_refusal(&assertion_parity(2, &["A", "B"]), &tracked)
        .expect("an untracked assertion must refuse");
    assert!(
        refusal.contains("1 Modelica assertion failure model(s)"),
        "{refusal}"
    );
    assert!(refusal.contains("B: LOG_ASSERT"), "{refusal}");
    assert!(!refusal.contains("A: "), "{refusal}");

    let other_kind = tracked_as("A", ModelIssue);
    assert!(omc_assertion_failure_refusal(&assertion_parity(1, &["A"]), &other_kind).is_some());

    let mut no_block = assertion_parity(0, &[]);
    no_block.omc_assertion_failures = None;
    let missing = omc_assertion_failure_refusal(&no_block, &tracked)
        .expect("a payload without the assertion block must refuse");
    assert!(
        missing.contains("no `omc_assertion_failures` block"),
        "{missing}"
    );

    let unlisted = omc_assertion_failure_refusal(&assertion_parity(2, &["A"]), &tracked)
        .expect("an unlisted assertion model must refuse");
    assert!(
        unlisted.contains("counts 2") && unlisted.contains("lists 1"),
        "{unlisted}"
    );
}

/// The tracked list excuses HeatingSystem and nothing else in its kind's place.
#[test]
fn the_tracked_list_excuses_heating_system_as_a_reference_failure() {
    let tracked = tracked_trace_exceptions().expect("tracked exceptions");
    assert_eq!(
        omc_assertion_failure_refusal(&assertion_parity(1, &[HEATING_SYSTEM]), &tracked),
        None
    );
    assert!(
        omc_assertion_failure_refusal(
            &assertion_parity(1, &["Modelica.Fluid.Examples.HeatingSystemUntracked"]),
            &tracked
        )
        .is_some()
    );
}

/// The tracked list excuses the DC braking machine, whose OMC run stops on an
/// assertion right after initialization, and no other machine example with it.
#[test]
fn the_tracked_list_excuses_dc_braking_as_a_reference_failure() {
    const DC_BRAKING: &str =
        "Modelica.Electrical.Machines.Examples.InductionMachines.IMC_DCBraking";
    let tracked = tracked_trace_exceptions().expect("tracked exceptions");
    assert_eq!(
        omc_assertion_failure_refusal(&assertion_parity(1, &[DC_BRAKING]), &tracked),
        None
    );
    assert!(
        omc_assertion_failure_refusal(
            &assertion_parity(
                1,
                &["Modelica.Electrical.Machines.Examples.InductionMachines.IMC_Initialize"]
            ),
            &tracked
        )
        .is_some()
    );
}

#[test]
fn sanitize_simulation_parity_cache_payload_strips_rumoca_metrics() {
    let payload = json!({
        "runtime_comparison": {
            "ratio_stats": {
                "system_ratio_both_success": { "sample_count": 5 },
                "wall_ratio_both_success": { "sample_count": 5 }
            }
        },
        "trace_comparison": {
            "models_compared": 7
        },
        "target_selection": {
            "source_file": "/machine-specific/results/msl_simulation_targets.json",
            "rule": "explicit model list"
        },
        "models": {
            "A": {
                "status": "success",
                "trace_file": "sim_traces/omc/A.json",
                "result_file": "/machine-specific/results/omc_sim_work/A_res.csv",
                    "rumoca_status": "sim_ok",
                    "rumoca_ic_status": "ic_ok",
                    "rumoca_ic_seconds": 0.01,
                    "rumoca_sim_seconds": 1.0,
                "rumoca_sim_wall_seconds": 1.1,
                "rumoca_trace_file": "sim_traces/rumoca/A.json",
                "rumoca_trace_error": null
            }
        }
    });

    let sanitized = sanitize_simulation_parity_cache_payload(payload);
    assert!(
        sanitized.get("runtime_comparison").is_none(),
        "simulation parity cache should not preserve runtime comparison stats"
    );
    assert!(
        sanitized.get("trace_comparison").is_none(),
        "simulation parity cache should not preserve trace comparison stats"
    );
    assert!(
        sanitized.get("target_selection").is_none(),
        "cache should not retain a machine-specific target-list path"
    );
    let model = sanitized
        .get("models")
        .and_then(Value::as_object)
        .and_then(|models| models.get("A"))
        .and_then(Value::as_object)
        .expect("sanitized cache should preserve OMC model entry");
    assert_eq!(model.get("status").and_then(Value::as_str), Some("success"));
    assert_eq!(
        model.get("trace_file").and_then(Value::as_str),
        Some("sim_traces/omc/A.json")
    );
    assert!(
        model.get("result_file").is_none(),
        "cache should not retain a disposable machine-specific result path"
    );
    assert!(
        model.get("rumoca_status").is_none(),
        "cache should strip Rumoca status"
    );
    assert!(
        model.get("rumoca_ic_status").is_none(),
        "cache should strip Rumoca IC status"
    );
    assert!(
        model.get("rumoca_sim_seconds").is_none(),
        "cache should strip Rumoca runtime"
    );
    assert!(
        model.get("rumoca_sim_wall_seconds").is_none(),
        "cache should strip Rumoca wall runtime"
    );
    assert!(
        model.get("rumoca_trace_file").is_none(),
        "cache should strip Rumoca trace file"
    );
    assert!(
        model.get("rumoca_trace_error").is_none(),
        "cache should strip Rumoca trace error"
    );
}

#[test]
fn materialize_simulation_parity_cache_entry_strips_stale_rumoca_metrics() {
    let temp = tempdir().expect("tempdir");
    let cache_path = temp.path().join("cache.json");
    let active_path = temp.path().join("active.json");
    let relative_trace = Path::new("sim_traces/omc/A.json");
    let cached_trace = cache_path.with_extension("artifacts").join(relative_trace);
    fs::create_dir_all(cached_trace.parent().expect("cached trace parent"))
        .expect("mkdir cached trace parent");
    fs::write(&cached_trace, b"cached OMC trace").expect("write cached OMC trace");
    write_omc_init_xml(&cache_path.with_extension("artifacts"), "A", OMC_INIT_XML);
    fs::write(
        &cache_path,
        serde_json::to_vec_pretty(&json!({
            "cache_omc_artifact_blake3": {
                "sim_traces/omc/A.json": blake3::hash(b"cached OMC trace").to_hex().to_string(),
                "omc_sim_work/A_init.xml": blake3::hash(OMC_INIT_XML).to_hex().to_string()
            },
            "runtime_comparison": {
                "ratio_stats": {
                    "system_ratio_both_success": { "sample_count": 5 },
                    "wall_ratio_both_success": { "sample_count": 5 }
                }
            },
            "trace_comparison": {
                "models_compared": 7
            },
            "models": {
                "A": {
                    "status": "success",
                    "trace_file": "sim_traces/omc/A.json",
                    "rumoca_status": "sim_ok",
                    "rumoca_ic_status": "ic_ok",
                    "rumoca_trace_file": "sim_traces/rumoca/A.json"
                }
            }
        }))
        .expect("serialize cache payload"),
    )
    .expect("write cache payload");

    materialize_simulation_parity_cache_entry(&cache_path, &active_path)
        .expect("materialize sanitized cache");

    let active: Value = serde_json::from_slice(&fs::read(&active_path).expect("read active"))
        .expect("parse active payload");
    assert!(
        active.get("runtime_comparison").is_none(),
        "active simulation reference should not inherit cached runtime comparison"
    );
    assert!(
        active.get("trace_comparison").is_none(),
        "active simulation reference should not inherit cached trace comparison"
    );
    let model = active
        .get("models")
        .and_then(Value::as_object)
        .and_then(|models| models.get("A"))
        .and_then(Value::as_object)
        .expect("materialized active payload should preserve model entry");
    assert_eq!(model.get("status").and_then(Value::as_str), Some("success"));
    assert!(
        model.get("rumoca_status").is_none(),
        "active simulation reference should drop cached Rumoca status"
    );
    assert!(
        model.get("rumoca_ic_status").is_none(),
        "active simulation reference should drop cached Rumoca IC status"
    );
    assert!(
        model.get("rumoca_trace_file").is_none(),
        "active simulation reference should drop cached Rumoca trace path"
    );
}

#[test]
fn simulation_parity_cache_carries_omc_traces_between_results_runs() {
    let temp = tempdir().expect("tempdir");
    let first_results = temp.path().join("first-results");
    let second_results = temp.path().join("second-results");
    let active_path = first_results.join("omc_simulation_reference.json");
    let cache_path = temp.path().join("cache/simulation/key.json");
    let relative_trace = Path::new("sim_traces/omc/A.json");
    fs::create_dir_all(
        first_results
            .join(relative_trace)
            .parent()
            .expect("trace parent"),
    )
    .expect("mkdir trace parent");
    fs::write(first_results.join(relative_trace), b"omc trace bytes").expect("write OMC trace");
    let relative_xml = write_omc_init_xml(&first_results, "A", OMC_INIT_XML);
    fs::write(
        &active_path,
        serde_json::to_vec_pretty(&json!({
            "models": {
                "A": {
                    "status": "success",
                    "trace_file": "sim_traces/omc/A.json"
                }
            }
        }))
        .expect("serialize active payload"),
    )
    .expect("write active payload");

    persist_simulation_parity_cache_entry(&active_path, &cache_path)
        .expect("persist parity cache and OMC trace");
    let second_active_path = second_results.join("omc_simulation_reference.json");
    materialize_simulation_parity_cache_entry(&cache_path, &second_active_path)
        .expect("materialize parity cache and OMC trace");

    assert_eq!(
        fs::read(second_results.join(relative_trace)).expect("read restored OMC trace"),
        b"omc trace bytes"
    );
    assert_eq!(
        fs::read(second_results.join(relative_xml)).expect("read restored OMC init XML"),
        OMC_INIT_XML
    );
}

/// A tight reference is one of the model's OMC artifacts: the cache carries it
/// between results directories with the normal trace, and a cached copy that
/// no longer matches its digest invalidates the entry.
#[test]
fn simulation_parity_cache_carries_and_validates_the_declared_tight_reference() {
    let temp = tempdir().expect("tempdir");
    let first_results = temp.path().join("first-results");
    let second_results = temp.path().join("second-results");
    let active_path = first_results.join("omc_simulation_reference.json");
    let cache_path = temp.path().join("cache/simulation/key.json");
    let relative_trace = Path::new("sim_traces/omc/A.json");
    let comparison = Path::new("sim_traces/omc/A.reference.json");
    let relative_tight = Path::new("sim_traces/omc/A.tight.json");
    fs::create_dir_all(first_results.join("sim_traces/omc")).expect("mkdir trace dir");
    fs::write(first_results.join(relative_trace), b"omc trace bytes").expect("write OMC trace");
    fs::write(first_results.join(comparison), b"comparison").expect("write comparison");
    fs::write(first_results.join(relative_tight), b"tight trace bytes").expect("write tight trace");
    write_omc_init_xml(&first_results, "A", OMC_INIT_XML);
    fs::write(
        &active_path,
        serde_json::to_vec_pretty(&json!({
            "msl_version": "4.1.0",
            "omc_version": "OpenModelica 1.26.1",
            "use_experiment_stop_time": true,
            "timing": { "batch_timeout_seconds": 600 },
            "models": {
                "A": {
                    "status": "success",
                    "trace_file": "sim_traces/omc/A.json",
                    "comparison_reference": {
                        "outcome": { "state": "trace", "file": "sim_traces/omc/A.reference.json", "tolerance": 1e-8 }
                    },
                    "tight_reference": {
                        "state": "trace",
                        "file": "sim_traces/omc/A.tight.json",
                        "tolerance": 1e-8
                    }
                }
            }
        }))
        .expect("serialize active payload"),
    )
    .expect("write active payload");

    persist_simulation_parity_cache_entry(&active_path, &cache_path)
        .expect("persist parity cache with its tight reference");
    let second_active_path = second_results.join("omc_simulation_reference.json");
    materialize_simulation_parity_cache_entry(&cache_path, &second_active_path)
        .expect("materialize parity cache with its tight reference");
    assert_eq!(
        fs::read(second_results.join(comparison)).unwrap(),
        b"comparison"
    );
    assert_eq!(
        fs::read(second_results.join(relative_tight)).expect("read restored tight trace"),
        b"tight trace bytes"
    );
    let restored: Value =
        serde_json::from_slice(&fs::read(&second_active_path).expect("read restored payload"))
            .expect("parse restored payload");
    assert_eq!(
        restored["models"]["A"]["tight_reference"]["file"],
        "sim_traces/omc/A.tight.json"
    );

    let policy = SimulationParityCachePolicy {
        batch_timeout_seconds: 600,
        use_experiment_stop_time: true,
        stop_time_override: None,
    };
    let matches = || {
        simulation_parity_cache_matches(
            &cache_path,
            &["A".to_string()],
            "4.1.0",
            "OpenModelica 1.26.1",
            policy,
        )
        .expect("cache validation should complete")
    };
    assert!(
        matches(),
        "a cache with its tight reference intact validates"
    );
    let cached_tight = cache_path.with_extension("artifacts").join(relative_tight);
    fs::write(&cached_tight, b"stale tight trace").expect("corrupt cached tight trace");
    assert!(
        !matches(),
        "a tight reference that fails its digest invalidates the cache"
    );
    fs::remove_file(&cached_tight).expect("remove cached tight trace");
    assert!(
        !matches(),
        "a missing tight reference invalidates the cache"
    );
}

#[test]
fn simulation_parity_cache_rejects_missing_and_stale_traces() {
    let temp = tempdir().expect("tempdir");
    let results = temp.path().join("results");
    let active_path = results.join("omc_simulation_reference.json");
    let cache_path = temp.path().join("cache/simulation/key.json");
    let relative_trace = Path::new("sim_traces/omc/A.json");
    fs::create_dir_all(results.join(relative_trace).parent().expect("trace parent"))
        .expect("mkdir trace parent");
    fs::write(results.join(relative_trace), b"valid OMC trace").expect("write OMC trace");
    write_omc_init_xml(&results, "A", OMC_INIT_XML);
    fs::write(
        &active_path,
        serde_json::to_vec_pretty(&json!({
            "msl_version": "4.1.0",
            "omc_version": "OpenModelica 1.26.1",
            "use_experiment_stop_time": true,
            "timing": { "batch_timeout_seconds": 600 },
            "models": {
                "A": {
                    "status": "success",
                    "trace_file": "sim_traces/omc/A.json"
                }
            }
        }))
        .expect("serialize active payload"),
    )
    .expect("write active payload");
    persist_simulation_parity_cache_entry(&active_path, &cache_path).expect("persist valid cache");
    let policy = SimulationParityCachePolicy {
        batch_timeout_seconds: 600,
        use_experiment_stop_time: true,
        stop_time_override: None,
    };
    let matches = || {
        simulation_parity_cache_matches(
            &cache_path,
            &["A".to_string()],
            "4.1.0",
            "OpenModelica 1.26.1",
            policy,
        )
        .expect("cache validation should complete")
    };
    assert!(matches(), "fresh cache trace should validate");

    let cached_trace = cache_path.with_extension("artifacts").join(relative_trace);
    fs::write(&cached_trace, b"stale OMC trace").expect("corrupt cached trace");
    assert!(!matches(), "digest mismatch must invalidate cache");
    fs::remove_file(&cached_trace).expect("remove cached trace");
    assert!(!matches(), "missing trace must invalidate cache");
}

#[test]
fn omc_parity_cache_is_shared_across_results_directories() {
    assert_eq!(
        omc_parity_cache_dir(),
        msl_cache_dir().join(OMC_PARITY_CACHE_DIR_REL)
    );
}

#[test]
fn parity_total_models_guard_checks_stale_and_matching_counts() {
    let path = PathBuf::from("/tmp/omc_simulation_reference.json");
    let stale = MslParityGateInput {
        total_models: Some(1),
        omc_version: Some("OpenModelica 1.26.1".to_string()),
        runtime_context: None,
        runtime_ratio_stats: None,
        runtime_model_ratios: IndexMap::new(),
        trace_accuracy_stats: None,
        omc_assertion_failure_models: 0,
        omc_assertion_failures: Some(Vec::new()),
    };
    let err = validate_parity_total_models(&path, &stale, 180).expect_err("must fail stale count");
    assert!(
        err.to_string().contains("is stale"),
        "unexpected error: {err}"
    );
    let matching = MslParityGateInput {
        total_models: Some(180),
        omc_version: Some("OpenModelica 1.26.1".to_string()),
        runtime_context: None,
        runtime_ratio_stats: None,
        runtime_model_ratios: IndexMap::new(),
        trace_accuracy_stats: None,
        omc_assertion_failure_models: 0,
        omc_assertion_failures: Some(Vec::new()),
    };
    validate_parity_total_models(&path, &matching, 180).expect("matching count should pass");
}

#[test]
fn parity_target_set_cache_key_is_order_insensitive() {
    let lhs = parity_target_set_cache_key(
        &["B".to_string(), "A".to_string()],
        "v4.1.0",
        "OpenModelica 1.26.1",
    );
    let rhs = parity_target_set_cache_key(
        &["A".to_string(), "B".to_string()],
        "4.1.0",
        "OpenModelica 1.26.1",
    );
    assert_eq!(lhs, rhs, "cache key should ignore target order");
}

#[test]
fn parity_target_set_cache_key_changes_with_models_or_versions() {
    let base = parity_target_set_cache_key(
        &["A".to_string(), "B".to_string()],
        "4.1.0",
        "OpenModelica 1.26.1",
    );
    let diff_models =
        parity_target_set_cache_key(&["A".to_string()], "4.1.0", "OpenModelica 1.26.1");
    let diff_msl = parity_target_set_cache_key(
        &["A".to_string(), "B".to_string()],
        "4.2.0",
        "OpenModelica 1.26.1",
    );
    let diff_omc = parity_target_set_cache_key(
        &["A".to_string(), "B".to_string()],
        "4.1.0",
        "OpenModelica 1.27.0",
    );
    assert_ne!(base, diff_models);
    assert_ne!(base, diff_msl);
    assert_ne!(base, diff_omc);
}

#[test]
fn simulation_parity_cache_key_changes_with_policy() {
    let base = simulation_parity_cache_key(
        &["A".to_string(), "B".to_string()],
        "4.1.0",
        "OpenModelica 1.26.1",
        SimulationParityCachePolicy {
            batch_timeout_seconds: 600,
            use_experiment_stop_time: true,
            stop_time_override: None,
        },
    );
    let diff_timeout = simulation_parity_cache_key(
        &["A".to_string(), "B".to_string()],
        "4.1.0",
        "OpenModelica 1.26.1",
        SimulationParityCachePolicy {
            batch_timeout_seconds: 900,
            use_experiment_stop_time: true,
            stop_time_override: None,
        },
    );
    let diff_override = simulation_parity_cache_key(
        &["A".to_string(), "B".to_string()],
        "4.1.0",
        "OpenModelica 1.26.1",
        SimulationParityCachePolicy {
            batch_timeout_seconds: 600,
            use_experiment_stop_time: false,
            stop_time_override: Some(30.0),
        },
    );
    assert_ne!(base, diff_timeout);
    assert_ne!(base, diff_override);
}

#[test]
fn simulation_parity_cache_policy_uses_the_effective_omc_timeout() {
    assert_eq!(
        current_simulation_parity_cache_policy().batch_timeout_seconds,
        omc_sim_reference_timeout_secs()
    );
}

#[test]
fn simulation_parity_cache_matches_rejects_mismatched_policy() {
    let temp = tempdir().expect("tempdir");
    let path = temp.path().join("omc_simulation_reference.json");
    fs::write(
        &path,
        serde_json::to_vec_pretty(&json!({
            "msl_version": "4.1.0",
            "omc_version": "OpenModelica 1.26.1",
            "stop_time": 10.0,
            "use_experiment_stop_time": true,
            "timing": {
                "batch_timeout_seconds": 600
            },
            "models": {
                "A": { "status": "error" },
                "B": { "status": "error" }
            },
            "cache_omc_artifact_blake3": {}
        }))
        .expect("serialize cache payload"),
    )
    .expect("write cache payload");

    let matching = SimulationParityCachePolicy {
        batch_timeout_seconds: 600,
        use_experiment_stop_time: true,
        stop_time_override: None,
    };
    let mismatched_timeout = SimulationParityCachePolicy {
        batch_timeout_seconds: 900,
        ..matching
    };
    let mismatched_override = SimulationParityCachePolicy {
        batch_timeout_seconds: 600,
        use_experiment_stop_time: false,
        stop_time_override: Some(30.0),
    };
    assert!(
        simulation_parity_cache_matches(
            &path,
            &["A".to_string(), "B".to_string()],
            "4.1.0",
            "OpenModelica 1.26.1",
            matching,
        )
        .expect("matching policy should parse"),
        "matching simulation policy should reuse cache entry"
    );
    assert!(
        !simulation_parity_cache_matches(
            &path,
            &["A".to_string(), "B".to_string()],
            "4.1.0",
            "OpenModelica 1.26.1",
            mismatched_timeout,
        )
        .expect("mismatched timeout should parse"),
        "batch-timeout drift should invalidate cache entry"
    );
    assert!(
        !simulation_parity_cache_matches(
            &path,
            &["A".to_string(), "B".to_string()],
            "4.1.0",
            "OpenModelica 1.26.1",
            mismatched_override,
        )
        .expect("mismatched override should parse"),
        "stop-time policy drift should invalidate cache entry"
    );
}

/// A re-measured model changes a shard's target set but no model's OMC result:
/// the in-place reference, which carries no copied artifacts, is resumed
/// rather than regenerated. Another OMC or policy still regenerates it.
#[test]
fn a_reference_for_other_targets_is_resumed_unless_its_policy_differs() {
    let temp = tempdir().expect("tempdir");
    let path = temp.path().join("omc_simulation_reference.json");
    fs::write(
        &path,
        serde_json::to_vec_pretty(&json!({
            "msl_version": "4.1.0",
            "omc_version": "OpenModelica 1.26.1",
            "use_experiment_stop_time": true,
            "timing": { "batch_timeout_seconds": 600 },
            "models": {
                "A": { "status": "success", "trace_file": "sim_traces/omc/A.json" },
                "B": { "status": "error" }
            }
        }))
        .expect("serialize reference"),
    )
    .expect("write reference");
    let policy = SimulationParityCachePolicy {
        batch_timeout_seconds: 600,
        use_experiment_stop_time: true,
        stop_time_override: None,
    };
    let targets = ["A".to_string(), "C".to_string()];
    let reusable = |omc: &str, policy| {
        simulation_parity_reference_is_reusable(&path, "4.1.0", omc, policy).expect("parse")
    };
    assert!(
        !simulation_parity_cache_matches(&path, &targets, "4.1.0", "OpenModelica 1.26.1", policy)
            .expect("parse"),
        "another target set is a cache miss"
    );
    assert!(
        reusable("OpenModelica 1.26.1", policy),
        "and the reference is resumed"
    );
    assert!(
        !reusable("OpenModelica 1.27.0", policy),
        "another OMC regenerates it"
    );
    assert!(
        !reusable(
            "OpenModelica 1.26.1",
            SimulationParityCachePolicy {
                batch_timeout_seconds: 900,
                ..policy
            }
        ),
        "another batch timeout regenerates it"
    );
    assert!(
        !reusable(
            "OpenModelica 1.26.1",
            SimulationParityCachePolicy {
                stop_time_override: Some(30.0),
                ..policy
            }
        ),
        "another stop time regenerates it"
    );
    assert!(
        !simulation_parity_reference_is_reusable(
            &temp.path().join("absent.json"),
            "4.1.0",
            "OpenModelica 1.26.1",
            policy
        )
        .expect("absent"),
        "no reference regenerates"
    );
}
