use super::{
    super::VerifyMslParityArgs, BaselineChoice, CompilerContractMigrationHeader,
    DistributionMedian, InitialConditionStats, MSL_QUALITY_BASELINE_ASSET_URL,
    MSL_QUALITY_GATE_VERSION, MetricSchemaMigration, MslQualityBaselineHeader, OmcContextMigration,
    PartialClassificationMigration, PromotedBaselineBridge, RuntimeRatioStats, StateSelectionStats,
    TraceAccuracyStats, choose_baseline, ensure_initialization_not_lost, load_baseline_header,
    per_model_migration::ensure_trace_error_not_raised, require_promoted_asset,
    reviewed_affected_partial_models, reviewed_partial_model_names, reviewed_solve_timeouts,
    validate_context_migration, validate_metric_schema_migration,
    validate_partial_classification_migration, validate_promoted_baseline_bridge,
};
use rumoca_msl_quality::stage_drops::{ReviewedStageDrop, ReviewedStageDrops};
use serde_json::json;
use std::{fs, path::PathBuf};

fn header(omc_version: &str) -> MslQualityBaselineHeader {
    MslQualityBaselineHeader {
        quality_gate_version: 4,
        document_sha256: String::new(),
        run_scope: "full".to_string(),
        git_commit: "fixture".to_string(),
        omc_version: omc_version.to_string(),
        sim_target_models: 566,
        omc_context_migration: None,
        metric_schema_migration: None,
        reference_boundary_migration: None,
        partial_classification_migration: Some(partial_classification_migration()),
        compiler_contract_migration: None,
        promoted_baseline_bridge: None,
        budget_metadata_correction: None,
        simulatable_attempted: 566,
        parse_models: 566,
        flatten_models: 565,
        dae_models: 545,
        compiled_models: 545,
        solve_models: 446,
        balanced_models: 532,
        unbalanced_models: 0,
        partial_models: 13,
        partial_model_names: reviewed_partial_model_names(),
        balance_denominator: 532,
        initial_balanced_models: 532,
        initial_unbalanced_models: 0,
        sim_attempted: 496,
        ic_attempted: 267,
        ic_ok: 252,
        ic_solver_fail: 15,
        sim_ok: 207,
        runtime_ratio_stats: RuntimeRatioStats {
            system_ratio_both_success: DistributionMedian {
                median: 1.5,
                sample_count: None,
            },
            wall_ratio_both_success: DistributionMedian {
                median: 45.0,
                sample_count: None,
            },
        },
        trace_accuracy_stats: TraceAccuracyStats {
            models_compared: 202,
            policy_excluded_models: 0,
            agreement_high: 143,
            agreement_minor: 45,
            agreement_deviation: 14,
            bad_channels_total: 784,
            severe_channels_total: 123,
            models_with_severe_channel: 38,
            models_with_any_channel_deviation: 60,
            violation_mass_total: 229.0,
            initial_condition: InitialConditionStats {
                models_compared: None,
                deviation_channels_total: 439,
                severe_channels_total: 50,
                violation_mass_total: 121.0,
            },
            state_selection: StateSelectionStats {
                models_compared: None,
                exact_state_set_match_models: 164,
                total_rumoca_only_states: 108,
                total_omc_only_states: 122,
            },
        },
        cohort: Default::default(),
        model_states: None,
    }
}

/// Record per-model state-set evidence (rumoca-only state counts, no
/// initial-condition deviations) and the totals it sums to.
fn with_state_evidence(
    mut baseline: MslQualityBaselineHeader,
    models: &[(&str, usize)],
) -> MslQualityBaselineHeader {
    let evidence = models
        .iter()
        .map(|(model, rumoca_only)| {
            let state_set = json!({"rumoca_only": rumoca_only, "omc_only": 0, "exact": *rumoca_only == 0});
            (model.to_string(), json!({"ic_deviation_channels": 0, "ic_severe_channels": 0, "ic_violation_mass": 0.0, "state_set": state_set}))
        })
        .collect::<serde_json::Map<_, _>>();
    baseline.cohort = serde_json::from_value(json!({ "trace_model_evidence": evidence })).unwrap();
    let initial = &mut baseline.trace_accuracy_stats.initial_condition;
    initial.models_compared = Some(models.len());
    initial.deviation_channels_total = 0;
    initial.severe_channels_total = 0;
    initial.violation_mass_total = 0.0;
    let state = &mut baseline.trace_accuracy_stats.state_selection;
    state.models_compared = Some(models.len());
    state.total_rumoca_only_states = models.iter().map(|(_, count)| count).sum();
    state.total_omc_only_states = 0;
    state.exact_state_set_match_models = models.iter().filter(|(_, count)| *count == 0).count();
    baseline
}

fn promoted_bridge() -> PromotedBaselineBridge {
    PromotedBaselineBridge {
        from_quality_gate_version: 1,
        from_git_commit: "08fac54846fd73a3471bafc6609a0d34e74f9fe3".to_string(),
        from_sha256: "2b0a478b922583106342272bbf85411c539d50d9b9e0ca54c4dbb87621f05fe8".to_string(),
        to_quality_gate_version: 4,
        sim_target_models: 566,
        evidence_git_commits: [
            "a499eb8f15bf6af9d28f5a7011e82edfe73803b4",
            "3fc9a6cb9c60e1137eb6151f29cb87e9ad35064b",
            "6d57e9644b4da542a5498ee42510551e7e7ade70",
            "5394156facb1e5ff9f099f21c0e833c4870c506f",
        ]
        .map(str::to_string)
        .to_vec(),
    }
}

fn compiler_contract_migration() -> CompilerContractMigrationHeader {
    CompilerContractMigrationHeader {
        from_contract: "permissive-dae-v1".to_string(),
        to_contract: "checked-dae-v1".to_string(),
        evidence_git_commit: "3fc9a6cb9c60e1137eb6151f29cb87e9ad35064b".to_string(),
        sim_target_models: 566,
    }
}

fn migration(from: &str, to: &str) -> OmcContextMigration {
    OmcContextMigration {
        from_omc_version: from.to_string(),
        to_omc_version: to.to_string(),
        sim_target_models: 566,
    }
}

fn schema_migration() -> MetricSchemaMigration {
    MetricSchemaMigration {
        from_quality_gate_version: 2,
        to_quality_gate_version: 3,
        change: "reviewed-pointwise-oracle-boundaries-v1".to_string(),
        strict_high_before: 118,
        strict_high_after: 113,
        policy_excluded_after: 9,
        excluded_strict_high_before: 5,
        excluded_non_high_before: 4,
        exclusions_file: "crates/rumoca-test-msl/tests/msl_tests/msl_trace_compare_exclusions.json"
            .to_string(),
        exclusions_sha256: "e064ffb80771c1e231e849afcaa25cc2a08b8b7f9bf449bf8651905e5dcdc4d0"
            .to_string(),
    }
}

fn partial_classification_migration() -> PartialClassificationMigration {
    PartialClassificationMigration {
        from_quality_gate_version: 3,
        to_quality_gate_version: 4,
        change: "source-static-partial-cohort-v1".to_string(),
        evidence_git_commit: "5394156facb1e5ff9f099f21c0e833c4870c506f".to_string(),
        sim_target_models: 566,
        partial_models_before: 11,
        partial_models_after: 13,
        affected_diagnostic_cohort: "failed-before-success-with-null-partial-classification"
            .to_string(),
        affected_models: reviewed_affected_partial_models(),
        partial_model_names_after: reviewed_partial_model_names(),
    }
}

fn promoted_v3(omc_version: &str) -> MslQualityBaselineHeader {
    let mut promoted = header(omc_version);
    promoted.quality_gate_version = 3;
    promoted.partial_models = 11;
    promoted.partial_model_names.clear();
    promoted.partial_classification_migration = None;
    promoted
}

#[test]
fn msl_parity_config_forwards_resolved_quality_baseline_path() {
    let args = VerifyMslParityArgs {
        quality_baseline: Some(PathBuf::from(
            "target/msl/baselines/msl_quality_baseline.json",
        )),
        ..VerifyMslParityArgs::default()
    };
    let config = args.to_parity_config_json();

    assert_eq!(
        config
            .get("quality_baseline_file")
            .and_then(serde_json::Value::as_str),
        Some("target/msl/baselines/msl_quality_baseline.json")
    );
}

#[test]
fn default_msl_parity_uses_baseline_relative_quality_gate() {
    assert!(VerifyMslParityArgs::default().uses_baseline_relative_quality_gate());
    let short_run = VerifyMslParityArgs {
        sim_set: Some("short".to_string()),
        ..VerifyMslParityArgs::default()
    };
    assert!(!short_run.uses_baseline_relative_quality_gate());
}

#[test]
fn checked_in_baseline_declares_omc_context_migration() {
    let promoted = header("OpenModelica 1.27.0");
    let mut checked_in = header("a96aa1a-cmake");
    checked_in.omc_context_migration = Some(migration("OpenModelica 1.27.0", "a96aa1a-cmake"));

    assert_eq!(
        choose_baseline(&promoted, &checked_in).expect("declared migration should select"),
        BaselineChoice::CheckedInMigration
    );
}

#[test]
fn same_omc_context_keeps_promoted_baseline() {
    assert_eq!(
        choose_baseline(&header("a96aa1a-cmake"), &header("a96aa1a-cmake"))
            .expect("same context should select"),
        BaselineChoice::Promoted
    );
}

#[test]
fn the_immediately_preceding_boundary_is_valid_only_as_a_promoted_source() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let bytes = fs::read(root.join(super::MSL_QUALITY_BASELINE_FALLBACK_REL)).unwrap();
    let mut prior: serde_json::Value = serde_json::from_slice(&bytes).unwrap();
    let link = prior["reference_boundary_migration"]["previous"].take();
    prior["quality_gate_version"] = link["to_quality_gate_version"].clone();
    prior["trace_exceptions_sha256"] = link["exclusions_sha256"].clone();
    prior["reference_boundary_migration"] = link;

    let temp = tempfile::tempdir().unwrap();
    let path = temp.path().join("promoted.json");
    fs::write(&path, serde_json::to_vec(&prior).unwrap()).unwrap();
    let promoted = super::load_baseline_header_for_source(&path, true).unwrap();
    assert_eq!(promoted.quality_gate_version + 1, MSL_QUALITY_GATE_VERSION);
    assert!(load_baseline_header(&path).is_err());
}

#[test]
fn the_checked_in_baseline_is_at_the_gate_version_and_keeps_its_recorded_migrations() {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-test-msl/tests/msl_tests/msl_quality_baseline.json");
    let baseline = load_baseline_header(&path).expect("the checked-in baseline must validate");

    assert_eq!(baseline.quality_gate_version, MSL_QUALITY_GATE_VERSION);
    assert!(baseline.reference_boundary_migration.is_some());
    assert_eq!(baseline.partial_models, 13);
    assert_eq!(baseline.partial_model_names, reviewed_partial_model_names());
    let historical = baseline
        .metric_schema_migration
        .expect("historical v2-to-v3 migration remains recorded");
    assert_eq!(historical.from_quality_gate_version, 2);
    assert_eq!(historical.to_quality_gate_version, 3);
    let partial = baseline
        .partial_classification_migration
        .expect("v3-to-v4 migration is recorded");
    assert_eq!(
        partial.evidence_git_commit,
        partial_classification_migration().evidence_git_commit
    );
}

#[test]
fn newer_checked_in_partial_schema_precedes_promoted_baseline() {
    let promoted = promoted_v3("a96aa1a-cmake");
    let checked_in = header("a96aa1a-cmake");
    assert_eq!(
        choose_baseline(&promoted, &checked_in).expect("declared schema migration"),
        BaselineChoice::CheckedInMigration
    );
}

#[test]
fn exact_promoted_v1_asset_uses_reviewed_migration_lineage() {
    let mut promoted = header("OpenModelica 1.27.0~dev.beta.3");
    promoted.quality_gate_version = 1;
    promoted.partial_classification_migration = None;
    promoted.partial_model_names.clear();
    promoted.git_commit = "08fac54846fd73a3471bafc6609a0d34e74f9fe3".to_string();
    promoted.document_sha256 =
        "2b0a478b922583106342272bbf85411c539d50d9b9e0ca54c4dbb87621f05fe8".to_string();

    let mut checked_in = header("a96aa1a-cmake");
    checked_in.omc_context_migration =
        Some(migration("OpenModelica 1.27.0~dev.beta.3", "a96aa1a-cmake"));
    checked_in.metric_schema_migration = Some(schema_migration());
    checked_in.compiler_contract_migration = Some(compiler_contract_migration());
    checked_in.promoted_baseline_bridge = Some(promoted_bridge());

    assert_eq!(
        choose_baseline(&promoted, &checked_in).expect("reviewed lineage should select"),
        BaselineChoice::CheckedInMigration
    );
}

#[test]
fn promoted_baseline_bridge_rejects_any_other_old_asset() {
    let mut promoted = header("OpenModelica 1.27.0~dev.beta.3");
    promoted.quality_gate_version = 1;
    promoted.partial_classification_migration = None;
    promoted.partial_model_names.clear();
    promoted.git_commit = "08fac54846fd73a3471bafc6609a0d34e74f9fe3".to_string();
    promoted.document_sha256 = "different".to_string();

    let mut checked_in = header("a96aa1a-cmake");
    checked_in.omc_context_migration =
        Some(migration("OpenModelica 1.27.0~dev.beta.3", "a96aa1a-cmake"));
    checked_in.metric_schema_migration = Some(schema_migration());
    checked_in.compiler_contract_migration = Some(compiler_contract_migration());
    checked_in.promoted_baseline_bridge = Some(promoted_bridge());

    let error = choose_baseline(&promoted, &checked_in)
        .expect_err("an unreviewed old baseline must fail closed");
    assert!(error.to_string().contains("digest differs"), "{error}");
}

#[test]
fn promoted_baseline_bridge_requires_the_ordered_evidence_chain() {
    let mut baseline = header("a96aa1a-cmake");
    baseline.metric_schema_migration = Some(schema_migration());
    baseline.compiler_contract_migration = Some(compiler_contract_migration());
    let mut bridge = promoted_bridge();
    bridge.evidence_git_commits.swap(0, 1);
    baseline.promoted_baseline_bridge = Some(bridge);

    let error = validate_promoted_baseline_bridge(&baseline)
        .expect_err("reordered evidence must fail closed");
    assert!(error.to_string().contains("evidence chain"), "{error}");
}

#[test]
fn metric_schema_migration_requires_exact_accounting_and_artifact() {
    let mut baseline = header("a96aa1a-cmake");
    let mut migration = schema_migration();
    migration.policy_excluded_after = 8;
    baseline.metric_schema_migration = Some(migration);
    assert!(validate_metric_schema_migration(&baseline).is_err());

    let mut migration = schema_migration();
    migration.excluded_strict_high_before = 4;
    baseline.metric_schema_migration = Some(migration);
    assert!(validate_metric_schema_migration(&baseline).is_err());

    let mut migration = schema_migration();
    migration.exclusions_sha256 = "unreviewed".to_string();
    baseline.metric_schema_migration = Some(migration);
    assert!(validate_metric_schema_migration(&baseline).is_err());
}

#[test]
fn partial_classification_migration_requires_exact_cohort_and_roster() {
    let mut baseline = header("a96aa1a-cmake");
    baseline
        .partial_classification_migration
        .as_mut()
        .expect("fixture has migration")
        .affected_models
        .remove("Modelica.Electrical.PowerConverters.Examples.ACAC.ExampleTemplates.Dimmer");
    assert!(validate_partial_classification_migration(&baseline).is_err());

    baseline.partial_classification_migration = Some(partial_classification_migration());
    baseline
        .partial_model_names
        .remove("Modelica.Electrical.PowerConverters.Examples.ACAC.ExampleTemplates.Dimmer");
    assert!(validate_partial_classification_migration(&baseline).is_err());

    baseline.partial_model_names = reviewed_partial_model_names();
    baseline
        .partial_classification_migration
        .as_mut()
        .expect("fixture has migration")
        .evidence_git_commit = "unreviewed".to_string();
    assert!(validate_partial_classification_migration(&baseline).is_err());
}

#[test]
fn partial_schema_migration_rejects_unrelated_cumulative_regression() {
    let promoted = promoted_v3("a96aa1a-cmake");
    let mut checked_in = header("a96aa1a-cmake");
    checked_in.compiled_models -= 1;

    let error =
        choose_baseline(&promoted, &checked_in).expect_err("unrelated regression must fail");
    assert!(error.to_string().contains("compiled models"), "{error}");
}

#[test]
fn schema_migration_compares_state_sets_over_the_models_both_baselines_measured() {
    let promoted = with_state_evidence(promoted_v3("a96aa1a-cmake"), &[("A", 2), ("B", 0)]);
    let grown = with_state_evidence(header("a96aa1a-cmake"), &[("A", 2), ("B", 0), ("C", 9)]);
    assert_eq!(
        choose_baseline(&promoted, &grown).expect("a newly measured model is no regression"),
        BaselineChoice::CheckedInMigration
    );

    let regressed = with_state_evidence(header("a96aa1a-cmake"), &[("A", 3), ("B", 0), ("C", 9)]);
    let error = choose_baseline(&promoted, &regressed).expect_err("a shared model regressed");
    assert!(
        error
            .to_string()
            .contains("state-set rumoca-only states over 2 shared models"),
        "{error}"
    );
}

#[test]
fn partial_schema_migration_rejects_unreviewed_partial_count() {
    let mut promoted = promoted_v3("a96aa1a-cmake");
    promoted.partial_models = 10;
    let checked_in = header("a96aa1a-cmake");

    let error =
        choose_baseline(&promoted, &checked_in).expect_err("unreviewed partial count must fail");
    assert!(
        error
            .to_string()
            .contains("partial-classification migration counts"),
        "{error}"
    );
}

#[test]
fn omc_context_migration_compares_only_context_independent_metrics() {
    let promoted = header("old");
    let mut checked_in = header("new");
    checked_in.omc_context_migration = Some(migration("old", "new"));
    checked_in.trace_accuracy_stats.agreement_high = 0;
    checked_in
        .runtime_ratio_stats
        .system_ratio_both_success
        .median = 0.01;
    assert_eq!(
        choose_baseline(&promoted, &checked_in)
            .expect("OMC-dependent metrics are not cross-context comparable"),
        BaselineChoice::CheckedInMigration
    );

    checked_in.compiled_models -= 1;
    let error = choose_baseline(&promoted, &checked_in)
        .expect_err("context-independent regression must still fail");
    assert!(error.to_string().contains("compiled models"), "{error}");
}

#[test]
fn combined_partial_schema_and_omc_migration_is_accepted() {
    let promoted = promoted_v3("old");
    let mut checked_in = header("new");
    checked_in.omc_context_migration = Some(migration("old", "new"));

    assert_eq!(
        choose_baseline(&promoted, &checked_in)
            .expect("reviewed partial correction and OMC context are valid"),
        BaselineChoice::CheckedInMigration
    );
}

#[test]
fn changed_omc_context_requires_exact_migration_declaration() {
    let promoted = header("old");
    let mut checked_in = header("new");
    assert!(choose_baseline(&promoted, &checked_in).is_err());

    checked_in.omc_context_migration = Some(migration("new", "old"));
    assert!(choose_baseline(&promoted, &checked_in).is_err());

    checked_in.omc_context_migration = Some(migration("old", "new"));
    checked_in
        .omc_context_migration
        .as_mut()
        .unwrap()
        .sim_target_models = 565;
    assert!(choose_baseline(&promoted, &checked_in).is_err());
}

#[test]
fn migration_must_be_internally_consistent_without_promoted_baseline() {
    let mut baseline = header("new");
    baseline.omc_context_migration = Some(migration("old", "other"));
    assert!(validate_context_migration(&baseline).is_err());

    baseline.omc_context_migration = Some(migration("new", "new"));
    assert!(validate_context_migration(&baseline).is_err());

    baseline.omc_context_migration = Some(migration("old", "new"));
    baseline
        .omc_context_migration
        .as_mut()
        .unwrap()
        .sim_target_models = 565;
    assert!(validate_context_migration(&baseline).is_err());
}

#[test]
fn baseline_header_rejects_missing_or_invalid_omc_version() {
    let temp = tempfile::tempdir().expect("temporary directory should be available");
    let invalid_versions = [None, Some(json!(null)), Some(json!(7)), Some(json!(" "))];

    for (index, version) in invalid_versions.into_iter().enumerate() {
        let path = temp.path().join(format!("invalid-{index}.json"));
        let mut baseline = json!({
            "quality_gate_version": 4,
            "run_scope": "full",
            "git_commit": "fixture",
            "sim_target_models": 566
        });
        if let Some(version) = version {
            baseline["omc_version"] = version;
        }
        fs::write(&path, baseline.to_string()).expect("fixture should be writable");
        let error = load_baseline_header(&path).expect_err("invalid context must fail");
        assert!(error.to_string().contains("omc_version"), "{error}");
    }
}

#[test]
fn actual_header_binds_new_candidates_and_defers_historical_reader_activation() {
    let source = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-test-msl/tests/msl_tests/msl_quality_baseline.json");
    let original: serde_json::Value = serde_json::from_slice(&fs::read(&source).unwrap()).unwrap();
    let good = load_baseline_header(&source).unwrap();
    assert_eq!(
        good.cohort_snapshot().quality_gate_version,
        Some(MSL_QUALITY_GATE_VERSION)
    );
    let root = std::env::temp_dir().join(format!("msl-header-schema-{}", std::process::id()));
    fs::create_dir(&root).unwrap();
    let path = root.join("baseline.json");
    let mut failures = Vec::new();
    for missing in ["runtime_model_ratios", "system", "wall"] {
        let mut bad = original.clone();
        if missing == "runtime_model_ratios" {
            bad.as_object_mut().unwrap().remove(missing);
        } else {
            let metric = format!("{missing}_ratio_both_success");
            bad["runtime_ratio_stats"][metric]
                .as_object_mut()
                .unwrap()
                .remove("sample_count");
        }
        fs::write(&path, serde_json::to_vec(&bad).unwrap()).unwrap();
        let bad = load_baseline_header(&path).unwrap();
        for (side, reference, candidate, must_refuse) in [
            ("historical reference", &bad, &good, false),
            ("new candidate", &good, &bad, true),
        ] {
            let refused = super::validate_cohort_metric_integrity(reference, candidate).is_err();
            if refused != must_refuse {
                failures.push(format!(
                    "{side}: missing {missing}, refused={refused}, expected={must_refuse}"
                ));
            }
        }
        let mut legacy = bad.clone();
        legacy.quality_gate_version = 13;
        for (reference, candidate) in [(&legacy, &good), (&good, &legacy)] {
            if super::validate_cohort_metric_integrity(reference, candidate).is_err() {
                failures.push(format!("legacy compatibility lost for {missing}"));
            }
        }
    }
    fs::remove_dir_all(root).unwrap();
    assert!(
        failures.is_empty(),
        "root schema controls failed: {failures:?}"
    );
}

#[test]
fn a_failed_asset_download_fails_in_ci_and_is_announced_offline() {
    let mut lines = Vec::new();
    let why = || Err("HTTP 404 (storage BlobNotFound)".to_string());
    let error = require_promoted_asset(true, why(), &mut |line| lines.push(line.to_string()))
        .unwrap_err()
        .to_string();
    // The failure names the asset and why it could not be read.
    assert!(error.contains("CI never falls back"), "{error}");
    assert!(error.contains(MSL_QUALITY_BASELINE_ASSET_URL), "{error}");
    assert!(error.contains("BlobNotFound"), "{error}");
    let offline = require_promoted_asset(false, why(), &mut |line| lines.push(line.to_string()));
    assert_eq!(offline.unwrap(), None);
    assert_eq!(lines.len(), 1);
    assert!(lines[0].contains("local/offline runs only"), "{lines:?}");
    assert!(lines[0].contains("BlobNotFound"), "{lines:?}");
    let asset = PathBuf::from("asset.json");
    let mut quiet = Vec::new();
    let found = require_promoted_asset(true, Ok(asset.clone()), &mut |line| {
        quiet.push(line.to_string())
    });
    assert_eq!(found.unwrap(), Some(asset));
    assert!(quiet.is_empty());
}

/// A (model, stage, outcome) row.
type StageRow<'a> = (&'a str, &'a str, Option<&'a str>);

/// Model stages from (model, stage, outcome) rows, in the snapshot's form.
fn stages(rows: &[StageRow<'_>]) -> rumoca_msl_quality::ModelStates {
    let states = rows
        .iter()
        .map(|(model, stage, outcome)| {
            let trace = if *stage == "simulated" {
                json!({ "scored": "high" })
            } else {
                json!({ "unscored": "not_simulated" })
            };
            let mut state = json!({
                "stage": stage, "trace": trace, "compared_channels": 0,
                "certified": false, "roster": false, "stage_seconds": {}
            });
            if let Some(outcome) = outcome {
                state["outcome"] = json!(outcome);
            }
            ((*model).to_string(), state)
        })
        .collect::<serde_json::Map<_, _>>();
    serde_json::from_value(serde_json::Value::Object(states)).expect("model states")
}

fn ic_sides(
    before: (usize, &[StageRow<'_>]),
    after: (usize, &[StageRow<'_>]),
) -> (MslQualityBaselineHeader, MslQualityBaselineHeader) {
    let mut promoted = header("a96aa1a-cmake");
    promoted.ic_solver_fail = before.0;
    promoted.model_states = Some(stages(before.1));
    let mut checked_in = header("a96aa1a-cmake");
    checked_in.ic_solver_fail = after.0;
    checked_in.model_states = Some(stages(after.1));
    (promoted, checked_in)
}

#[test]
fn more_initialization_failures_pass_when_each_model_got_further_or_flipped() {
    // A timed out before and now reaches initialization and fails it; B failed
    // initialization and now times out (the same never-initialized model, the
    // other way); C is newly measured; D simulated on both sides.
    let (promoted, checked_in) = ic_sides(
        (
            1,
            &[
                ("A", "compiled", Some("sim_timeout")),
                ("B", "compiled", Some("ic_solver_fail")),
                ("D", "simulated", None),
            ],
        ),
        (
            2,
            &[
                ("A", "compiled", Some("ic_solver_fail")),
                ("B", "compiled", Some("sim_timeout")),
                ("C", "compiled", Some("ic_solver_fail")),
                ("D", "simulated", None),
            ],
        ),
    );
    ensure_initialization_not_lost(&promoted, &checked_in)
        .expect("no model that initialized before stopped initializing");
}

#[test]
fn a_model_that_stops_initializing_is_refused_by_name() {
    for before in ["initialized", "simulated"] {
        let (promoted, checked_in) = ic_sides(
            (0, &[("Lost", before, None), ("Kept", "simulated", None)]),
            (
                1,
                &[
                    ("Lost", "compiled", Some("ic_solver_fail")),
                    ("Kept", "simulated", None),
                ],
            ),
        );
        let error = ensure_initialization_not_lost(&promoted, &checked_in)
            .expect_err("an initialized model lost its initialization")
            .to_string();
        assert!(error.contains("Lost") && !error.contains("Kept"), "{error}");
    }
}

#[test]
fn a_model_that_initialized_and_is_missing_from_the_candidate_is_refused() {
    let (promoted, checked_in) = ic_sides(
        (
            0,
            &[("Gone", "simulated", None), ("Kept", "simulated", None)],
        ),
        (
            1,
            &[
                ("Kept", "simulated", None),
                ("New", "compiled", Some("ic_solver_fail")),
            ],
        ),
    );
    let error = ensure_initialization_not_lost(&promoted, &checked_in)
        .expect_err("a model that initialized cannot vanish")
        .to_string();
    assert!(error.contains("Gone") && !error.contains("Kept"), "{error}");
}

#[test]
fn without_model_stages_on_both_sides_the_count_may_not_rise() {
    let (mut promoted, checked_in) = ic_sides(
        (1, &[("A", "compiled", Some("sim_timeout"))]),
        (2, &[("A", "compiled", Some("ic_solver_fail"))]),
    );
    promoted.model_states = None;
    let error = ensure_initialization_not_lost(&promoted, &checked_in)
        .expect_err("a count-only side judges counts")
        .to_string();
    assert!(
        error.contains("raises unrelated initial-condition solver failures"),
        "{error}"
    );
    let (promoted, mut fewer) = ic_sides((2, &[]), (2, &[]));
    fewer.model_states = None;
    ensure_initialization_not_lost(&promoted, &fewer).expect("an equal count is no rise");
}

const REVIEWED_ADDITION: &str = "Modelica.Fluid.Examples.AST_BatchPlant.Test.TwoTanks";

/// A side of a v14 -> v15 crossing whose models carry (band, violation mass);
/// a band of `None` is unscored. Totals are summed from the rows.
fn trace_side(version: u64, rows: &[(&str, Option<&str>, f64)]) -> MslQualityBaselineHeader {
    let mut side = header("a96aa1a-cmake");
    side.quality_gate_version = version;
    let states = rows
        .iter()
        .map(|(model, band, mass)| {
            let state = match band {
                Some(band) => json!({
                    "stage": "simulated", "trace": { "scored": band }, "compared_channels": 85,
                    "trace_violation_mass": mass, "certified": false, "roster": false,
                    "stage_seconds": {}
                }),
                None => json!({
                    "stage": "compiled", "outcome": "sim_timeout",
                    "trace": { "unscored": "not_simulated" }, "compared_channels": 0,
                    "certified": false, "roster": false, "stage_seconds": {}
                }),
            };
            ((*model).to_string(), state)
        })
        .collect::<serde_json::Map<_, _>>();
    side.model_states =
        Some(serde_json::from_value(serde_json::Value::Object(states)).expect("model states"));
    let non_high = rows
        .iter()
        .filter(|(_, band, _)| band.is_some_and(|band| band != "high"))
        .count();
    let trace = &mut side.trace_accuracy_stats;
    trace.agreement_deviation = rows
        .iter()
        .filter(|(_, band, _)| *band == Some("deviation"))
        .count();
    trace.models_with_any_channel_deviation = non_high;
    trace.bad_channels_total = 11 * non_high;
    trace.severe_channels_total = 0;
    trace.violation_mass_total = rows.iter().map(|(_, _, mass)| mass).sum();
    side
}

#[test]
fn a_reviewed_roster_addition_is_deducted_from_the_trace_totals() {
    let promoted = trace_side(
        14,
        &[(REVIEWED_ADDITION, None, 0.0), ("X", Some("high"), 0.0)],
    );
    let mut checked_in = trace_side(
        15,
        &[
            (REVIEWED_ADDITION, Some("deviation"), 4.6),
            ("X", Some("high"), 0.0),
        ],
    );
    // On 80ffcb58 all 11 of its deviation channels are severe: deducted once each.
    checked_in.trace_accuracy_stats.severe_channels_total = 11;
    ensure_trace_error_not_raised(&promoted, &checked_in)
        .expect("the reviewed addition accounts for the whole rise");
}

#[test]
fn a_second_model_that_worsens_is_refused_beside_the_reviewed_addition() {
    let promoted = trace_side(
        14,
        &[
            (REVIEWED_ADDITION, None, 0.0),
            ("Y", Some("high"), 0.0),
            ("Z", Some("deviation"), 1.0),
        ],
    );
    for (worse, band, mass) in [("Y", "deviation", 1.0), ("Z", "deviation", 2.0)] {
        let mut rows = vec![
            (REVIEWED_ADDITION, Some("deviation"), 4.6),
            ("Y", Some("high"), 0.0),
            ("Z", Some("deviation"), 1.0),
        ];
        let row = rows.iter_mut().find(|row| row.0 == worse).expect("row");
        *row = (worse, Some(band), mass);
        let error = ensure_trace_error_not_raised(&promoted, &trace_side(15, &rows))
            .expect_err("an unlisted model got worse")
            .to_string();
        assert!(
            error.contains(worse) && !error.contains(REVIEWED_ADDITION),
            "{error}"
        );
    }
}

/// A model that stays in its band is worse only when its violation mass rises
/// out of the ranking band (`rumoca_msl_quality::ranking`). A change in the
/// last digits of a non-high model is no loss here, as it is none in the
/// ratchet; the masses are those of one model in two full runs.
#[test]
fn a_non_high_model_that_moves_within_the_ranking_band_is_not_worse() {
    let mass = 7.562470813274366;
    let side = |version, mass| {
        trace_side(
            version,
            &[("Z", Some("deviation"), mass), ("X", Some("high"), 0.0)],
        )
    };
    let promoted = side(15, mass);
    ensure_trace_error_not_raised(&promoted, &side(16, 7.562470833403613))
        .expect("2.7e-9 of its violation mass is no loss");

    let error = ensure_trace_error_not_raised(&promoted, &side(16, mass * 1.03))
        .expect_err("3% is out of the band")
        .to_string();
    assert!(error.contains('Z'), "{error}");
}

/// The old side's mass is its anchor, not the mass of its last run: a model
/// promoted 1.9% over its anchor and now 1.9% over that is 3.8% over the
/// anchor and is refused, though each step alone is inside the band.
#[test]
fn the_migration_ranks_a_mass_against_its_anchor() {
    let side = |version, mass| {
        trace_side(
            version,
            &[("Z", Some("deviation"), mass), ("X", Some("high"), 0.0)],
        )
    };
    let mut promoted = side(15, 1.019);
    let states = promoted.model_states.as_mut().expect("model states");
    states.get_mut("Z").expect("Z").ranked_trace_violation_mass = Some(1.0);
    let error = ensure_trace_error_not_raised(&promoted, &side(16, 1.019 * 1.019))
        .expect_err("3.8% over the anchor")
        .to_string();
    assert!(error.contains('Z'), "{error}");

    // Without the recorded anchor the same run is 1.9% over the old side.
    ensure_trace_error_not_raised(&side(15, 1.019), &side(16, 1.019 * 1.019))
        .expect("inside the band of an old side anchored at its own mass");
}

/// A model whose last run was 1% under its anchor and is now 1% over it is
/// inside its band, so it is no worse and the crossing passes. The totals are
/// sums of the runs' own masses, so the model's share of their rise is its
/// mass less its last run's mass, not less its anchor.
#[test]
fn a_model_inside_its_band_on_both_sides_of_its_anchor_crosses() {
    let side = |version, mass| {
        trace_side(
            version,
            &[("Z", Some("deviation"), mass), ("X", Some("high"), 0.0)],
        )
    };
    let mut promoted = side(15, 0.99);
    let states = promoted.model_states.as_mut().expect("model states");
    states.get_mut("Z").expect("Z").ranked_trace_violation_mass = Some(1.0);
    ensure_trace_error_not_raised(&promoted, &side(16, 1.01))
        .expect("1% over the anchor is inside the band");

    // The other way round, a last run above the anchor: the deduction for
    // Z must not cover a rise of another non-high model.
    let both = |version, z, w| {
        trace_side(
            version,
            &[("Z", Some("deviation"), z), ("W", Some("deviation"), w)],
        )
    };
    let mut promoted = both(15, 1.01, 5.0);
    let states = promoted.model_states.as_mut().expect("model states");
    states.get_mut("Z").expect("Z").ranked_trace_violation_mass = Some(1.0);
    states.get_mut("W").expect("W").ranked_trace_violation_mass = Some(5.2);
    // W: anchor 5.2, last run 5.0, this run 5.25: inside its band, its own
    // rise 0.25. Z: 1.01 to 1.015, its own rise 0.005. Both are deducted
    // exactly, so the totals hold.
    ensure_trace_error_not_raised(&promoted, &both(16, 1.015, 5.25))
        .expect("each model's own rise is deducted");
}

#[test]
fn a_newly_scored_model_outside_the_reviewed_additions_counts_as_a_rise() {
    let promoted = trace_side(14, &[("W", None, 0.0)]);
    let checked_in = trace_side(15, &[("W", Some("deviation"), 0.5)]);
    let error = ensure_trace_error_not_raised(&promoted, &checked_in)
        .expect_err("only a reviewed boundary adds to the roster")
        .to_string();
    assert!(error.contains('W'), "{error}");
}

#[test]
fn without_model_stages_the_trace_totals_may_not_rise() {
    let mut promoted = trace_side(14, &[(REVIEWED_ADDITION, None, 0.0)]);
    promoted.model_states = None;
    let checked_in = trace_side(15, &[(REVIEWED_ADDITION, Some("deviation"), 4.6)]);
    let error = ensure_trace_error_not_raised(&promoted, &checked_in)
        .expect_err("a count-only side judges counts")
        .to_string();
    assert!(error.contains("trace deviation models"), "{error}");
}

#[test]
fn a_count_only_promoted_side_takes_its_model_stages_from_the_pinned_crossing_evidence() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let dir = tempfile::tempdir().expect("tempdir");
    let checked_in = dir.path().join("checked_in.json");
    fs::write(
        &checked_in,
        super::reference_boundary::reviewed_chain_snapshot()
            .expect("reviewed chain")
            .to_string(),
    )
    .expect("write checked-in");
    let promoted_path = dir.path().join("promoted.json");
    for (version, crosses) in [(14, true), (15, false)] {
        fs::write(
            &promoted_path,
            json!({ "quality_gate_version": version }).to_string(),
        )
        .expect("write promoted");
        let mut promoted = header("a96aa1a-cmake");
        promoted.quality_gate_version = version;
        let filled = super::with_old_side_states(&root, &promoted_path, promoted, &checked_in)
            .expect("old side");
        let states = filled.model_states;
        assert_eq!(states.is_some(), crosses, "version {version}");
        if let Some(states) = states {
            let leakage = states
                .iter()
                .find(|(model, _)| model.ends_with("IMC_DOL_CommonLeakage"))
                .expect("pinned evidence names the model")
                .1;
            assert_eq!(leakage.stage, rumoca_msl_quality::ModelStage::Compiled);
            assert_eq!(leakage.outcome.as_deref(), Some("sim_timeout"));
        }
    }
}

#[test]
fn a_reviewed_addition_deducts_exactly_its_reviewed_channels() {
    let promoted = trace_side(14, &[(REVIEWED_ADDITION, None, 0.0)]);
    let mut checked_in = trace_side(15, &[(REVIEWED_ADDITION, Some("deviation"), 4.6)]);
    checked_in.trace_accuracy_stats.severe_channels_total = 11;
    checked_in.trace_accuracy_stats.bad_channels_total = 12;
    let error = ensure_trace_error_not_raised(&promoted, &checked_in)
        .expect_err("one bad channel more than the reviewed 11")
        .to_string();
    assert!(error.contains("trace bad channels"), "{error}");
    checked_in.trace_accuracy_stats.bad_channels_total = 11;
    checked_in.trace_accuracy_stats.severe_channels_total = 12;
    let error = ensure_trace_error_not_raised(&promoted, &checked_in)
        .expect_err("a severe channel beyond the reviewed 11")
        .to_string();
    assert!(error.contains("trace severe channels"), "{error}");
}

#[test]
fn reviewed_channel_counts_must_exist_and_fit_the_compared_channels() {
    let error = super::per_model_migration::reviewed_channels(
        "M",
        &json!({ "model_name": "M", "cause": "c", "facts": ["f"], "owner": "o" }),
    )
    .expect_err("an addition without counts cannot be deducted")
    .to_string();
    assert!(error.contains("deviation_channels"), "{error}");
    let promoted = trace_side(14, &[(REVIEWED_ADDITION, None, 0.0)]);
    let mut checked_in = trace_side(15, &[(REVIEWED_ADDITION, Some("deviation"), 4.6)]);
    if let Some(states) = checked_in.model_states.as_mut() {
        states
            .get_mut(REVIEWED_ADDITION)
            .expect("the addition")
            .compared_channels = 5;
    }
    let error = ensure_trace_error_not_raised(&promoted, &checked_in)
        .expect_err("11 reviewed channels do not fit 5 compared")
        .to_string();
    assert!(error.contains("do not fit"), "{error}");
}

#[test]
fn severe_channels_are_deducted_once_as_part_of_the_deviation_channels() {
    // An addition with 5 deviation channels, 2 of them severe: the bad total
    // falls by 5 and the severe total by 2, never the severe ones twice.
    let entry = json!({
        "model_name": "S", "cause": "c", "facts": ["f"], "owner": "o",
        "deviation_channels": 5, "severe_channels": 2
    });
    let reviewed = std::collections::BTreeMap::from([("S".to_string(), &entry)]);
    let before = trace_side(14, &[("S", None, 0.0)]);
    let mut after = trace_side(15, &[("S", Some("deviation"), 3.0)]);
    after.trace_accuracy_stats.bad_channels_total = 5;
    after.trace_accuracy_stats.severe_channels_total = 2;
    let sides = |after: &MslQualityBaselineHeader| {
        super::per_model_migration::judge_trace_errors(
            (
                &before.trace_accuracy_stats,
                before.model_states.as_ref().expect("stages"),
            ),
            (
                &after.trace_accuracy_stats,
                after.model_states.as_ref().expect("stages"),
            ),
            &reviewed,
        )
    };
    sides(&after).expect("5 bad and 2 severe channels are the reviewed ones");
    after.trace_accuracy_stats.bad_channels_total = 7;
    let error = sides(&after)
        .expect_err("two bad channels beyond the reviewed five")
        .to_string();
    assert!(error.contains("trace bad channels"), "{error}");
    let too_severe = json!({
        "model_name": "S", "cause": "c", "facts": ["f"], "owner": "o",
        "deviation_channels": 2, "severe_channels": 3
    });
    let reviewed = std::collections::BTreeMap::from([("S".to_string(), &too_severe)]);
    let error = super::per_model_migration::judge_trace_errors(
        (
            &before.trace_accuracy_stats,
            before.model_states.as_ref().expect("stages"),
        ),
        (
            &after.trace_accuracy_stats,
            after.model_states.as_ref().expect("stages"),
        ),
        &reviewed,
    )
    .expect_err("severe channels are a subset of the deviation channels")
    .to_string();
    assert!(error.contains("severe being a subset"), "{error}");
}

/// The released v14 asset, vendored byte for byte (it predates per-model
/// states, so its side of the crossing comes from the pinned evidence).
const RELEASED_V14_ASSET: &str = "src/verify_cmd/msl_quality_baseline/fixtures/promoted-v14.json";
const RELEASED_V14_ASSET_SHA256: &str =
    "e37d51a9b27b526ea9ed4946b59bdf3911845373cfc70ed3ba3ca2f304088c2a";

/// The released v14 asset crosses into the checked-in v15 baseline as a
/// reviewed migration, along the resolver's own path: the asset's header, its
/// model stages from the pinned crossing evidence, then the baseline choice.
/// TwoTanks is newly scored there and its reviewed channels are deducted.
#[test]
fn the_released_v14_asset_crosses_into_the_checked_v15_baseline() {
    use sha2::{Digest, Sha256};
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..");
    let asset = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(RELEASED_V14_ASSET);
    let bytes = fs::read(&asset).expect("vendored v14 asset");
    assert_eq!(
        format!("{:x}", Sha256::digest(&bytes)),
        RELEASED_V14_ASSET_SHA256,
        "the vendored file is the released v14 asset"
    );
    let checked_in = super::checked_in_msl_quality_baseline_path(&root);
    let checked = load_baseline_header(&checked_in).expect("checked-in v15 baseline");
    let promoted = super::with_old_side_states(
        &root,
        &asset,
        super::load_promoted_baseline_header(&asset).expect("v14 asset header"),
        &checked_in,
    )
    .expect("the v14 side from the pinned crossing evidence");
    assert_eq!(
        choose_baseline(&promoted, &checked).expect("a reviewed crossing"),
        BaselineChoice::CheckedInMigration
    );

    // Had TwoTanks scored high before, its deviation now is a regression that
    // its roster addition must not hide.
    let mut scored_before = promoted;
    scored_before
        .model_states
        .as_mut()
        .and_then(|states| states.get_mut(REVIEWED_ADDITION))
        .expect("the crossing evidence names TwoTanks")
        .trace = rumoca_msl_quality::TraceState::Scored(rumoca_msl_quality::BandLabel::High);
    let error = choose_baseline(&scored_before, &checked)
        .expect_err("a model that was high and is now a deviation")
        .to_string();
    assert!(error.contains(REVIEWED_ADDITION), "{error}");
}

const HEAT_EXCHANGER: &str = "Modelica.Fluid.Examples.HeatExchanger.HeatExchangerSimulation";

/// A side whose one listed model is compiled, with `outcome`, and was killed
/// in `timeout_phase`, if any.
fn with_state(
    mut side: MslQualityBaselineHeader,
    model: &str,
    outcome: &str,
    timeout_phase: Option<&str>,
) -> MslQualityBaselineHeader {
    let mut states = stages(&[(model, "compiled", Some(outcome))]);
    states
        .get_mut(model)
        .expect("model state")
        .stage_seconds
        .timeout_phase = timeout_phase.map(str::to_string);
    side.model_states = Some(states);
    side
}

fn killed(
    side: MslQualityBaselineHeader,
    model: &str,
    phase: Option<&str>,
) -> MslQualityBaselineHeader {
    with_state(side, model, "sim_timeout", phase)
}

/// The promoted side, where the model failed its structural check in Solve.
fn failed_in_solve(model: &str) -> MslQualityBaselineHeader {
    with_state(promoted_v3("a96aa1a-cmake"), model, "EL005", None)
}

fn drops(entries: &[(&str, &str)]) -> ReviewedStageDrops {
    entries
        .iter()
        .map(|(model, phase)| {
            (
                (*model).to_string(),
                ReviewedStageDrop {
                    phase: (*phase).to_string(),
                    cause: "a short cause".to_string(),
                    runner_class: false,
                },
            )
        })
        .collect()
}

#[test]
fn a_reviewed_solve_or_simbuild_timeout_lowers_the_solve_floor_by_one() {
    let promoted = failed_in_solve("M");
    let killed_in_simbuild = killed(header("a96aa1a-cmake"), "M", Some("SimBuild"));
    let simbuild = drops(&[("M", "SimBuild")]);
    assert_eq!(
        reviewed_solve_timeouts(&promoted, &killed_in_simbuild, &simbuild),
        1
    );
    let killed_in_solve = killed(header("a96aa1a-cmake"), "M", Some("Solve"));
    assert_eq!(
        reviewed_solve_timeouts(&promoted, &killed_in_solve, &drops(&[("M", "Solve")])),
        1
    );
}

#[test]
fn a_reviewed_entry_excuses_no_solve_unless_its_model_timed_out_in_its_stage() {
    let promoted = failed_in_solve("M");
    let entry = drops(&[("M", "SimBuild")]);
    // Killed in another stage, not killed, absent, or no states at all.
    let in_ic = killed(header("a96aa1a-cmake"), "M", Some("IC"));
    assert_eq!(reviewed_solve_timeouts(&promoted, &in_ic, &entry), 0);
    let not_killed = killed(header("a96aa1a-cmake"), "M", None);
    assert_eq!(reviewed_solve_timeouts(&promoted, &not_killed, &entry), 0);
    let other_model = killed(header("a96aa1a-cmake"), "N", Some("SimBuild"));
    assert_eq!(reviewed_solve_timeouts(&promoted, &other_model, &entry), 0);
    assert_eq!(
        reviewed_solve_timeouts(&promoted, &header("a96aa1a-cmake"), &entry),
        0
    );
    // An entry for IC or Sim never lowers the solve floor.
    let killed_in_sim = killed(header("a96aa1a-cmake"), "M", Some("Sim"));
    assert_eq!(
        reviewed_solve_timeouts(&promoted, &killed_in_sim, &drops(&[("M", "Sim")])),
        0
    );
}

#[test]
fn a_reviewed_timeout_excuses_nothing_the_promoted_side_did_not_count() {
    let entry = drops(&[("M", "SimBuild")]);
    let after = killed(header("a96aa1a-cmake"), "M", Some("SimBuild"));
    // Killed in SimBuild on both sides: the promoted count never had it.
    let both = killed(promoted_v3("a96aa1a-cmake"), "M", Some("SimBuild"));
    assert_eq!(reviewed_solve_timeouts(&both, &after, &entry), 0);
    // No promoted state for the model, or no promoted states at all.
    let other = failed_in_solve("N");
    assert_eq!(reviewed_solve_timeouts(&other, &after, &entry), 0);
    assert_eq!(
        reviewed_solve_timeouts(&promoted_v3("a96aa1a-cmake"), &after, &entry),
        0
    );

    let mut promoted = killed(
        promoted_v3("a96aa1a-cmake"),
        HEAT_EXCHANGER,
        Some("SimBuild"),
    );
    let checked_in = killed(header("a96aa1a-cmake"), HEAT_EXCHANGER, Some("SimBuild"));
    promoted.solve_models = checked_in.solve_models + 1;
    let error = choose_baseline(&promoted, &checked_in)
        .expect_err("a model killed in SimBuild on both sides excuses no drop");
    assert!(error.to_string().contains("solve models"), "{error}");
}

#[test]
fn the_listed_heat_exchanger_simbuild_kill_lowers_the_migration_solve_floor_by_one() {
    let mut promoted = failed_in_solve(HEAT_EXCHANGER);
    let checked_in = killed(header("a96aa1a-cmake"), HEAT_EXCHANGER, Some("SimBuild"));
    promoted.solve_models = checked_in.solve_models + 1;
    assert_eq!(
        choose_baseline(&promoted, &checked_in)
            .expect("the listed SimBuild kill excuses one solve"),
        BaselineChoice::CheckedInMigration
    );

    promoted.solve_models = checked_in.solve_models + 2;
    let error = choose_baseline(&promoted, &checked_in).expect_err("only one solve is excused");
    assert!(error.to_string().contains("solve models"), "{error}");

    promoted.solve_models = checked_in.solve_models + 1;
    let compiled = killed(header("a96aa1a-cmake"), HEAT_EXCHANGER, None);
    let error =
        choose_baseline(&promoted, &compiled).expect_err("not killed, so nothing is excused");
    assert!(error.to_string().contains("solve models"), "{error}");
}
