use super::super::{
    empty_omc_result, omc_session::OmcSimSettings, tight_reference::tight_tolerance,
};
use super::*;
use serde_json::{Value, json};

fn target() -> Target {
    Target {
        model_name: "Modelica.Examples.A".to_string(),
        tolerance: Some(1e-8),
        jacobian: None,
        channel: "x".into(),
        reason: "Observe the displacement.".into(),
        investigation: Investigation::Unresolved,
    }
}

fn timed(paths: &MslPaths) -> SimModelResult {
    std::fs::create_dir_all(&paths.omc_trace_dir).unwrap();
    std::fs::write(paths.results_dir.join("original.json"), "original").unwrap();
    SimModelResult {
        status: "success".into(),
        omc_settings: Some(OmcSimSettings {
            tolerance: Some(1e-6),
            start_time: Some(0.0),
            stop_time: Some(1.0),
            number_of_intervals: Some(500),
            ..Default::default()
        }),
        trace_file: Some("original.json".into()),
        omc_diagnostics: Some("timed diagnostics".into()),
        sim_system_seconds: Some(0.123),
        ..empty_omc_result()
    }
}

#[test]
fn policy_rejects_unreviewable_or_ambiguous_settings() {
    let policy = |targets: Vec<Value>| {
        json!({
            "schema": "msl_omc_reference_tolerances_v1",
            "overrides": targets
        })
        .to_string()
    };
    let valid = json!(target());
    assert!(parse(&policy(vec![valid.clone(), valid.clone()])).is_err());
    assert!(parse(&policy(vec![valid.clone()]).replace("_v1", "_v2")).is_err());
    for (key, value) in [
        ("model_name", json!("A")),
        ("model_name", json!("../X")),
        ("tolerance", json!(-1e-7)),
        ("tolerance", json!(0)),
        ("reason", json!(" ")),
        ("channel", json!("")),
        ("investigation", json!("typo")),
        ("omc_version", json!("specific build")),
    ] {
        let mut bad = valid.clone();
        bad[key] = value;
        assert!(parse(&policy(vec![bad])).is_err(), "{key}");
    }
    assert_eq!(
        parse(&policy(vec![valid])).unwrap()[&target().model_name],
        target()
    );
}

#[test]
fn missing_mismatched_and_failed_reruns_do_not_fall_back_to_the_timed_trace() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let mut result = timed(&paths);
    let target = target();
    let name = &target.model_name;
    let current = json!({"run": 42});
    assert!(
        result
            .plan_reference(&paths, Some(&target), &current)
            .is_some()
    );
    assert!(result.comparison_path(&paths, name).is_err());
    assert!(
        result
            .plan_reference(&paths, Some(&target), &current)
            .is_none()
    );
    assert!(
        result
            .plan_reference(&paths, Some(&target), &Value::Null)
            .is_some()
    );
    result.omc_settings.as_mut().unwrap().number_of_intervals = None;
    assert!(
        result
            .plan_reference(&paths, Some(&target), &Value::Null)
            .is_none()
    );
    assert!(result.comparison_path(&paths, name).is_err());
    assert!(result.comparison_diagnostics().is_none());
    assert_eq!(result.sim_system_seconds, Some(0.123));
    assert_eq!(result.trace_file.as_deref(), Some("original.json"));
}

#[test]
fn the_selected_artifact_controls_excursion_checks_and_cannot_replace_a_speed_sample() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let mut result = timed(&paths);
    let mut target = target();
    let selected =
        Purpose::Comparison.relative(&target.model_name, target.tolerance.unwrap(), None);
    std::fs::write(dir.path().join(&selected), "comparison").unwrap();
    result.comparison_reference = Some(ComparisonReference {
        target: target.clone(),
        outcome: ReferenceTrace::Trace {
            file: selected.to_string_lossy().into_owned(),
            tolerance: target.tolerance.unwrap(),
            diagnostics: Some("comparison diagnostics".into()),
        },
    });
    assert!(
        result
            .plan_reference(&paths, Some(&target), &Value::Null)
            .is_none()
    );
    assert_eq!(
        result.comparison_path(&paths, &target.model_name).unwrap(),
        dir.path().join(selected)
    );
    assert_eq!(
        result.comparison_diagnostics(),
        Some("comparison diagnostics")
    );
    assert_eq!(tight_tolerance(&result), Some(1e-10));
    assert_eq!(result.omc_settings.as_ref().unwrap().tolerance, Some(1e-6));
    assert_eq!(result.sim_system_seconds, Some(0.123));
    result.tight_reference = Some(ReferenceTrace::Unavailable {
        reason: "old".into(),
        attempted_in: Value::Null,
    });
    target.tolerance = Some(1e-9);
    assert!(
        result
            .plan_reference(&paths, Some(&target), &Value::Null)
            .is_some()
    );
    assert!(result.tight_reference.is_none());
    assert!(result.comparison_path(&paths, &target.model_name).is_err());
    assert!(result.plan_reference(&paths, None, &Value::Null).is_none());
    assert_eq!(result.comparison_diagnostics(), Some("timed diagnostics"));
    assert_eq!(tight_tolerance(&result), Some(1e-8));
    assert_eq!(
        result.comparison_path(&paths, &target.model_name).unwrap(),
        dir.path().join("original.json")
    );
}

#[test]
fn new_tool_defaults_are_never_loosened() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let mut result = timed(&paths);
    for tol in [1e-8, 1e-9] {
        result.omc_settings.as_mut().unwrap().tolerance = Some(tol);
        assert!(
            result
                .plan_reference(&paths, Some(&target()), &Value::Null)
                .is_none()
        );
        assert_eq!(result.comparison_tolerance(), Some(tol));
        assert!(result.comparison_reference.is_none());
    }
}

#[test]
fn the_default_audit_is_a_focused_run_and_explicit_model_lists_still_work() {
    let paths = MslPaths::current();
    let mut args = super::super::test_support::test_args();
    args.reference_policy.audit_reference_tolerances = true;
    let policy = load(&args.reference_policy, &paths.repo_root).unwrap();
    let baseline: Value = serde_json::from_slice(
        &std::fs::read(
            paths
                .repo_root
                .join("crates/rumoca-test-msl/tests/msl_tests/msl_quality_baseline.json"),
        )
        .unwrap(),
    )
    .unwrap();
    let targets = baseline["model_states"].as_object().unwrap();
    let audit = policy.select(&args, &paths).unwrap();
    assert!(!audit.names.is_empty());
    assert!(audit.names.iter().all(|name| targets.contains_key(name)));
    assert_ne!(
        super::super::reference_paths(&args).results_dir,
        paths.results_dir
    );
    let dir = tempfile::tempdir().unwrap();
    let file = dir.path().join("only.json");
    std::fs::write(
        &file,
        r#"["Modelica.Clocked.Examples.Elementary.BooleanSignals.TickBasedPulse"]"#,
    )
    .unwrap();
    args.target_models_file = Some(file);
    assert_eq!(
        policy.select(&args, &paths).unwrap().names,
        ["Modelica.Clocked.Examples.Elementary.BooleanSignals.TickBasedPulse"]
    );
}

#[test]
fn solver_controls_are_closed_and_cannot_support_an_msl_proposal() {
    let parse_one = |row| {
        parse(
            &json!({
                "schema": "msl_omc_reference_tolerances_v1",
                "overrides": [row]
            })
            .to_string(),
        )
    };
    let mut row = json!(target());
    row.as_object_mut().unwrap().remove("tolerance");
    assert!(parse_one(row.clone()).is_err());
    row["jacobian"] = json!("internal_numerical");
    row["investigation"] = json!("msl_experiment");
    assert!(parse_one(row.clone()).is_err());
    row["investigation"] = json!("openmodelica");
    assert!(parse_one(row.clone()).is_ok());
    row["jacobian"] = json!("internalNumerical -s=ida");
    assert!(parse_one(row).is_err());
}

#[test]
fn changing_the_confirmation_method_invalidates_only_the_untimed_evidence() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let mut result = timed(&paths);
    let mut target = target();
    target.tolerance = None;
    target.jacobian = Some(Jacobian::InternalNumerical);
    target.investigation = Investigation::Openmodelica;
    let failed = ReferenceTrace::Unavailable {
        reason: "original Jacobian timed out".into(),
        attempted_in: json!("run"),
    };
    result.tight_reference = Some(failed.clone());
    let run = json!("run");
    assert!(result.plan_reference(&paths, Some(&target), &run).is_none());
    assert!(result.tight_reference.is_none());
    assert_eq!(result.comparison_tolerance(), Some(1e-6));
    assert_eq!(tight_tolerance(&result), Some(1e-8));
    assert_eq!(result.comparison_diagnostics(), Some("timed diagnostics"));
    assert_eq!(result.rerun_jacobian(), target.jacobian);
    assert_eq!(
        result.comparison_path(&paths, &target.model_name).unwrap(),
        dir.path().join("original.json")
    );
    result.tight_reference = Some(failed.clone());
    assert!(result.plan_reference(&paths, Some(&target), &run).is_none());
    assert_eq!(result.tight_reference, Some(failed));
    assert!(result.plan_reference(&paths, None, &run).is_none());
    assert!(result.tight_reference.is_none());
    assert!(result.rerun_jacobian().is_none());
    assert_eq!(result.sim_system_seconds, Some(0.123));
}
