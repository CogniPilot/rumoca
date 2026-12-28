mod invalid_output;
mod linear;
mod timeout;

use super::super::{
    empty_omc_result, omc_session::OmcSimSettings, tight_reference::tight_tolerance,
    trace_store::TraceStore,
};
use super::*;
use serde_json::{Value, json};

#[test]
fn reference_sources_require_plain_qualified_class_paths() {
    assert_eq!(
        qualified_class("Modelica.Examples.X_2").unwrap(),
        ("Modelica", "Examples.X_2")
    );
    for invalid in [
        "Modelica",
        ".Modelica.X",
        "Modelica..X",
        "Modelica.X.",
        "Modelica.2X",
        "Modelica.a[b.c]",
        "Modelica.abc/def",
    ] {
        assert!(qualified_class(invalid).is_err(), "{invalid}");
    }
}

fn write(paths: &MslPaths, name: &str, times: &[f64], samples: &[Option<f64>]) -> TraceStore {
    let path = paths.results_dir.join(name);
    let data = json!({
        "model_name": target().model_name,
        "names": ["x", "y"],
        "times": times,
        "data": [samples, times]
    });
    std::fs::write(&path, data.to_string()).unwrap();
    TraceStore::from_trace_json(&path, &paths.results_dir).unwrap()
}

fn target() -> Target {
    Target {
        model_name: "Modelica.Examples.A".to_string(),
        tolerance: Some(1e-8),
        jacobian: None,
        integration: None,
        integration_after_timeout: None,
        initialization: None,
        negative_axis: None,
        legacy_instantiation_for: None,
        compiler_workaround: None,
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
        ("integration", json!("gbode")),
        ("integration", json!({"max_step_seconds": 2.5e-6})),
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
fn integration_investigations_require_one_checked_profile() {
    let read = |row| {
        parse(
            &json!({
                "schema": "msl_omc_reference_tolerances_v1",
                "overrides": [row],
            })
            .to_string(),
        )
    };
    let mut row = json!(target());
    row["investigation"] = json!("openmodelica");
    for profile in [
        json!("dassl_hybrid"),
        json!({"dassl_hybrid_max_step_seconds": 1e-4}),
        json!("gbode"),
        json!({"max_step_seconds": 2.5e-6}),
        json!({"gbode_max_step_seconds": 1e-4}),
    ] {
        row["integration"] = profile;
        assert!(read(row.clone()).is_ok());
        let mut combined = row.clone();
        combined["jacobian"] = json!("internal_numerical");
        assert!(read(combined).is_err());
    }
    for invalid in [json!(0), json!(-1e-6), json!("1e-6 -otherFlag")] {
        for key in [
            "max_step_seconds",
            "dassl_hybrid_max_step_seconds",
            "gbode_max_step_seconds",
        ] {
            row["integration"] = json!({(key): invalid});
            assert!(read(row.clone()).is_err());
        }
    }
    row["integration"] = json!("gbode -otherFlag");
    assert!(read(row).is_err());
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
    assert_eq!(result.rerun_control(), target.control());
    assert_eq!(
        result.comparison_path(&paths, &target.model_name).unwrap(),
        dir.path().join("original.json")
    );
    result.tight_reference = Some(failed.clone());
    assert!(result.plan_reference(&paths, Some(&target), &run).is_none());
    assert_eq!(result.tight_reference, Some(failed));
    assert!(result.plan_reference(&paths, None, &run).is_none());
    assert!(result.tight_reference.is_none());
    assert!(result.rerun_control().is_none());
    assert_eq!(result.sim_system_seconds, Some(0.123));
}

fn compiler_target() -> Target {
    Target {
        compiler_workaround: Some(CompilerWorkaround::DisableSimplifyIfEquations),
        investigation: Investigation::Openmodelica,
        tolerance: None,
        ..target()
    }
}

#[test]
fn compiler_controls_are_closed_and_orthogonal_to_solver_controls() {
    let read = |row| {
        parse(
            &json!({
                "schema": "msl_omc_reference_tolerances_v1", "overrides": [row],
            })
            .to_string(),
        )
    };
    let row = json!(compiler_target());
    assert!(read(row.clone()).is_ok());
    for (key, value) in [
        ("tolerance", json!(1e-8)),
        ("initialization", json!("actual_first")),
        ("jacobian", json!("internal_numerical")),
        ("investigation", json!("msl_experiment")),
        ("compiler_workaround", json!("anything --more-flags")),
    ] {
        let mut changed = row.clone();
        changed[key] = value;
        assert!(read(changed).is_err(), "{key}");
    }
}

fn internal_error(paths: &MslPaths) -> SimModelResult {
    SimModelResult {
        status: "error".into(),
        omc_diagnostics: Some(
            "Error: Internal error - BackendDAEOptimize.makeEquationToResidualExp failed to transform equation: b = true to residual form!".into()
        ),
        ..timed(paths)
    }
}

#[test]
fn legacy_instantiation_is_only_for_a_reported_event_iteration_limit() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let legacy = Target {
        compiler_workaround: Some(CompilerWorkaround::LegacyInstantiation),
        ..compiler_target()
    };
    let mut result = internal_error(&paths);
    assert!(!legacy.applies_to(&result));
    result.omc_diagnostics = Some(
        "LOG_ASSERT | debug | Simulation terminated due to too many, i.e. 20, event iterations."
            .into(),
    );
    assert!(!compiler_target().applies_to(&result));
    assert!(legacy.applies_to(&result));
    let request = legacy.comparison_request(&result).unwrap();
    assert_eq!(
        request.options(),
        ", tolerance=1e-6, startTime=0, stopTime=1, numberOfIntervals=500"
    );
    assert_ne!(
        Purpose::Comparison.relative("M", 1e-6, legacy.control()),
        Purpose::Comparison.relative("M", 1e-6, compiler_target().control())
    );
    result.status = "success".into();
    assert!(!legacy.applies_to(&result));
}

#[test]
fn only_a_contradiction_in_omc_can_select_the_negative_axis_control() {
    use super::super::omc_session::OutputFormat;
    use super::super::trace_store::TraceStore;
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let mut result = timed(&paths);
    let target = Target {
        investigation: Investigation::Openmodelica,
        tolerance: None,
        negative_axis: Some(
            serde_json::from_value(json!({
                "real": "p.re", "imaginary": "p.im"
            }))
            .unwrap(),
        ),
        ..target()
    };
    target.validate().unwrap();
    let trace = |name: &str, angle: f64, real: f64| {
        let path = dir.path().join(name);
        let data = json!({
            "model_name": target.model_name,
            "names": ["p.re", "p.im", "x", "alias"],
            "times": [0.0, 1.0],
            "data": [[real, 1.0], [-0.0, 0.0], [angle, 0.0], [42.0, 42.0]]
        });
        std::fs::write(&path, data.to_string()).unwrap();
        TraceStore::from_trace_json(&path, dir.path()).unwrap()
    };
    let run = json!({"run":1});
    let pi = std::f64::consts::PI;
    for (angle, real) in [(pi, -1.0), (-pi, -1.0), (0.0, 0.0), (0.0, 1.0)] {
        trace("original.json", angle, real);
        assert!(result.plan_reference(&paths, Some(&target), &run).is_none());
        assert!(result.comparison_reference.is_none());
    }
    let bad = trace("original.json", 0.0, -1.0);
    let request = result.plan_reference(&paths, Some(&target), &run).unwrap();
    assert_eq!(request.output_format(), OutputFormat::Mat);
    assert!(request.options().contains("tolerance=1e-6"));
    let mut selected = trace("selected.json", -pi, -1.0);
    let tight = trace("tight.json", pi, -1.0);
    result
        .verify_recompilation(&paths, &bad.names, &selected, Some(&tight))
        .unwrap();
    assert!(
        result
            .verify_recompilation(&paths, &bad.names, &bad, None)
            .is_err()
    );
    assert!(
        result
            .verify_recompilation(&paths, &bad.names, &selected, Some(&bad))
            .is_err()
    );
    selected.names.pop();
    assert!(
        result
            .verify_recompilation(&paths, &bad.names, &selected, None)
            .is_err()
    );
    trace("original.json", pi, -1.0);
    assert!(
        result
            .verify_recompilation(&paths, &bad.names, &tight, None)
            .is_err()
    );
    assert_eq!(result.sim_system_seconds, Some(0.123));
}

#[test]
fn direct_initialization_requires_a_complete_solver_failure_and_clean_independent_trace() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let target = Target {
        initialization: Some(Initialization::ActualFirst),
        compiler_workaround: None,
        ..compiler_target()
    };
    let name = &target.model_name;
    let log = include_str!("../simulation_result/rejected-homotopy.txt");
    let mut result = internal_error(&paths);
    result.error = Some(log.into());
    let settings = result.omc_settings.as_mut().unwrap();
    settings.method = Some("dassl".into());
    settings.simflags = Some(String::new());
    for invalid in [
        log.replace("system 17", "system unknown"),
        log.replace("time=0.", "time=0.1."),
        format!("{log}LOG_ASSERT | error | a model assertion failed"),
        format!("{log}| | | unexpected diagnostic"),
        include_str!("../simulation_result/nonfinite-homotopy.txt").into(),
    ] {
        result.omc_diagnostics = Some(invalid);
        assert!(!target.applies_to(&result));
    }
    result.omc_diagnostics = Some(log.into());
    let request = result
        .plan_reference(&paths, Some(&target), &json!("run"))
        .unwrap();
    assert_eq!(
        request.options(),
        r#", tolerance=1e-6, startTime=0, stopTime=1, numberOfIntervals=500, simflags="-noHomotopyOnFirstTry""#
    );
    assert!(!result.reference_assertions(&paths, name).is_empty());
    let file = Purpose::Comparison.relative(name, 1e-6, target.control());
    std::fs::write(paths.results_dir.join(&file), "initialization").unwrap();
    let confirmation = "LOG_SUCCESS | info | The initialization finished successfully without homotopy method.\nLOG_SUCCESS | info | The simulation finished successfully.";
    for (message, eligible) in [
        (
            confirmation.replace("without homotopy method", "with 3 homotopy steps"),
            false,
        ),
        (
            format!("{confirmation}\nLOG_ASSERT | error | assertion failed"),
            false,
        ),
        (confirmation.to_owned(), true),
    ] {
        result.comparison_reference.as_mut().unwrap().outcome = ReferenceTrace::Trace {
            file: file.to_string_lossy().into_owned(),
            tolerance: 1e-6,
            diagnostics: Some(message),
        };
        assert_eq!(result.comparison_path(&paths, name).is_ok(), eligible);
        assert_eq!(
            result.reference_assertions(&paths, name).is_empty(),
            eligible
        );
    }
    assert_eq!(result.error.as_deref(), Some(log));
    std::fs::remove_file(paths.results_dir.join(&file)).unwrap();
    assert!(!result.reference_assertions(&paths, name).is_empty());
    result.status = "success".into();
    assert!(!target.applies_to(&result));
}

#[test]
fn a_runtime_tearing_retry_requires_the_whole_integration_failure() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let policy = Target {
        compiler_workaround: Some(CompilerWorkaround::OmcTearing),
        ..compiler_target()
    };
    let mut result = internal_error(&paths);
    let start =
        "LOG_SUCCESS | info | The initialization finished successfully without homotopy method.";
    let failure = "LOG_ASSERT | debug | Solving non-linear system 42 failed at time=0.098.";
    let log = format!(
        "{start}\n{failure}\n|  |  | For more information please use -lv LOG_NLS.\nOMC simulation returned no result file"
    );
    for other in [
        failure.into(),
        log.replace("42", "-42"),
        log.replace("0.098", "0"),
        log.replace("0.098", "1.1"),
        log.replace("0.098", "NaN"),
        log.replace("debug", "error"),
        format!("{log}\nLOG_ASSERT | error | a model assertion failed"),
        format!("{log}\n{failure}"),
    ] {
        result.omc_diagnostics = Some(other);
        assert!(!policy.applies_to(&result));
    }
    result.omc_diagnostics = Some(log);
    assert!(policy.applies_to(&result));
    assert_eq!(
        policy.comparison_request(&result).unwrap().options(),
        ", tolerance=1e-6, startTime=0, stopTime=1, numberOfIntervals=500"
    );
    result.status = "success".into();
    assert!(!policy.applies_to(&result));
}

#[test]
fn tearing_retry_requires_a_nonfinite_iterate_then_failed_initialization() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let target = Target {
        compiler_workaround: Some(CompilerWorkaround::OmcTearing),
        ..compiler_target()
    };
    let mut result = internal_error(&paths);
    let iterate = "  LOG_NLS   | error | residualFunc23: Iteration variable `a[2]` is inf or nan.";
    let failure = "LOG_ASSERT | error | Failed to solve the initialization problem with global homotopy with equidistant step size.";
    let log = include_str!("../simulation_result/nonfinite-homotopy.txt");
    for unrelated in [
        iterate.into(),
        failure.into(),
        format!("{failure}\n{iterate}"),
        log.replacen("error", "warning", 1),
        log.replace("LOG_ASSERT", "LOG_STDOUT"),
        log.replace("residualFunc23", "residualFuncX"),
        log.replace("system 23", "system 99"),
        log.replace("time=0.", "time=1."),
        log.replace("`a[2]`", "``"),
        format!("{log}LOG_ASSERT | error | a model assertion failed"),
        format!("{log}|   |   | unexpected diagnostic"),
    ] {
        result.omc_diagnostics = Some(unrelated);
        assert!(!target.applies_to(&result));
    }
    result.omc_diagnostics = Some(log.into());
    assert!(target.applies_to(&result));
    assert_eq!(
        target.comparison_request(&result).unwrap().options(),
        ", tolerance=1e-6, startTime=0, stopTime=1, numberOfIntervals=500"
    );
    result.status = "success".into();
    assert!(!target.applies_to(&result));
}

#[test]
fn only_the_matching_failure_can_select_a_separate_compiler_run() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let target = compiler_target();
    let name = &target.model_name;
    let mut result = internal_error(&paths);
    let current = json!("run");
    let request = result
        .plan_reference(&paths, Some(&target), &current)
        .unwrap();
    assert_eq!(
        request.options(),
        ", tolerance=1e-6, startTime=0, stopTime=1, numberOfIntervals=500"
    );
    assert!(result.comparison_path(&paths, name).is_err());
    assert!(
        result
            .plan_reference(&paths, Some(&target), &current)
            .is_none()
    );
    let mut selected = result.comparison_reference.take().unwrap();
    selected.outcome = ReferenceTrace::Trace {
        file: "original.json".into(),
        tolerance: 1e-6,
        diagnostics: None,
    };
    result.comparison_reference = Some(selected);
    assert!(result.comparison_path(&paths, name).is_err());
    let relative = Purpose::Comparison.relative(name, 1e-6, target.control());
    let artifact = paths.results_dir.join(&relative);
    std::fs::write(&artifact, "recompiled").unwrap();
    result.comparison_reference.as_mut().unwrap().outcome = ReferenceTrace::Trace {
        file: relative.to_string_lossy().into_owned(),
        tolerance: 1e-6,
        diagnostics: None,
    };
    assert_eq!(result.comparison_path(&paths, name).unwrap(), artifact);
    assert!(result.comparison_path(&paths, "Modelica.Other").is_err());
    assert_eq!(result.status, "error");
    assert!(
        result
            .omc_diagnostics
            .as_ref()
            .unwrap()
            .contains("Internal error")
    );
    assert_eq!(result.sim_system_seconds, Some(0.123));
    result.status = "success".into();
    assert!(
        result
            .plan_reference(&paths, Some(&target), &current)
            .is_none()
    );
    assert!(result.comparison_reference.is_none());
    assert_eq!(
        result.comparison_path(&paths, name).unwrap(),
        dir.path().join("original.json")
    );
}

#[test]
fn unrelated_diagnostics_and_unknown_settings_cannot_supply_a_reference() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let target = compiler_target();
    let attempt = |result: &mut SimModelResult| {
        assert!(
            result
                .plan_reference(&paths, Some(&target), &Value::Null)
                .is_none()
        );
        assert!(result.comparison_path(&paths, &target.model_name).is_err());
    };
    let mut result = internal_error(&paths);
    result.omc_settings = None;
    attempt(&mut result);
    let mut result = internal_error(&paths);
    result.omc_diagnostics = Some("Error: Internal error - index reduction".into());
    attempt(&mut result);
    assert!(result.comparison_reference.is_none());
    let mut result = internal_error(&paths);
    result.status = "timeout".into();
    attempt(&mut result);
}
