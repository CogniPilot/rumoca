use super::super::super::trace_store::TraceStore;
use super::*;

fn invalid(defect: Defect) -> Target {
    Target {
        legacy_instantiation_for: Some(defect),
        investigation: Investigation::Openmodelica,
        tolerance: None,
        ..target()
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

#[test]
fn the_compiler_retry_requires_a_matching_nonfinite_signal_and_diagnostic() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let mut result = timed(&paths);
    result.omc_settings.as_mut().unwrap().number_of_intervals = Some(2);
    let target = invalid(Defect::NonfiniteChannel);
    target.validate().unwrap();
    let run = json!({"run":1});
    let times = [0., 0.5, 1.];
    let good = [Some(0.), Some(0.5), Some(1.)];
    let broken = write(&paths, "original.json", &times, &[Some(0.), None, None]);
    let warning = |name: &str| {
        format!(
            "|  |  | (({name} >= -1)) --> \"Variable violating min constraint: -1 <= {name}, has value: nan\""
        )
    };
    result.omc_diagnostics = Some(warning("a.x"));
    assert!(result.plan_reference(&paths, Some(&target), &run).is_none());
    assert!(result.comparison_path(&paths, &target.model_name).is_err());
    result.omc_diagnostics = Some(warning("x"));
    let request = result
        .plan_reference(&paths, Some(&target), &json!({"run":2}))
        .unwrap();
    assert_eq!(
        request.options(),
        ", tolerance=1e-6, startTime=0, stopTime=1, numberOfIntervals=2"
    );
    let clean = write(&paths, "clean.json", &times, &good);
    let gap = write(&paths, "gap.json", &[0., 0.4, 0.4, 1.], &[Some(0.); 4]);
    let check =
        |selected, tight| result.verify_recompilation(&paths, &broken.names, selected, tight);
    check(&clean, Some(&clean)).unwrap();
    assert!(check(&clean, None).is_err());
    assert!(check(&broken, Some(&clean)).is_err());
    assert!(check(&clean, Some(&broken)).is_err());
    assert!(check(&clean, Some(&gap)).is_err());
    let mut missing = write(&paths, "missing.json", &times, &good);
    missing.names.pop();
    assert!(check(&missing, Some(&missing)).is_err());
    write(&paths, "original.json", &times, &good);
    assert!(check(&clean, Some(&clean)).is_err());
    assert!(result.plan_reference(&paths, Some(&target), &run).is_none());
    assert!(result.comparison_reference.is_none());
    assert_eq!(result.sim_system_seconds, Some(0.123));
}

#[test]
fn zero_duration_retry_requires_time_zero_division_and_retains_a_dassl_control() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let mut result = timed(&paths);
    let settings = result.omc_settings.as_mut().unwrap();
    settings.number_of_intervals = Some(2);
    settings.method = Some("dassl".into());
    settings.simflags = Some(String::new());
    let target = Target {
        integration: Some(Integration::Gbode),
        ..invalid(Defect::NoTimeAdvance)
    };
    target.validate().unwrap();
    let run = json!({"run":1});
    let log = "LOG_ASSERT | debug | division by zero at time 0, (a=0) / (b=0), where divisor b expression is: x";
    result.omc_diagnostics = Some(log.into());
    write(&paths, "original.json", &[0., 0.1], &[Some(0.); 2]);
    assert!(result.plan_reference(&paths, Some(&target), &run).is_none());
    assert!(result.comparison_path(&paths, &target.model_name).is_err());
    write(&paths, "original.json", &[0., 0.5, 1.], &[Some(0.); 3]);
    assert!(result.plan_reference(&paths, Some(&target), &run).is_none());
    assert!(result.comparison_reference.is_none());
    write(&paths, "original.json", &[0.], &[Some(0.)]);
    let request = result.plan_reference(&paths, Some(&target), &run).unwrap();
    assert!(request.options().ends_with(", method=\"gbode\""));
    let control = request
        .with_original_solver(result.omc_settings.as_ref().unwrap())
        .unwrap();
    assert_eq!(
        control.options(),
        ", tolerance=1e-6, startTime=0, stopTime=1, numberOfIntervals=2"
    );
    result.omc_diagnostics = Some(log.replace("time 0", "time 1"));
    assert!(result.plan_reference(&paths, Some(&target), &run).is_none());
    assert!(result.comparison_path(&paths, &target.model_name).is_err());
}

#[test]
fn a_reported_success_cannot_hide_an_unrelated_control() {
    let base = invalid(Defect::NonfiniteChannel);
    let mut value = json!(base);
    for (name, setting) in [
        ("compiler_workaround", json!("legacy_instantiation")),
        ("integration", json!("gbode")),
        ("tolerance", json!(1e-9)),
        ("investigation", json!("msl_experiment")),
        ("jacobian", json!("internal_numerical")),
        ("initialization", json!("actual_first")),
    ] {
        value[name] = setting;
        assert!(
            serde_json::from_value::<Target>(value.clone())
                .unwrap()
                .validate()
                .is_err()
        );
        value = json!(base);
    }
}
