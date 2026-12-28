use super::super::super::tight_reference::tight_request;
use super::*;

fn policy() -> Target {
    Target {
        integration_after_timeout: Some(Integration::Gbode),
        investigation: Investigation::Openmodelica,
        ..target()
    }
}

fn timeout(response: &str) -> SimModelResult {
    SimModelResult {
        status: "timeout".into(),
        omc_wall_seconds: Some(540.0),
        timeout_experiment: Some(
            serde_json::from_value(json!({
                "model": target().model_name, "response": response
            }))
            .unwrap(),
        ),
        ..empty_omc_result()
    }
}

#[test]
fn timeout_requires_the_original_model_and_a_consistent_experiment() {
    let policy = policy();
    policy.validate().unwrap();
    for response in [
        "(0,1,1e-6,500,0.01)",
        "(0,1,1e-6,0,0)",
        "(0,1,0,500,0.002)",
        "(0,1,1e-6,500)",
        "(0,1,1e-6,500,0.002) trailing",
        "false",
    ] {
        assert!(
            serde_json::from_value::<TimeoutExperiment>(json!({
                "model": policy.model_name, "response": response
            }))
            .is_err(),
            "{response}"
        );
    }
    let mut result = timeout("(0.0, 2.5, 1e-6, 25000, 1e-4)");
    assert!(policy.applies_to(&result));
    assert!(
        !Target {
            model_name: "Other.M".into(),
            ..policy.clone()
        }
        .applies_to(&result)
    );
    for status in ["error", "success", "not_started", "skipped"] {
        result.status = status.into();
        assert!(!policy.applies_to(&result));
    }
    result.status = "timeout".into();
    result.trace_file = Some("stale.json".into());
    assert!(!policy.applies_to(&result));
    assert!(
        Target {
            integration: Some(Integration::Gbode),
            ..policy
        }
        .validate()
        .is_err()
    );
}

#[test]
fn a_timeout_names_the_solver_and_preserves_a_stricter_experiment_tolerance() {
    let result = timeout("(0,1,1e-9,2,0.5)");
    let settings = result.reference_settings().unwrap();
    let integration = Integration::DasslHybrid;
    let control = Control::AfterTimeout(integration);
    let request = Target {
        integration_after_timeout: Some(integration),
        ..policy()
    }
    .comparison_request(&result)
    .unwrap();
    assert!(request.options().contains("tolerance=1e-9"));
    assert!(request.options().contains("method=\"dassl\""));
    assert!(request.options().contains("simflags=\"-nls=hybrid\""));
    assert!(Request::original_tolerance(settings, Control::Integration(integration)).is_none());
    let timed = OmcSimSettings {
        method: Some("dassl".into()),
        ..settings.clone()
    };
    assert!(Request::original_tolerance(&timed, control).is_none());
}

#[test]
fn timeout_keeps_timing_separate_and_requires_two_complete_matching_grids() {
    let dir = tempfile::tempdir().unwrap();
    let paths = MslPaths::current().with_results_dir(dir.path());
    let policy = policy();
    let mut result = timeout("(0.0, 1.0, 1e-6, 2, 0.5)");
    let selected = result
        .plan_reference(&paths, Some(&policy), &Value::Null)
        .unwrap();
    let tight = tight_request(&result).unwrap();
    for request in [&selected, &tight] {
        assert!(
            request
                .options()
                .contains("startTime=0, stopTime=1, numberOfIntervals=2")
        );
        assert!(request.options().contains("method=\"gbode\""));
    }
    assert_eq!(result.comparison_tolerance(), Some(1e-8));
    assert_eq!(tight_tolerance(&result), Some(1e-10));
    assert_eq!(result.status, "timeout");
    assert_eq!(result.omc_wall_seconds, Some(540.0));
    assert!(result.omc_settings.is_none() && result.sim_system_seconds.is_none());
    assert!(result.requires_confirmation());
    let grid = [0.0, 0.5, 1.0];
    let good = write(&paths, "good", &grid, &grid.map(Some));
    let hole = write(&paths, "hole", &[0., 1.], &[Some(0.), Some(1.)]);
    let mut other = write(&paths, "other", &grid, &grid.map(Some));
    other.names[1] = "different".into();
    let verify = |trace, tight| result.verify_recompilation(&paths, &good.names, trace, tight);
    assert!(verify(&good, Some(&good)).is_ok());
    assert!(verify(&good, None).is_err());
    assert!(verify(&hole, Some(&good)).is_err());
    assert!(verify(&good, Some(&hole)).is_err());
    assert!(verify(&good, Some(&other)).is_err());
}
