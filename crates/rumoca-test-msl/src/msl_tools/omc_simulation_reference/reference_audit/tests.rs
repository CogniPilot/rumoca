use super::super::{empty_omc_result, test_support::test_args};
use super::*;
use rumoca_sim::sim_trace_compare::SimTrace;
use std::fs;

fn settings() -> OmcSimSettings {
    OmcSimSettings {
        number_of_intervals: Some(2),
        start_time: Some(0.0),
        stop_time: Some(1.0),
        tolerance: Some(1e-6),
        ..Default::default()
    }
}

fn trace(value: f64) -> SimTrace {
    SimTrace {
        model_name: Some("Modelica.P.A".into()),
        times: vec![0., 0.5, 1., 1.],
        names: vec!["x".into()],
        data: vec![vec![Some(0.), Some(value), Some(0.), Some(100.)]],
        variable_meta: None,
        certification_profile: None,
        experiment: None,
        termination: None,
        required_channels: vec![],
    }
}

#[test]
fn finite_reference_samples_can_overflow_their_absolute_change() {
    let measure = |last| {
        convergence::measure(
            &settings(),
            [1e-6, 1e-8, 1e-10],
            [trace(0.), trace(f64::MAX), trace(last)],
        )
    };
    assert_eq!(measure(0.).unwrap().confirmation.absolute_change, f64::MAX);
    let error = measure(-f64::MAX).unwrap_err();
    assert!(error.to_string().contains("not finite at 0.5"));
}

#[test]
fn identical_event_values_do_not_hide_an_entire_sampled_grid() {
    let repeated = |value| SimTrace {
        times: vec![0., 0., 0.5, 0.5, 1., 1.],
        data: vec![vec![
            Some(0.),
            Some(0.),
            Some(value),
            Some(value),
            Some(0.),
            Some(0.),
        ]],
        ..trace(value)
    };
    let check = |middle| {
        convergence::measure(
            &settings(),
            [1e-6, 1e-8, 1e-10],
            [repeated(9.), middle, repeated(1.)],
        )
    };
    let evidence = check(repeated(2.)).unwrap();
    assert_eq!((evidence.samples, evidence.ambiguous), (3, 0));
    assert_eq!(evidence.initial.values, [9., 2., 1.]);
    assert_eq!(evidence.all_samples.initial_lower, 7.);
    assert_eq!(evidence.all_samples.confirmation_upper, 1.);

    let mut changed = repeated(2.);
    changed.data[0][3] = Some(2.0_f64.next_up());
    let evidence = check(changed).unwrap();
    assert_eq!((evidence.samples, evidence.ambiguous), (2, 1));
    assert!(evidence.all_samples.confirmation_upper > 1.);

    let mut incomplete = repeated(2.);
    incomplete.data[0][3] = None;
    assert!(check(incomplete).is_err());
}

#[test]
fn convergence_never_picks_an_event_side_or_interpolates_a_missing_grid_point() {
    let tolerances = [1e-6, 1e-8, 1e-10];
    let check =
        |middle| convergence::measure(&settings(), tolerances, [trace(9.), middle, trace(1.)]);
    let evidence = check(trace(2.)).unwrap();
    assert_eq!((evidence.samples, evidence.ambiguous), (2, 1));
    assert_eq!(evidence.initial.values, [9., 2., 1.]);
    assert_eq!(evidence.initial.time, 0.5);
    assert_eq!(evidence.confirmation.absolute_change, 1.);
    assert!(evidence.change_decreased());
    assert!(!check(trace(8.)).unwrap().change_decreased());
    let mut missing = trace(1.);
    missing.times[1] = 0.49;
    let failure = check(missing)
        .unwrap_err()
        .downcast::<output_grid::GridFailure>()
        .unwrap();
    assert_eq!(failure.gaps[1].first, Some(0.5));
    assert!(failure.complete_pair.is_none());
    let mut nonfinite = trace(2.);
    nonfinite.data[0][1] = None;
    assert!(check(nonfinite).is_err());
}

#[test]
fn refinement_bounds_include_every_event_side_even_when_the_middle_row_is_extreme() {
    let event = |values: [f64; 3]| {
        let mut run = trace(0.);
        run.times.push(1.);
        run.data[0].truncate(2);
        run.data[0].extend(values.map(Some));
        run
    };
    let check = |last| {
        convergence::measure(
            &settings(),
            [1e-6, 1e-8, 1e-10],
            [event([9., 7., 8.]), event([1., 3., 2.]), last],
        )
    };
    let evidence = check(event([1., 0., 2.])).unwrap();
    assert_eq!(evidence.all_samples.initial_lower, 4.);
    assert_eq!(evidence.all_samples.confirmation_upper, 3.);
    assert_eq!(evidence.initial.absolute_change, 0.);
    assert_eq!(evidence.confirmation.absolute_change, 0.);
    let mut missing = event([0.; 3]);
    missing.data[0][3] = None;
    assert!(check(missing).is_err());
}

#[test]
fn timed_output_gap_keeps_the_independent_refinement_but_refuses_convergence() {
    let mut timed = trace(10.);
    timed.times = vec![0., 1.];
    timed.data[0] = vec![Some(0.), Some(0.)];
    let failure = convergence::measure(
        &settings(),
        [1e-6, 1e-8, 1e-10],
        [timed, trace(4.), trace(3.)],
    )
    .unwrap_err()
    .downcast::<output_grid::GridFailure>()
    .unwrap();
    assert_eq!(failure.gaps[0].first, Some(0.5));
    assert_eq!(failure.gaps[0].count, 1);
    let pair = failure.complete_pair.unwrap();
    assert_eq!(pair.samples, 2);
    assert_eq!(pair.absolute_change, 1.);
    assert_eq!(pair.time, 0.5);
}

#[test]
fn direct_tolerance_is_read_from_the_exact_class_in_a_nested_source_file() {
    let root = tempfile::tempdir().unwrap();
    let mut paths = MslPaths::current();
    paths.msl_dir = root.path().join("msl");
    let msl = paths.msl_dir.join("Modelica 4.1.0");
    fs::create_dir_all(&msl).unwrap();
    fs::write(msl.join("package.mo"), "package Modelica end Modelica;").unwrap();
    fs::write(
        msl.join("P.mo"),
        r#"within Modelica;
package P
  model A
    annotation(experiment(StopTime=2,
      Tolerance=1e-6));
  end A;
  model B
    annotation(experiment(StopTime=3), Documentation(info="Tolerance=1e-2"));
  end B;
  model C
    parameter Real tol=1e-4;
    annotation(experiment(Tolerance=tol));
  end C;
end P;"#,
    )
    .unwrap();
    let inspect = |name| Origin::inspect(&paths, name);
    assert_eq!(
        inspect("Modelica.P.A"),
        Origin::MslAnnotation {
            file: "Modelica/P.mo".into(),
            line: 5,
            tolerance: 1e-6,
        }
    );
    assert!(matches!(
        inspect("Modelica.P.B"),
        Origin::NoDirectTolerance { line: 7, .. }
    ));
    assert!(matches!(
        inspect("Modelica.P.C"),
        Origin::MslExpression { line: 12, .. }
    ));
    assert!(matches!(inspect("Modelica.P.D"), Origin::Unknown { .. }));
}

#[test]
fn route_by_evidence_separately_from_who_set_the_tolerance() {
    let target = Target {
        model_name: "Modelica.P.A".into(),
        tolerance: Some(1e-8),
        jacobian: None,
        integration: None,
        integration_after_timeout: None,
        compiler_workaround: None,
        initialization: None,
        negative_axis: None,
        legacy_instantiation_for: None,
        channel: "x".into(),
        investigation: Investigation::MslExperiment,
        reason: "Inspect x.".into(),
    };
    let direct = Origin::MslAnnotation {
        file: "P.mo".into(),
        line: 5,
        tolerance: 1e-6,
    };
    let default = Origin::NoDirectTolerance {
        file: "P.mo".into(),
        line: 8,
    };
    let result = SimModelResult {
        status: "success".into(),
        ..empty_omc_result()
    };
    let measured = |change| {
        convergence::measure(
            &settings(),
            [1e-6, 1e-8, 1e-10],
            [trace(5.), trace(2.), trace(change)],
        )
        .unwrap()
    };
    let shrinks = measured(1.);
    let route = |source, evidence| destination(Some(&target), source, &result, evidence);
    assert_eq!(route(&direct, Some(&shrinks)), Destination::MslExperiment);
    assert_eq!(route(&default, Some(&shrinks)), Destination::Unresolved);
    assert_eq!(route(&direct, None), Destination::Unresolved);
    assert_eq!(
        route(&direct, Some(&measured(20.))),
        Destination::Unresolved
    );
    let mut bad = SimModelResult {
        status: "error".into(),
        omc_diagnostics: Some("LOG_ASSERT | error | a failed".into()),
        ..empty_omc_result()
    };
    assert_eq!(
        destination(None, &default, &bad, None),
        Destination::Unresolved
    );
    bad.omc_diagnostics = Some("Error: Internal error - BackendDAE".into());
    assert_eq!(
        destination(None, &direct, &bad, None),
        Destination::OmcInternalError
    );
    let args = test_args();
    assert_eq!(
        commands(&args, "Modelica.P.A", &bad),
        [
            r#"simulate(Modelica.P.A, stopTime=1, outputFormat="csv", fileNamePrefix="Modelica.P.A")"#
        ]
    );
}

#[test]
fn invalid_output_report_keeps_frontend_and_solver_controls_separate() {
    use super::super::tolerance_policy::ComparisonReference;
    let target: Target = serde_json::from_value(serde_json::json!({
        "model_name": "Modelica.P.A",
        "legacy_instantiation_for": "no_time_advance",
        "integration": "gbode",
        "tolerance": 1e-9,
        "channel": "x",
        "investigation": "openmodelica",
        "reason": "OMC divided by x at time zero."
    }))
    .unwrap();
    let result = SimModelResult {
        status: "success".into(),
        omc_settings: Some(OmcSimSettings {
            method: Some("dassl".into()),
            simflags: Some(String::new()),
            ..settings()
        }),
        comparison_reference: Some(ComparisonReference {
            target: target.clone(),
            outcome: ReferenceTrace::Unavailable {
                reason: "test".into(),
                attempted_in: serde_json::json!(1),
            },
        }),
        ..empty_omc_result()
    };
    let commands = commands(&test_args(), &target.model_name, &result);
    assert_eq!(commands.len(), 8);
    assert!(!commands[0].contains("gbode"));
    assert!(commands[1].contains("-d=-newInst"));
    for (index, tolerance) in [(2, "1e-9"), (4, "1e-6")] {
        assert!(commands[index].contains(&format!("tolerance={tolerance}")));
        assert!(commands[index].contains("gbode"));
    }
    assert!(commands[5].contains("tolerance=1e-6"));
    assert!(commands[6].contains("tolerance=1e-9"));
    assert!(
        commands[5..]
            .iter()
            .all(|cmd| cmd.contains("_default") && !cmd.contains("gbode"))
    );
}

#[test]
fn jacobian_investigation_emits_a_same_tolerance_control_after_the_confirmation() {
    use super::super::reference_rerun::Jacobian;
    use super::super::tolerance_policy::ComparisonReference;
    let target = Target {
        model_name: "Modelica.P.A".into(),
        tolerance: None,
        jacobian: Some(Jacobian::InternalNumerical),
        integration: None,
        integration_after_timeout: None,
        compiler_workaround: None,
        initialization: None,
        negative_axis: None,
        legacy_instantiation_for: None,
        channel: "x".into(),
        investigation: Investigation::Openmodelica,
        reason: "DASSL stalls during the confirmation.".into(),
    };
    let result = SimModelResult {
        status: "success".into(),
        omc_settings: Some(OmcSimSettings {
            method: Some("dassl".into()),
            simflags: Some(String::new()),
            ..settings()
        }),
        comparison_reference: Some(ComparisonReference {
            target: target.clone(),
            outcome: ReferenceTrace::Timed,
        }),
        ..empty_omc_result()
    };
    let source = Origin::MslAnnotation {
        file: "Modelica/P.mo".into(),
        line: 1,
        tolerance: 1e-6,
    };
    assert_eq!(
        destination(Some(&target), &source, &result, None),
        Destination::OmcInvestigation
    );
    let study = commands(&test_args(), &target.model_name, &result);
    assert_eq!(study.len(), 3);
    assert!(!study[0].contains("jacobian"));
    assert!(study[1].contains("tolerance=1e-8"));
    assert!(study[1].contains("-jacobian=internalNumerical"));
    assert_eq!(
        study[1].replace(", simflags=\"-jacobian=internalNumerical\"", ""),
        study[2].replace("_default", "")
    );
}
