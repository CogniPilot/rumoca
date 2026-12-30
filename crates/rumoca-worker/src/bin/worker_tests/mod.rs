use super::*;
use rumoca_solver::fmi_me::MeSessionError;
use std::io::Cursor;

fn classified_simulation_error(error: SimError) -> WorkerModelResult {
    let mut row = WorkerModelResult::phase_failure(
        "Modelica.Test.Examples.Timeout".to_string(),
        "Success",
        "",
        None,
    );
    classify_sim_error(
        &mut row,
        error,
        51.99,
        BuildSimulationTimings {
            ir_solve_seconds: 1.66,
            backend_build_seconds: 2.55,
            ..BuildSimulationTimings::default()
        },
        4.23,
        WorkerErrorPhase::Simulation {
            sim_run_seconds: 46.31,
        },
    );
    row
}

#[test]
fn simulation_timeout_status_agrees_with_typed_failure_bucket() {
    let cases = [
        SimError::Timeout { seconds: 45.0 },
        SimError::from(MeSessionError::Timeout { seconds: 45.0 }),
        SimError::from(MeSessionError::Timeout { seconds: 45.0 })
            .at_stage(SimFailureStage::Integration),
    ];
    for error in cases {
        let row = classified_simulation_error(error);
        assert_eq!(row.sim_status.as_deref(), Some("sim_timeout"));
        assert_eq!(row.failure_bucket, Some(ModelFailureBucket::Timeout));
        assert_eq!(row.failure_phase, Some(WorkerProgressPhase::Sim));
        assert_eq!(
            row.owner_category,
            Some(ModelFailureBucket::Timeout.owner_category())
        );
        assert_eq!(row.sim_error.as_deref(), Some("timeout after 45.000s"));
        assert_eq!(row.sim_error_code, None);
        assert_eq!(row.ic_status.as_deref(), Some("ic_ok"));
        assert_eq!(row.sim_seconds, Some(51.99));
        assert_eq!(row.sim_build_seconds, Some(4.23));
        assert_eq!(row.ir_solve_seconds, Some(1.66));
        assert_eq!(row.sim_backend_build_seconds, Some(2.55));
        assert_eq!(row.sim_run_seconds, Some(46.31));
        assert_eq!(row.sim_wall_seconds, Some(51.99));
    }
}

#[test]
fn timeout_message_does_not_reclassify_a_typed_contract_failure() {
    let row = classified_simulation_error(
        MeSessionError::Contract {
            reason: "timeout after 45.000s".to_string(),
        }
        .into(),
    );
    assert_eq!(row.sim_error.as_deref(), Some("timeout after 45.000s"));
    assert_eq!(row.sim_status.as_deref(), Some("sim_solver_fail"));
    assert_eq!(
        row.failure_bucket,
        Some(ModelFailureBucket::RuntimeContract)
    );
    assert_eq!(row.failure_phase, Some(WorkerProgressPhase::Sim));
    assert_eq!(row.sim_error_code, Some("EX002".to_string()));
}

/// Compile and simulate `source` as the MSL worker does, returning the
/// recorded settings and the number of output points.
fn simulate_like_msl(name: &str, source: &str) -> (WorkerSimSettings, usize) {
    let mut session = Session::default();
    session
        .add_document(&format!("{name}.mo"), source)
        .expect("parse the grid model");
    let result = session
        .compile_model_dae_strict_reachable_uncached_with_recovery(name)
        .expect("compile the grid model");
    let settings = simulation_settings(&result);
    let opts = sim_options(&settings, MSL_SIM_OUTPUT_INTERVALS, 30.0);
    rumoca_sim::reset_step_counts();
    let sim = rumoca_sim::simulate_dae(result.dae.as_ref(), &opts).expect("simulate");
    let points = sim.times.len();
    (
        WorkerSimSettings::recorded(&opts, &sim, rumoca_sim::step_counts()),
        points,
    )
}

/// Output density is equal to OMC's by construction: an annotated model
/// divides its span by the `Interval` (1 / 0.01 = 100 intervals), an
/// unannotated one takes OMC's default 500, and N intervals give N + 1
/// points on a model without events.
#[test]
fn msl_output_points_follow_omcs_interval_rule() {
    let annotated = "model Annotated\n  Real x(start = 1, fixed = true);\nequation\n  der(x) = -x;\n  annotation(experiment(StopTime = 1, Interval = 0.01));\nend Annotated;\n";
    let unannotated = "model Unannotated\n  Real x(start = 1, fixed = true);\nequation\n  der(x) = -x;\n  annotation(experiment(StopTime = 0.7));\nend Unannotated;\n";
    for (name, source, omc_intervals) in [
        ("Annotated", annotated, 100),
        ("Unannotated", unannotated, 500),
    ] {
        let (settings, points) = simulate_like_msl(name, source);
        assert_eq!(settings.output_intervals, Some(omc_intervals), "{name}");
        assert_eq!(settings.output_points, omc_intervals + 1, "{name}");
        assert_eq!(points, omc_intervals + 1, "{name}");
        assert_ne!(settings.integrator, "not recorded", "{name}");
    }
}

/// `StopTime = 0` is a zero-length experiment at t = 0, as OMC runs it (MSL Inverse_sine).
#[test]
fn a_stop_time_equal_to_the_start_is_a_zero_length_experiment() {
    let source = "model ZeroLength\n  parameter Real y0 = 0.5;\n  Real x;\nequation\n  sin(x) = y0;\n  annotation(experiment(StopTime = 0));\nend ZeroLength;\n";
    let (settings, points) = simulate_like_msl("ZeroLength", source);
    assert_eq!((settings.output_points, points), (1, 1)); // one instant, at t = 0
}

fn compile_zero_sized_standalone_model() -> Box<DaeCompilationResult> {
    let mut session = Session::default();
    session
        .add_document(
            "EmptyBindings.mo",
            r#"
                model EmptyBindings
                  input Real u[0];
                  parameter Real p[0];
                  Real x(start = 1);
                equation
                  der(x) = -x;
                end EmptyBindings;
            "#,
        )
        .expect("parse zero-sized standalone model");
    session
        .compile_model_dae_strict_reachable_uncached_with_recovery("EmptyBindings")
        .expect("compile zero-sized standalone model")
}

pub(super) fn simulation_request(model_name: &str) -> ModelWorkerRequest {
    ModelWorkerRequest {
        protocol_version: MODEL_WORKER_PROTOCOL_VERSION,
        model_name: model_name.to_string(),
        run_simulation: true,
        selected_for_simulation: true,
        explicit_sim_target: false,
        root_example: model_name.starts_with("Modelica.") && model_name.contains(".Examples."),
        sim_timeout_secs: None,
        emit_json: false,
        nan_trace: false,
        emit_modelica: false,
        timing_only: false,
        source_root_path: PathBuf::new(),
        output_dir: PathBuf::new(),
    }
}

#[test]
fn command_reader_reports_parent_disconnect_after_delivering_commands() {
    let input = br#"{"command":"shutdown"}
"#;
    let (sender, receiver) = mpsc::channel();
    let exit = read_worker_commands(Cursor::new(input), &sender);
    assert_eq!(exit, CommandReaderExit::ParentDisconnected);
    assert!(matches!(
        receiver.recv().expect("command should be delivered"),
        Ok(ModelWorkerCommand::Shutdown)
    ));
}

#[test]
fn worker_simulates_zero_sized_inputs_and_fixed_parameters() {
    let result = compile_zero_sized_standalone_model();
    let (_, flat_input) = result
        .flat
        .variables
        .iter()
        .find(|(name, _)| name.as_str() == "u")
        .expect("Flat retains the zero-sized input declaration");
    assert_eq!(flat_input.dims, [0]);
    result.dae.inspect(|view| {
        let input = view
            .variables()
            .find(|(_, variable)| variable.name().as_str() == "u")
            .map(|(_, variable)| variable)
            .expect("DAE retains the zero-sized input declaration");
        assert_eq!(input.role(), VariableRole::Input);
        assert_eq!(input.scalar_count(), 0);
    });
    assert!(!result.has_unbound_fixed_parameters);
    assert!(should_simulate(
        &simulation_request("Modelica.Test.Examples.EmptyBindings"),
        &result
    ));
}

#[test]
fn command_reader_delivers_parse_errors() {
    let (sender, receiver) = mpsc::channel();
    let exit = read_worker_commands(Cursor::new(b"not-json\n"), &sender);
    assert_eq!(exit, CommandReaderExit::ParentDisconnected);
    assert!(
        receiver
            .recv()
            .expect("parse result should be delivered")
            .expect_err("invalid JSON should fail")
            .contains("failed to parse model worker command")
    );
}

#[test]
fn solve_stage_diagnostic_code_is_lifted_out_of_the_error_text() {
    let mut row = WorkerModelResult::phase_failure("Modelica.A".to_string(), "Success", "", None);
    row.ir_solve_error = Some("[ES010] structurally singular system".to_string());
    apply_solve_stage_diagnostic_code(&mut row);
    assert_eq!(row.ir_solve_error_code, Some("ES010".to_string()));

    row.ir_solve_error = Some("failed to write ir-solve.json: disk full".to_string());
    apply_solve_stage_diagnostic_code(&mut row);
    assert_eq!(row.ir_solve_error_code, None);
}

#[test]
fn simulation_request_timeout_is_raise_only() {
    let mut request = simulation_request("Modelica.Test.Examples.Timeout");
    assert_eq!(
        sim_timeout_secs(&request),
        rumoca_worker::MSL_SIM_TIMEOUT_SECS
    );

    request.sim_timeout_secs = Some(30.0);
    assert_eq!(sim_timeout_secs(&request), 30.0);

    request.sim_timeout_secs = Some(1.0);
    assert_eq!(
        sim_timeout_secs(&request),
        rumoca_worker::MSL_SIM_TIMEOUT_SECS
    );
}

#[test]
fn fallback_output_grid_is_invariant_under_time_scaling() {
    let settings = SimSettings {
        t_start: 0.0,
        t_end: 1.0,
        dt: None,
        rtol: None,
        atol: None,
        solver: "auto".to_string(),
    };
    let mut short = settings.clone();
    short.t_end = 1.0e-7;

    let ordinary_dt = sim_options(&settings, 100, 10.0)
        .dt
        .expect("ordinary output grid");
    let short_dt = sim_options(&short, 100, 10.0)
        .dt
        .expect("short output grid");

    assert!(((short_dt / ordinary_dt) - 1.0e-7).abs() <= 2.0 * f64::EPSILON * 1.0e-7);
    assert!((short_dt - 1.0e-9).abs() <= f64::EPSILON * 1.0e-9);
}

#[test]
fn explicit_experiment_interval_owns_the_output_grid() {
    let settings = SimSettings {
        t_start: 0.0,
        t_end: 1.0e-7,
        dt: Some(2.5e-10),
        rtol: None,
        atol: None,
        solver: "auto".to_string(),
    };

    let dt = sim_options(&settings, 100, 10.0)
        .dt
        .expect("annotated output grid");
    assert!((dt - 2.5e-10).abs() <= 4.0 * f64::EPSILON * 2.5e-10);
}

#[test]
fn default_absolute_tolerance_preserves_small_event_roots() {
    let settings = SimSettings {
        t_start: 0.0,
        t_end: 1.0,
        dt: None,
        rtol: None,
        atol: None,
        solver: "auto".to_string(),
    };

    assert_eq!(sim_options(&settings, 100, 10.0).atol, 1.0e-10);
}

/// A run the model ended with `terminate` is a success, and its row says how
/// it ended; a run that reached its stop time records nothing.
#[test]
fn a_successful_row_records_the_models_own_terminate() {
    let classified = |termination| {
        let mut row = WorkerModelResult::phase_failure(
            "Modelica.Test.Examples.Terminates".to_string(),
            "Success",
            "",
            None,
        );
        let result = SimResult {
            times: vec![0.0, 1.498],
            names: vec!["x".to_string()],
            data: vec![vec![0.0, 1.0]],
            n_states: 1,
            variable_meta: Vec::new(),
            termination,
            diagnostics: Vec::new(),
            matrix_outputs: Default::default(),
            work_counts: None,
        };
        classify_success(
            &mut row,
            &result,
            2.0,
            BuildSimulationTimings::default(),
            1.0,
            0.5,
            0.25,
        );
        row
    };
    let row = classified(Some(rumoca_solver::SimTermination {
        time: 1.498,
        message: "End condition reached".to_string(),
    }));
    assert_eq!(row.sim_status.as_deref(), Some("sim_ok"));
    assert_eq!(
        row.sim_termination,
        Some(rumoca_sim::sim_trace_compare::TraceTermination {
            time: 1.498,
            message: "End condition reached".to_string(),
        })
    );
    let row = classified(None);
    assert_eq!(row.sim_status.as_deref(), Some("sim_ok"));
    assert_eq!(row.sim_termination, None);
    assert!(
        !serde_json::to_string(&row)
            .expect("row")
            .contains("sim_termination")
    );
}
