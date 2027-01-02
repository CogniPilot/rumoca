#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
use super::*;

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn batch_metadata_and_simulation_reuse_compilation_and_invalidate_edits() {
    let _guard = session_test_guard();
    clear_source_root_cache().unwrap();
    let source = "model BatchCache parameter Real k=1; Real x(start=1,fixed=true); equation der(x)=-k*x; end BatchCache;";
    model_parameter_metadata(source, "BatchCache").unwrap();
    rumoca_compile::compile::reset_compile_phase_timing_stats();
    simulate_model(source, "BatchCache", 0.1, 0.05, "auto", "{}").unwrap();
    let warm = rumoca_compile::compile::compile_phase_timing_stats();
    assert_eq!(warm.instantiate.calls, 0);
    let changed = source.replace("-k*x", "-2*k*x");
    simulate_model(&changed, "BatchCache", 0.1, 0.05, "auto", "{}").unwrap();
    assert!(
        rumoca_compile::compile::compile_phase_timing_stats()
            .instantiate
            .calls
            > 0
    );
    clear_source_root_cache().unwrap();
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn batch_selected_trace_options_preserve_column_order_and_overrides() {
    let _guard = session_test_guard();
    clear_source_root_cache().unwrap();
    let source = "model SelectedTrace parameter Real k=1; Real x(start=0,fixed=true); output Real y; equation der(x)=k; y=2*x; end SelectedTrace;";
    let full = simulate_model(source, "SelectedTrace", 0.1, 0.05, "auto", r#"{"k":3}"#).unwrap();
    let selected = simulate_model_with_workspace_sources_selected(
        source,
        "SelectedTrace",
        "{}",
        r#"{"t_end":0.1,"dt":0.05,"solver":"auto","output_variables":["y","x"]}"#,
        r#"{"k":3}"#,
    )
    .unwrap();
    let full: Value = serde_json::from_str(&full).unwrap();
    let selected: Value = serde_json::from_str(&selected).unwrap();
    let columns = selected["payload"]["allData"].as_array().unwrap();
    let full_names = full["payload"]["names"].as_array().unwrap();
    let full_columns = full["payload"]["allData"].as_array().unwrap();
    assert_eq!(selected["payload"]["names"], serde_json::json!(["y", "x"]));
    assert_eq!(columns.len(), 3);
    assert_eq!(columns[0], full_columns[0]);
    for (column, name) in columns[1..].iter().zip(["y", "x"]) {
        let full_index = full_names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap();
        assert_eq!(*column, full_columns[full_index + 1]);
    }
    let x_end = columns[2]
        .as_array()
        .unwrap()
        .last()
        .unwrap()
        .as_f64()
        .unwrap();
    assert!((x_end - 0.3).abs() < 1e-7, "x(0.1) is {x_end}");
    clear_source_root_cache().unwrap();
}

/// A batch run takes authored tolerances; without them it takes the experiment
/// annotation's tolerance, else the default, exactly as `simulate_model` does.
#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn batch_options_carry_authored_tolerances() {
    let _guard = session_test_guard();
    clear_source_root_cache().unwrap();
    let annotated = "model Tolerated Real x(start=1,fixed=true); equation der(x)=-x; annotation(experiment(Tolerance=1e-3)); end Tolerated;";
    let plain = "model Plain Real x(start=1,fixed=true); equation der(x)=-x; end Plain;";
    let run = |source: &str, model: &str, options: &str| -> Value {
        serde_json::from_str(&simulate_model_with_options(source, model, options, "{}").unwrap())
            .unwrap()
    };
    let requested = |result: &Value, key: &str| {
        result["payload"]["simDetails"]["requested"][key]
            .as_f64()
            .unwrap()
    };
    let x_end = |result: &Value| {
        let data = result["payload"]["allData"].as_array().unwrap();
        data[1]
            .as_array()
            .unwrap()
            .last()
            .unwrap()
            .as_f64()
            .unwrap()
    };
    let base = r#""t_end":1,"dt":0.1,"solver":"rk-like""#;

    let authored = run(
        annotated,
        "Tolerated",
        &format!(r#"{{{base},"atol":1e-9,"rtol":1e-9}}"#),
    );
    let annotation = run(annotated, "Tolerated", &format!("{{{base}}}"));
    assert_eq!(requested(&authored, "atol"), 1e-9);
    assert_eq!(requested(&authored, "rtol"), 1e-9);
    assert_eq!(requested(&annotation, "atol"), 1e-3);
    assert_eq!(requested(&annotation, "rtol"), 1e-3);
    let exact = (-1.0_f64).exp();
    let (fine, coarse) = (
        (x_end(&authored) - exact).abs(),
        (x_end(&annotation) - exact).abs(),
    );
    assert!(
        fine < 1e-6 && fine < coarse,
        "x(1) error {fine} at 1e-9, {coarse} at 1e-3"
    );

    // Without tolerances the run is the one `simulate_model` gives.
    let unchanged: Value = serde_json::from_str(
        &simulate_model(annotated, "Tolerated", 1.0, 0.1, "rk-like", "{}").unwrap(),
    )
    .unwrap();
    assert_eq!(
        annotation["payload"]["allData"],
        unchanged["payload"]["allData"]
    );
    let defaults = rumoca_sim::SimOptions::default();
    let fallback = run(plain, "Plain", &format!("{{{base}}}"));
    assert_eq!(requested(&fallback, "atol"), defaults.atol);
    assert_eq!(requested(&fallback, "rtol"), defaults.rtol);

    for (options, name) in [
        (r#"{"atol":0}"#, "atol"),
        (r#"{"atol":-1e-9}"#, "atol"),
        (r#"{"rtol":0}"#, "rtol"),
        (r#"{"rtol":-1}"#, "rtol"),
    ] {
        let error = simulate_model_with_options(plain, "Plain", options, "{}").unwrap_err();
        assert_eq!(
            error.message(),
            format!("simulation {name} must be finite and positive"),
            "{options}"
        );
    }
    for options in [r#"{"atol":"1e-9"}"#, r#"{"rtol":null,"tolerance":1e-9}"#] {
        let error = simulate_model_with_options(plain, "Plain", options, "{}").unwrap_err();
        assert!(
            error.message().starts_with("simulation options JSON error"),
            "{options}: {}",
            error.message()
        );
    }
    clear_source_root_cache().unwrap();
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn interactive_scenario_parameters_match_the_authored_curve_and_reset() {
    let _guard = session_test_guard();
    clear_source_root_cache().unwrap();
    let source = include_str!("../../../../examples/models/SympyDecay.mo");
    for policy in ["auto", "interpreter"] {
        for gain in [0.5_f64, 3.0] {
            let options = serde_json::json!({"dt":0.05,"solver":"rk-like",
                "atol":1e-10,"rtol":1e-10,"execution_policy":policy,
                "parameters":{"k":gain}})
            .to_string();
            let mut session = crate::WasmSimulationSession::with_interactive_configuration(
                source,
                "SympyDecay",
                &options,
            )
            .unwrap();
            check_decay_steps_and_reset(&mut session, gain, policy);
        }
    }
    let error = crate::WasmSimulationSession::with_interactive_configuration(
        source,
        "SympyDecay",
        r#"{"parameters":{"missing":3}}"#,
    )
    .err()
    .expect("canonical parameter owner rejects an unknown name");
    assert!(error.message().contains("missing"), "{error}");
    clear_source_root_cache().unwrap();
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn check_decay_steps_and_reset(
    session: &mut crate::WasmSimulationSession,
    gain: f64,
    policy: &str,
) {
    for _ in 0..2 {
        assert_eq!(session.time(), 0.0);
        assert_eq!(session.get("x").unwrap(), Some(1.0));
        for time in [0.05, 0.1] {
            session.advance_to(time).unwrap();
            let actual = session.get("x").unwrap().unwrap();
            assert!(
                (actual - (-gain * time).exp()).abs() < 1e-7,
                "{policy}: k={gain}, x({time})={actual}"
            );
        }
        session.reset().unwrap();
    }
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn interactive_session_reset_at_preserves_modelica_time_and_invalid_reset_state() {
    let _guard = session_test_guard();
    clear_source_root_cache().unwrap();
    let baseline = "model Timed parameter Real gain=1; Real x; output Real clock; initial equation x=time; equation der(x)=gain*time; clock=time; end Timed;";
    for policy in ["auto", "interpreter"] {
        for gain in [1.0, 2.0] {
            let source = baseline.replace("gain=1", &format!("gain={gain}"));
            let options =
                serde_json::json!({"dt":0.01,"solver":"rk-like","atol":1e-10,"rtol":1e-10,
                "execution_policy":policy})
                .to_string();
            let mut session = crate::WasmSimulationSession::with_interactive_configuration(
                &source, "Timed", &options,
            )
            .unwrap();
            check_absolute_resets(&mut session, gain);
            let before = session.state_json().unwrap();
            for invalid in [-1.0, f64::NAN, f64::INFINITY, f64::NEG_INFINITY] {
                let error = session.reset_at(invalid).unwrap_err();
                assert!(error.message().starts_with("[EX012]"), "{error}");
                assert_eq!(session.state_json().unwrap(), before);
            }
            session.reset().unwrap();
            assert_eq!(session.time(), 0.0);
            assert_eq!(session.get("x").unwrap(), Some(0.0));
            assert_eq!(session.get("clock").unwrap(), Some(0.0));
        }
    }
    clear_source_root_cache().unwrap();
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn check_absolute_resets(session: &mut crate::WasmSimulationSession, gain: f64) {
    for start in [0.0, 7.0, 7000.125] {
        session.reset_at(start).unwrap();
        assert_eq!(session.time(), start);
        assert_eq!(session.get("clock").unwrap(), Some(start));
        assert_eq!(session.get("x").unwrap(), Some(start));
        let elapsed = 0.125;
        session.advance_to(start + elapsed).unwrap();
        let expected = start + gain * (start * elapsed + 0.5 * elapsed * elapsed);
        let actual = session.get("x").unwrap().unwrap();
        assert!((actual - expected).abs() < 1e-8 * expected.abs().max(1.0));
        assert_eq!(session.get("clock").unwrap(), Some(start + elapsed));
    }
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn structured_interactive_options_match_legacy_and_interpreter_trace() {
    let _guard = session_test_guard();
    clear_source_root_cache().unwrap();
    let source = "model Driven input Real u(start=99); Real x; initial equation x=u; equation der(x)=u; end Driven;";
    let mut legacy = crate::WasmSimulationSession::with_interactive_options(
        source,
        "Driven",
        0.01,
        "rk-like",
        1e-10,
        1e-8,
        r#"[["u",2.0]]"#,
    )
    .unwrap();
    for policy in ["auto", "interpreter"] {
        legacy.reset().unwrap();
        let options = serde_json::json!({"dt":0.01,"solver":"rk-like","atol":1e-10,"rtol":1e-8,
            "initial_inputs":[["u",2.0]],"execution_policy":policy})
        .to_string();
        let mut configured = crate::WasmSimulationSession::with_interactive_configuration(
            source, "Driven", &options,
        )
        .unwrap();
        assert_eq!(configured.get("x").unwrap(), Some(2.0));
        for step in 1..=18 {
            let input = if step <= 9 {
                r#"[["u",0.3]]"#
            } else {
                r#"[["u",-0.2]]"#
            };
            legacy.set_inputs(input).unwrap();
            configured.set_inputs(input).unwrap();
            let time = f64::from(step) / 90.0;
            legacy.advance_to(time).unwrap();
            configured.advance_to(time).unwrap();
            assert_eq!(
                configured.state_json().unwrap(),
                legacy.state_json().unwrap()
            );
        }
        let prior = configured.state_json().unwrap();
        assert!(configured.set_inputs(r#"[["u",3],["missing",4]]"#).is_err());
        assert_eq!(configured.state_json().unwrap(), prior);
        configured.reset().unwrap();
        assert_eq!(configured.get("x").unwrap(), Some(2.0));
        let edited = source.replace("der(x)=u", "der(x)=2*u");
        let mut changed = crate::WasmSimulationSession::with_interactive_configuration(
            &edited, "Driven", &options,
        )
        .unwrap();
        changed.advance_to(0.25).unwrap();
        assert!((changed.get("x").unwrap().unwrap() - 3.0).abs() < 1e-8);
    }
    clear_source_root_cache().unwrap();
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn interactive_session_applies_initial_inputs_before_initialization() {
    let _guard = session_test_guard();
    clear_source_root_cache().unwrap();
    let source = "model Driven input Real u(start=99); Real x; initial equation x=u; equation der(x)=u; end Driven;";
    let mut session = crate::WasmSimulationSession::with_interactive_options(
        source,
        "Driven",
        0.01,
        "dopri5",
        1e-10,
        1e-10,
        r#"[["u",2.0]]"#,
    )
    .expect("the host supplies the input before the initial equation reads it");
    assert!((session.get("x").unwrap().unwrap() - 2.0).abs() < 1e-8);
    session.step(0.25).unwrap();
    assert!((session.get("x").unwrap().unwrap() - 2.5).abs() < 1e-7);
    assert!(
        session
            .set_inputs(r#"[["u",9.0],["missing",3.0]]"#)
            .is_err()
    );
    assert_eq!(session.get("u").unwrap(), Some(2.0));
    session.set_inputs(r#"[["u",5.0]]"#).unwrap();
    assert_eq!(session.get("u").unwrap(), Some(5.0));
    session.reset().unwrap();
    assert_eq!(session.get("u").unwrap(), Some(2.0));
    assert!((session.get("x").unwrap().unwrap() - 2.0).abs() < 1e-8);
    clear_source_root_cache().unwrap();
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_simulate_model_wrapper_returns_time_series_payload() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model Decay
      Real x(start=1, fixed=true);
    equation
      der(x) = -x;
    end Decay;
    "#;

    let json = simulate_model(source, "Decay", 0.2, 0.1, "auto", "{}")
        .expect("simulate_model wrapper should return simulation output");
    let simulation: serde_json::Value =
        serde_json::from_str(&json).expect("simulation payload should be valid JSON");
    let payload = simulation
        .get("payload")
        .expect("simulation output should include nested payload");
    let names = payload
        .get("names")
        .and_then(serde_json::Value::as_array)
        .expect("simulation payload should include names");
    let all_data = payload
        .get("allData")
        .and_then(serde_json::Value::as_array)
        .expect("simulation payload should include allData columns");
    let times = all_data
        .first()
        .and_then(serde_json::Value::as_array)
        .expect("simulation payload should include time samples in allData[0]");
    let data = &all_data[1..];

    assert!(
        !times.is_empty(),
        "expected simulation payload to include sampled times"
    );
    assert!(
        names.iter().any(|value| value.as_str() == Some("x")),
        "expected simulation payload to include state name `x`: {simulation:?}"
    );
    assert_eq!(
        data.len(),
        names.len(),
        "expected one data column per variable after the time column"
    );
    assert!(
        data.iter().all(|series| {
            series
                .as_array()
                .is_some_and(|samples| samples.len() == times.len())
        }),
        "expected each data series to align with the sampled times"
    );
    assert_eq!(
        payload.get("nStates").and_then(serde_json::Value::as_u64),
        Some(1)
    );

    clear_source_root_cache().expect("clear source-root cache");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_prepare_gpu_simulation_exposes_native_kernel_schedules() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model GpuExplicitMap
      Real x[3](each start = 1.0, each fixed = true);
    equation
      for i in 1:3 loop
        der(x[i]) = -x[i];
      end for;
    end GpuExplicitMap;
    "#;

    let json = prepare_gpu_simulation(source, "GpuExplicitMap")
        .expect("prepare_gpu_simulation should render wgsl-ode payload");
    let payload: serde_json::Value =
        serde_json::from_str(&json).expect("GPU preparation payload should be valid JSON");
    let wgsl = checked_schedule_source(&payload);
    let derivative_kernels = payload
        .pointer("/layout/kernels")
        .and_then(serde_json::Value::as_array)
        .expect("GPU layout should include derivative RHS kernel schedule");
    let derivative_native_families = payload
        .pointer("/layout/native_families")
        .and_then(serde_json::Value::as_array)
        .expect("GPU layout should include derivative RHS native family metadata");
    assert!(
        wgsl.contains("fn derivative_rhs_map0"),
        "GPU payload should preserve the derivative Map family: {payload:?}"
    );
    assert_eq!(
        payload.get("n_states").and_then(serde_json::Value::as_u64),
        Some(3)
    );
    assert_eq!(
        payload
            .pointer("/state_names/0")
            .and_then(serde_json::Value::as_str),
        Some("x[1]")
    );
    assert!(
        payload.pointer("/layout/bindings").is_none(),
        "GPU layout should not carry per-scalar name bindings: {payload:?}"
    );
    assert!(
        payload.pointer("/layout/kernel_prefix").is_none(),
        "GPU layout should not expose stale kernel_prefix metadata: {payload:?}"
    );
    assert_gpu_entry_prefixes(
        &payload,
        "/layout",
        &["derivative_rhs_map", "derivative_rhs_stencil"],
        "derivative_rhs_chunk",
        "derivative RHS",
    );
    assert_eq!(
        payload.pointer("/layout/chunks"),
        Some(&serde_json::Value::from(0))
    );
    assert!(payload.pointer("/layout/implicit_rhs").is_none());
    assert!(
        has_native_map_kernel(derivative_kernels, "derivative_rhs_map", 0, 1),
        "GPU layout should schedule native derivative RHS kernels with output offsets: {payload:?}"
    );
    assert_gpu_kernel_entry_kinds(
        derivative_kernels,
        "derivative_rhs",
        GpuKernelOutputKind::Native,
    );
    assert!(
        has_native_map_family(derivative_native_families, 0, 1, 3),
        "GPU layout should expose derivative family shape and output offset metadata: {payload:?}"
    );

    clear_source_root_cache().expect("clear source-root cache");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_prepare_gpu_simulation_rejects_algebraic_projection() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model GpuImplicit
      Real x(start = 1.0, fixed = true);
      Real a;
    equation
      der(x) = a;
      a * a = x;
    end GpuImplicit;
    "#;

    let error = prepare_gpu_simulation(source, "GpuImplicit")
        .expect_err("wgsl-ode must reject algebraic projection");
    assert!(
        error
            .to_string()
            .contains("unsupported-feature:residual_equations"),
        "unexpected algebraic-projection refusal: {error}"
    );

    clear_source_root_cache().expect("clear source-root cache");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_prepare_gpu_simulation_rejects_events() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model GpuEvent
      Real x(start = 1.0, fixed = true);
    equation
      der(x) = -x;
      when x < 0.5 then
        reinit(x, 1.0);
      end when;
    end GpuEvent;
    "#;

    let error = prepare_gpu_simulation(source, "GpuEvent")
        .expect_err("wgsl-ode must reject eventful models");
    assert!(
        error.to_string().contains("unsupported-feature:events"),
        "unexpected event refusal: {error}"
    );

    clear_source_root_cache().expect("clear source-root cache");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_prepare_gpu_simulation_separates_output_and_fixed_step_intervals() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model GpuFixedStep
      Real x(start = 1.0, fixed = true);
    equation
      der(x) = -x;
      annotation(__rumoca(Solver(FixedStep = 0.0125)), experiment(StopTime = 1.0, Interval = 0.1, Solver = "rk-like"));
    end GpuFixedStep;
    "#;

    let json = prepare_gpu_simulation(source, "GpuFixedStep")
        .expect("prepare_gpu_simulation should render wgsl-ode payload");
    let payload: serde_json::Value =
        serde_json::from_str(&json).expect("GPU preparation payload should be valid JSON");

    assert_eq!(payload["dt"].as_f64(), Some(0.1));
    assert_eq!(payload["internal_dt"].as_f64(), Some(0.0125));

    clear_source_root_cache().expect("clear source-root cache");
}

/// MLS §8.6: The initialization problem contains all initial equations and solves the
/// variables they determine before integration starts. Structured (for-loop) initial
/// equations that directly determine array states are planned through the reduced
/// initialization projection, so their solved values appear in the exported y0.
#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_prepare_gpu_simulation_solves_structured_initial_equations() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model GpuWaveInitial
      parameter Integer N = 5;
      parameter Real L = 1.0;
      parameter Real dx = L / (N - 1);
      Real u[N, N];
      Real w[N, N];
    initial equation
      for i in 1:N loop
        for j in 1:N loop
          u[i, j] = exp(-200.0 * (((i - 1) * dx - 0.5 * L) ^ 2
                                + ((j - 1) * dx - 0.5 * L) ^ 2));
          w[i, j] = 0.0;
        end for;
      end for;
    equation
      for i in 1:N loop
        for j in 1:N loop
          der(u[i, j]) = w[i, j];
          der(w[i, j]) = 0.0;
        end for;
      end for;
    end GpuWaveInitial;
    "#;

    let json = prepare_gpu_simulation(source, "GpuWaveInitial")
        .expect("structured initialization rows that determine array states must be solved");
    let payload: serde_json::Value =
        serde_json::from_str(&json).expect("GPU preparation payload should be valid JSON");

    assert_eq!(
        payload.get("n_states").and_then(serde_json::Value::as_u64),
        Some(50),
        "the 5x5 u and w arrays contribute 50 states: {payload:?}"
    );
    let y0 = payload
        .get("y0")
        .and_then(serde_json::Value::as_array)
        .expect("GPU prep should expose the solved initial state vector");
    assert_eq!(y0.len(), 50, "y0 must cover every array state: {payload:?}");

    // state order is u[1,1]..u[5,5] (indices 0..25) then w[1,1]..w[5,5] (25..50).
    // The Gaussian center u[3,3] sits at index 12; exp(0) = 1.0 there.
    let u_center = y0[12]
        .as_f64()
        .expect("u[3,3] initial value should be numeric");
    assert!(
        (u_center - 1.0).abs() < 1e-9,
        "the structured initial equation must solve u[3,3] = exp(0) = 1.0, got {u_center}"
    );
    // The far corner u[1,1] evaluates the Gaussian tail exp(-100), a tiny positive value.
    let u_corner = y0[0]
        .as_f64()
        .expect("u[1,1] initial value should be numeric");
    assert!(
        u_corner > 0.0 && u_corner < 1e-40,
        "u[1,1] must solve the Gaussian tail exp(-100), got {u_corner}"
    );
    // Every w[i, j] initial equation sets the velocity field to zero.
    for (offset, value) in y0[25..50].iter().enumerate() {
        let w = value.as_f64().expect("w initial value should be numeric");
        assert_eq!(
            w,
            0.0,
            "the structured initial equation must solve w to zero at index {}, got {w}",
            25 + offset
        );
    }

    clear_source_root_cache().expect("clear source-root cache");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_prepare_gpu_simulation_exposes_input_slots() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model GpuInputCommand
      parameter Real u0 = 2.0;
      input Real u_cmd(start = u0);
      Real x(start = u0, fixed = true);
    equation
      der(x) = u_cmd - x;
    end GpuInputCommand;
    "#;

    let json = prepare_gpu_simulation(source, "GpuInputCommand")
        .expect("prepare_gpu_simulation should expose named input slots");
    let payload: serde_json::Value =
        serde_json::from_str(&json).expect("GPU preparation payload should be valid JSON");
    assert_eq!(
        payload
            .get("input_names")
            .and_then(serde_json::Value::as_array)
            .and_then(|names| names.first())
            .and_then(serde_json::Value::as_str),
        Some("u_cmd")
    );
    let input_index = payload
        .pointer("/var_layout/bindings/u_cmd/P/index")
        .and_then(serde_json::Value::as_u64)
        .expect("GPU prep should expose input P-slot index") as usize;
    assert_eq!(
        payload
            .get("p0")
            .and_then(serde_json::Value::as_array)
            .and_then(|values| values.get(input_index))
            .and_then(serde_json::Value::as_f64),
        Some(2.0)
    );

    clear_source_root_cache().expect("clear source-root cache");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_update_gpu_parameters_refreshes_parameter_bound_arrays() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model GpuParameterMask
      parameter Real a = 2.0;
      parameter Real mask[2] = {a * i for i in 1:2};
      Real x(start = 1.0, fixed = true);
    equation
      der(x) = -mask[2] * x;
    end GpuParameterMask;
    "#;

    let json = prepare_gpu_simulation(source, "GpuParameterMask")
        .expect("prepare_gpu_simulation should cache the prepared GPU model");
    let payload: serde_json::Value =
        serde_json::from_str(&json).expect("GPU preparation payload should be valid JSON");
    let layout: rumoca_ir_solve::VarLayout = serde_json::from_value(payload["var_layout"].clone())
        .expect("GPU preparation payload carries a Solve variable layout");
    let Some(rumoca_ir_solve::ScalarSlot::P {
        index: mask_index, ..
    }) = layout.binding("mask[2]")
    else {
        panic!("parameter-bound array member should be a P slot");
    };
    assert_eq!(
        payload
            .get("p0")
            .and_then(serde_json::Value::as_array)
            .and_then(|values| values.get(mask_index))
            .and_then(serde_json::Value::as_f64),
        Some(4.0)
    );

    let updated_json = update_gpu_parameters(source, "GpuParameterMask", r#"{"a":3.0}"#)
        .expect("parameter update should refresh derived parameter arrays");
    let updated: serde_json::Value =
        serde_json::from_str(&updated_json).expect("parameter update payload should be JSON");
    assert_eq!(
        updated
            .get("p0")
            .and_then(serde_json::Value::as_array)
            .and_then(|values| values.get(mask_index))
            .and_then(serde_json::Value::as_f64),
        Some(6.0)
    );

    clear_source_root_cache().expect("clear source-root cache");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_prepare_gpu_simulation_exposes_scalar_chunk_output_indices() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model GpuScalarChunk
      Real x(start = 1.0, fixed = true);
    equation
      der(x) = -x;
    end GpuScalarChunk;
    "#;

    let json = prepare_gpu_simulation(source, "GpuScalarChunk")
        .expect("prepare_gpu_simulation should render scalar chunk payload");
    let payload: serde_json::Value =
        serde_json::from_str(&json).expect("GPU preparation payload should be valid JSON");
    assert!(checked_schedule_source(&payload).contains("fn derivative_rhs_chunk0"));
    let derivative_kernels = payload
        .pointer("/layout/kernels")
        .and_then(serde_json::Value::as_array)
        .expect("GPU layout should include derivative RHS kernel schedule");
    assert!(
        payload.pointer("/layout/kernel_prefix").is_none(),
        "GPU layout should not expose stale kernel_prefix metadata: {payload:?}"
    );
    assert_gpu_entry_prefixes(
        &payload,
        "/layout",
        &["derivative_rhs_map", "derivative_rhs_stencil"],
        "derivative_rhs_chunk",
        "derivative RHS",
    );
    assert!(
        has_scalar_chunk_output_indices(derivative_kernels, "derivative_rhs_chunk", &[0]),
        "GPU layout should expose derivative scalar chunk output slots: {payload:?}"
    );
    assert_gpu_kernel_entry_kinds(
        derivative_kernels,
        "derivative_rhs",
        GpuKernelOutputKind::ScalarChunk,
    );

    clear_source_root_cache().expect("clear source-root cache");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn checked_schedule_source(payload: &serde_json::Value) -> &str {
    let wgsl = payload
        .get("wgsl")
        .and_then(serde_json::Value::as_str)
        .expect("GPU payload should include WGSL source");
    for name in ["workgroup_size", "chunk_size"] {
        let size = payload["layout"][name]
            .as_u64()
            .unwrap_or_else(|| panic!("GPU layout should expose {name}"));
        assert!(
            has_unique_schedule_setting(wgsl, name, size),
            "expected exactly one WGSL inventory entry for {name}={size}"
        );
    }
    wgsl
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn has_unique_schedule_setting(wgsl: &str, name: &str, size: u64) -> bool {
    let prefix = format!("// {name}=");
    let expected = format!("{prefix}{size}");
    wgsl.matches(&prefix).count() == 1 && wgsl.lines().any(|line| line.trim() == expected)
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn wgsl_schedule_inventory_requires_exact_unique_values() {
    let matches = |source| has_unique_schedule_setting(source, "chunk_size", 6);
    assert!(matches("// workgroup_size=64\n// chunk_size=6\n"));
    assert!(!matches("// chunk_size=64"));
    assert!(!matches("// chunk_size=6\n// chunk_size=7"));
    assert!(!matches("// chunk_size=6\n// chunk_size=6"));
    assert!(!matches("// workgroup_size=6"));
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[derive(Clone, Copy)]
enum GpuKernelOutputKind {
    Native,
    ScalarChunk,
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn assert_gpu_entry_prefixes(
    payload: &serde_json::Value,
    layout_pointer: &str,
    native: &[&str],
    scalar: &str,
    block_name: &str,
) {
    let prefixes = payload
        .pointer(&format!("{layout_pointer}/entry_prefixes"))
        .unwrap_or_else(|| panic!("GPU layout should expose {block_name} entry_prefixes"));
    let expected_native = native
        .iter()
        .map(|prefix| serde_json::Value::from(*prefix))
        .collect::<Vec<_>>();
    assert_eq!(
        prefixes.get("native").and_then(serde_json::Value::as_array),
        Some(&expected_native),
        "GPU layout should expose {block_name} native entry prefixes: {payload:?}"
    );
    assert_eq!(
        prefixes.get("scalar").and_then(serde_json::Value::as_str),
        Some(scalar),
        "GPU layout should expose {block_name} scalar entry prefix: {payload:?}"
    );
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn assert_gpu_kernel_entry_kinds(
    kernels: &[serde_json::Value],
    entry_prefix: &str,
    output_kind: GpuKernelOutputKind,
) {
    for kernel in kernels {
        let entry = kernel
            .get("entry")
            .and_then(serde_json::Value::as_str)
            .unwrap_or_else(|| panic!("GPU kernel should expose an entry: {kernel:?}"));
        match output_kind {
            GpuKernelOutputKind::Native => {
                assert!(
                    entry.starts_with(&format!("{entry_prefix}_map"))
                        || entry.starts_with(&format!("{entry_prefix}_stencil")),
                    "GPU native kernel entry should be map/stencil, got {entry}"
                );
                assert!(
                    kernel.get("output_map").is_some(),
                    "GPU native kernel {entry} should expose tensor output_map metadata"
                );
                assert!(
                    kernel.get("start_slot").is_none(),
                    "GPU native kernel {entry} should not expose scalar start_slot metadata"
                );
                assert!(
                    kernel.get("output_indices").is_none(),
                    "GPU native kernel {entry} should not expose scalar output_indices metadata"
                );
            }
            GpuKernelOutputKind::ScalarChunk => {
                assert!(
                    entry.starts_with(&format!("{entry_prefix}_chunk")),
                    "GPU scalar kernel entry should be chunk, got {entry}"
                );
                assert!(
                    kernel.get("output_map").is_none(),
                    "GPU scalar kernel {entry} should not expose tensor output_map metadata"
                );
                assert!(
                    kernel.get("start_slot").is_some(),
                    "GPU scalar kernel {entry} should expose scalar start_slot metadata"
                );
                assert!(
                    kernel.get("output_indices").is_some(),
                    "GPU scalar kernel {entry} should expose scalar output_indices metadata"
                );
            }
        }
    }
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn has_native_map_kernel(
    kernels: &[serde_json::Value],
    entry_prefix: &str,
    offset: u64,
    stride: i64,
) -> bool {
    kernels.iter().any(|kernel| {
        kernel
            .get("entry")
            .and_then(serde_json::Value::as_str)
            .is_some_and(|entry| entry.starts_with(entry_prefix))
            && kernel
                .pointer("/output_map/start")
                .and_then(serde_json::Value::as_u64)
                == Some(offset)
            && has_dense_output_stride(kernel, stride)
    })
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn has_scalar_chunk_output_indices(
    kernels: &[serde_json::Value],
    entry_prefix: &str,
    output_indices: &[u64],
) -> bool {
    kernels.iter().any(|kernel| {
        kernel
            .get("entry")
            .and_then(serde_json::Value::as_str)
            .is_some_and(|entry| entry.starts_with(entry_prefix))
            && kernel
                .get("output_indices")
                .and_then(serde_json::Value::as_array)
                .is_some_and(|slots| {
                    slots
                        .iter()
                        .map(serde_json::Value::as_u64)
                        .eq(output_indices.iter().copied().map(Some))
                })
    })
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn has_native_map_family(
    families: &[serde_json::Value],
    output_start: u64,
    output_stride: i64,
    first_domain_dim: u64,
) -> bool {
    families.iter().any(|family| {
        family.get("kind").and_then(serde_json::Value::as_str) == Some("map")
            && family
                .pointer("/output_map/start")
                .and_then(serde_json::Value::as_u64)
                == Some(output_start)
            && has_dense_output_stride(family, output_stride)
            && family
                .pointer("/domain_shape/0")
                .and_then(serde_json::Value::as_u64)
                == Some(first_domain_dim)
    })
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
fn has_dense_output_stride(value: &serde_json::Value, stride: i64) -> bool {
    value
        .pointer("/output_map/strides")
        .and_then(serde_json::Value::as_array)
        .is_some_and(|strides| {
            matches!(
                strides.as_slice(),
                [term]
                    if term.get("dimension").and_then(serde_json::Value::as_u64) == Some(0)
                        && term.get("stride").and_then(serde_json::Value::as_i64) == Some(stride)
            )
        })
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_simulate_model_wrapper_surfaces_velocity_series_for_reinit_model() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model BallWasmSmoke
      Real x(start = 1.0, fixed = true);
      Real v(start = 0.0, fixed = true);
    equation
      der(x) = v;
      der(v) = -9.81;
      when time >= 0.5 then
        reinit(v, 2.0);
      end when;
    end BallWasmSmoke;
    "#;

    let json = simulate_model(source, "BallWasmSmoke", 1.5, 0.01, "auto", "{}")
        .expect("simulate_model wrapper should handle time-event reinit state export");
    let simulation: serde_json::Value =
        serde_json::from_str(&json).expect("simulation payload should be valid JSON");
    let payload = simulation
        .get("payload")
        .expect("simulation output should include nested payload");
    let names = payload["names"]
        .as_array()
        .expect("simulation payload should include names");
    let all_data = payload["allData"]
        .as_array()
        .expect("simulation payload should include allData columns");
    let times = all_data[0]
        .as_array()
        .expect("simulation payload should include time samples");
    let name_index = |name: &str| {
        names
            .iter()
            .position(|value| value.as_str() == Some(name))
            .expect("expected named simulation series")
    };
    let x_idx = name_index("x");
    let v_idx = name_index("v");
    let x: Vec<f64> = all_data[x_idx + 1]
        .as_array()
        .expect("x series should be present")
        .iter()
        .map(|value| value.as_f64().expect("x samples must be numeric"))
        .collect();
    let v: Vec<f64> = all_data[v_idx + 1]
        .as_array()
        .expect("v series should be present")
        .iter()
        .map(|value| value.as_f64().expect("v samples must be numeric"))
        .collect();

    assert!(
        times.len() >= 20,
        "expected at least 20 samples for time-event reinit smoke, got {}",
        times.len()
    );
    assert_eq!(
        payload.get("nStates").and_then(serde_json::Value::as_u64),
        Some(2)
    );
    assert!(
        x.iter()
            .copied()
            .zip(x.iter().copied().skip(1))
            .any(|(prev, next)| next < prev),
        "expected x to decrease under gravity, got x={x:?}"
    );
    assert!(
        v.iter().copied().any(|value| value < -0.5),
        "expected nonzero downward speed, got v={v:?}"
    );
    let first_downward = v
        .iter()
        .position(|value| *value < -0.5)
        .expect("expected downward velocity before bounce");
    assert!(
        v.iter().skip(first_downward).any(|value| *value > 0.5),
        "expected time-event reinit to reset velocity upward, got v={v:?}"
    );

    clear_source_root_cache().expect("clear source-root cache");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_simulate_model_wrapper_advances_after_relation_root_crossing() {
    let _guard = session_test_guard();
    clear_source_root_cache().expect("clear source-root cache");

    let source = r#"
    model RootCrossWasmSmoke
      Real x(start = 0.0);
      Real s(start = 0.0);
      Real y;
    equation
      der(x) = 1.0;
      der(s) = if x < 0.53 then 0.0 else 1.0;
      y = if x < 0.53 then 0.0 else 1.0;
    end RootCrossWasmSmoke;
    "#;

    let json = simulate_model(source, "RootCrossWasmSmoke", 1.0, 0.05, "auto", "{}")
        .expect("simulate_model wrapper should advance after relation root crossing");
    let simulation: serde_json::Value =
        serde_json::from_str(&json).expect("simulation payload should be valid JSON");
    let payload = simulation
        .get("payload")
        .expect("simulation output should include nested payload");
    let names = payload["names"]
        .as_array()
        .expect("simulation payload should include names");
    let all_data = payload["allData"]
        .as_array()
        .expect("simulation payload should include allData columns");
    let name_index = |name: &str| {
        names
            .iter()
            .position(|value| value.as_str() == Some(name))
            .expect("expected named simulation series")
    };
    let values = |name: &str| -> Vec<f64> {
        all_data[name_index(name) + 1]
            .as_array()
            .expect("series should be present")
            .iter()
            .map(|value| value.as_f64().expect("samples must be numeric"))
            .collect()
    };
    let y = values("y");
    let s = values("s");

    assert!(y.iter().copied().fold(0.0, f64::max) >= 0.9);
    assert!(s.last().copied().unwrap_or(0.0) >= 0.3);

    clear_source_root_cache().expect("clear source-root cache");
}

/// The lazy-bdf path end-to-end (native): the main module lowers a model to
/// correlated FMI JSON (`lower_model_to_solve_json`), and that JSON deserializes and
/// simulates with bdf — proving the JSON the addon receives is complete.
#[cfg(feature = "sim-bdf")]
#[test]
fn lower_to_solve_json_feeds_bdf_simulation() {
    let _guard = session_test_guard();
    let source = "model Decay\n  parameter Real k = 1.0;\n  Real x(start = 1.0);\nequation\n  der(x) = -k * x;\nend Decay;\n";

    let payload =
        crate::simulation_api::lower_model_to_solve_json_impl(source, "Decay", 1.0, 0.05, "{}")
            .expect("lower model to solve-model payload");
    let value: serde_json::Value = serde_json::from_str(&payload).expect("parse lowering payload");
    assert!(
        (value["t_end"].as_f64().unwrap() - 1.0).abs() < 1e-9,
        "payload should carry the resolved t_end"
    );
    let component_json =
        serde_json::to_string(&value["fmi_component"]).expect("encode FMI component");
    let mut deserializer = serde_json::Deserializer::from_str(&component_json);
    let component =
        rumoca_sim::deserialize_fmi_component(&mut deserializer).expect("replay FMI component");

    let opts = rumoca_sim::SimOptions {
        solver_mode: rumoca_sim::SimSolverMode::Bdf,
        t_end: 1.0,
        dt: Some(0.05),
        ..Default::default()
    };
    let result = rumoca_sim::simulate_fmi_component(component, &opts).expect("bdf simulation");
    let xi = result
        .names
        .iter()
        .position(|n| n == "x")
        .expect("x in results");
    let last = *result.data[xi].last().expect("non-empty x series");
    assert!(
        (last - (-1.0_f64).exp()).abs() < 0.02,
        "x(1) should be ~e^-1, got {last}"
    );
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn session_binding_names_the_command_of_an_unexpected_reply() {
    let error = crate::simulation_session_api::unexpected_event(
        "get",
        &rumoca_sim::SessionEvent::Closed { time: 0.0 },
    );
    assert!(error.message().contains("`get`"), "{error}");
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn event_equations_hold_condition_history_until_algebraics_settle() {
    let _guard = session_test_guard();
    let source = "model ImplicitWhen Real x(start=0,fixed=true); Real a(start=1); discrete Real z(start=0,fixed=true); equation der(x)=1; a*a+z=3; when time>=0.15 then z=-2*a; end when; end ImplicitWhen;";
    let json = simulate_model(source, "ImplicitWhen", 0.41, 0.23, "rk45", "{}").unwrap();
    let simulation: Value = serde_json::from_str(&json).unwrap();
    let payload = &simulation["payload"];
    let names = payload["names"].as_array().unwrap();
    let columns = payload["allData"].as_array().unwrap();
    let a = names.iter().position(|name| name == "a").unwrap() + 1;
    let z = names.iter().position(|name| name == "z").unwrap() + 1;
    let mut checked = 0;
    for (index, time) in columns[0].as_array().unwrap().iter().enumerate() {
        if time.as_f64().unwrap() < 0.15 {
            continue;
        }
        let algebraic = columns[a][index].as_f64().unwrap();
        let discrete = columns[z][index].as_f64().unwrap();
        assert!((algebraic * algebraic + discrete - 3.0).abs() < 1e-6);
        assert!(
            (discrete + 2.0 * algebraic).abs() < 1e-6,
            "the active when equation must settle together with its algebraic dependency"
        );
        checked += 1;
    }
    assert!(checked > 0);
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn relation_mode_search_propagates_candidate_runtime_aliases() {
    let _guard = session_test_guard();
    let source = "model RelationCycle Real x(start=0,fixed=true), a(start=-1), b(start=-1); Boolean p,q; equation der(x)=1; a=if time<0.15 then -1 else (if q then 1 else -1); b=if time<0.15 then -1 else (if p then 1 else (if q then -1 else 1)); p=a>0; q=b>0; end RelationCycle;";
    let json = simulate_model(source, "RelationCycle", 0.3, 0.1, "rk45", "{}").unwrap();
    let simulation: Value = serde_json::from_str(&json).unwrap();
    let payload = &simulation["payload"];
    let names = payload["names"].as_array().unwrap();
    let columns = payload["allData"].as_array().unwrap();
    let mut checked = 0;
    for (index, time) in columns[0].as_array().unwrap().iter().enumerate() {
        if time.as_f64().unwrap() < 0.15 {
            continue;
        }
        for name in ["a", "b", "p", "q"] {
            let column = names.iter().position(|value| value == name).unwrap() + 1;
            assert!((columns[column][index].as_f64().unwrap() - 1.0).abs() < 1e-6);
        }
        checked += 1;
    }
    assert!(checked > 0);
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn interactive_switch_skips_inactive_index_and_checks_active_index() {
    let _guard = session_test_guard();
    let source = "model Switched input Integer index=0; parameter Real values[2]={4,7}; output Real result; equation result=if index>0 then values[index] else -1; end Switched;";
    for policy in ["auto", "interpreter"] {
        for (index, expected) in [(0, -1.0), (1, 4.0), (2, 7.0)] {
            let options =
                serde_json::json!({"execution_policy":policy,"initial_inputs":[["index",index]]})
                    .to_string();
            let mut session = crate::WasmSimulationSession::with_interactive_configuration(
                source, "Switched", &options,
            )
            .unwrap();
            assert_eq!(session.get("result").unwrap(), Some(expected));
        }
        let options = serde_json::json!({"execution_policy":policy,"initial_inputs":[["index",3]]})
            .to_string();
        let error = crate::WasmSimulationSession::with_interactive_configuration(
            source, "Switched", &options,
        )
        .err()
        .expect("an active out-of-range index must fail");
        assert!(error.to_string().contains("outside 1..=2"), "{error}");
    }
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn interactive_boolean_switch_retains_inactive_gather_after_function_call() {
    let _guard = session_test_guard();
    let source = r#"
    function first
      input Boolean b[:]; output Integer index;
    algorithm
      index:=0;
      for i in 1:size(b,1) loop
        if b[i] then index:=i; return; end if;
      end for;
    end first;
    model BooleanSwitched
      input Boolean b[2]={false,false}; input Boolean values[2]={true,false};
      Integer index; discrete Boolean result;
    initial equation pre(result)=false;
    equation index=first(b); result=if index==0 then pre(result) else values[index];
    end BooleanSwitched;
    "#;
    for policy in ["auto", "interpreter"] {
        for (values, expected) in [([0, 0], 0.0), ([1, 0], 1.0), ([0, 1], 0.0), ([1, 1], 1.0)] {
            let options=serde_json::json!({"execution_policy":policy,"initial_inputs":[["b[1]",values[0]],["b[2]",values[1]]]}).to_string();
            let mut session = crate::WasmSimulationSession::with_interactive_configuration(
                source,
                "BooleanSwitched",
                &options,
            )
            .unwrap();
            assert_eq!(session.get("result").unwrap(), Some(expected));
        }
    }
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_prepare_gpu_simulation_emits_single_periodic_tick() {
    let _guard = session_test_guard();
    let source = r#"model SampledDrive
        Real x(start=0, fixed=true);
        discrete Real drive(start=2, fixed=true);
    equation
        der(x) = drive;
        when sample(0.05,0.1) then drive=pre(drive)+1; end when;
    end SampledDrive;"#;
    let json = prepare_gpu_simulation(source, "SampledDrive").expect("sampled explicit ODE");
    let prep: serde_json::Value = serde_json::from_str(&json).unwrap();
    assert_eq!(
        prep["layout"]["periodic_tick"]["phase"],
        serde_json::json!([1, 20])
    );
    assert_eq!(
        prep["layout"]["periodic_tick"]["period"],
        serde_json::json!([1, 10])
    );
    let shader = naga::front::wgsl::parse_str(prep["wgsl"].as_str().unwrap()).unwrap();
    naga::valid::Validator::new(
        naga::valid::ValidationFlags::all(),
        naga::valid::Capabilities::empty(),
    )
    .validate(&shader)
    .unwrap();
    assert!(
        shader
            .entry_points
            .iter()
            .any(|entry| entry.name == "periodic_tick")
    );
    let drive = prep["var_layout"]["bindings"]["drive"]["P"]["index"]
        .as_u64()
        .unwrap() as usize;
    assert_eq!(prep["p0"][drive], 2.);
    let zero =
        prepare_gpu_simulation(&source.replace("0.05,0.1", "0,0.1"), "SampledDrive").unwrap();
    let zero: serde_json::Value = serde_json::from_str(&zero).unwrap();
    assert_eq!(
        zero["p0"][drive], 2.,
        "the start-time tick belongs to the GPU"
    );

    let multiple = source
        .replace(
            "equation",
            "discrete Real other(start=0,fixed=true); equation",
        )
        .replace(
            "end SampledDrive",
            "when sample(0.1,0.3) then other=pre(other)+drive; end when; end SampledDrive",
        );
    let refusal = prepare_gpu_simulation(&multiple, "SampledDrive").unwrap_err();
    assert!(
        refusal.to_string().contains("unsupported-feature:events"),
        "{refusal}"
    );
}

#[cfg(any(feature = "sim-wasm", feature = "sim-bdf", feature = "sim-rk45"))]
#[test]
fn test_prepare_gpu_simulation_emits_ordered_algebraics_for_rc_circuit() {
    let _guard = session_test_guard();
    let circuit = include_str!("../../../../examples/models/Circuit.mo");
    let json = prepare_gpu_simulation(circuit, "Circuit.Test").expect("generated RC circuit");
    let prep: serde_json::Value = serde_json::from_str(&json).unwrap();
    assert_eq!(prep["n_states"], 1);
    assert_eq!(prep["layout"]["algebraic_refresh"], "refresh_algebraics");
    assert_eq!(prep["state_names"].as_array().unwrap().len(), 1);
    assert!(
        prep["variable_names"]
            .as_array()
            .unwrap()
            .iter()
            .any(|name| name == "res.i")
    );
    let shader = naga::front::wgsl::parse_str(prep["wgsl"].as_str().unwrap()).unwrap();
    naga::valid::Validator::new(
        naga::valid::ValidationFlags::all(),
        naga::valid::Capabilities::empty(),
    )
    .validate(&shader)
    .unwrap();
    assert!(
        shader
            .entry_points
            .iter()
            .any(|entry| entry.name == "refresh_algebraics")
    );
}
