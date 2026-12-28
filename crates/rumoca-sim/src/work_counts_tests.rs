//! A run reports its numerical method's work when the backend keeps statistics
//! (BDF), summed over the whole run, and reports none when it keeps none (RK45).

use super::*;
use rumoca_compile::compile::{Session, SessionConfig};

/// x decays fast and is set back to 1 at t = 0.5, so a run past 0.5 crosses an event.
fn kicked() -> std::sync::Arc<dae::Dae> {
    let mut compiler = Session::new(SessionConfig::default());
    compiler
        .add_document(
            "kicked.mo",
            "model Kicked Real x(start=1, fixed=true); equation der(x) = -50*x; \
             when time >= 0.5 then reinit(x, 1.0); end when; end Kicked;",
        )
        .unwrap();
    compiler.compile_model("Kicked").unwrap().dae
}

fn options(mode: SimSolverMode, t_end: f64) -> SimOptions {
    SimOptions {
        solver_mode: mode,
        execution_policy: SimExecutionPolicy::Interpreter,
        t_end,
        dt: Some(0.01),
        ..Default::default()
    }
}

#[test]
fn a_bdf_run_reports_its_work_summed_across_the_event() {
    let model = kicked();
    let before = simulate_with_diagnostics(&model, &options(SimSolverMode::Bdf, 0.45))
        .unwrap()
        .work_counts
        .expect("a BDF run reports its work");
    let across = simulate_with_diagnostics(&model, &options(SimSolverMode::Bdf, 0.55))
        .unwrap()
        .work_counts
        .expect("a BDF run reports its work");
    for counts in [before, across] {
        assert!(counts.steps > 0, "{counts:?}");
        assert!(counts.rhs_evaluations > counts.steps, "{counts:?}");
        assert!(counts.factorizations >= 1, "{counts:?}");
        assert!(counts.newton_iterations >= counts.steps, "{counts:?}");
    }
    // The run past the event repeats the first 0.45 s and adds a short stretch
    // after it; counts that kept only the latest method's would fall below.
    assert!(across.steps > before.steps, "{before:?} then {across:?}");
    assert_eq!(across.explicit_steps, 0);
    assert!(
        across.rhs_evaluations > before.rhs_evaluations,
        "{before:?} then {across:?}"
    );
}

#[test]
fn default_and_prepared_runs_restart_the_explicit_phase_at_reinit() {
    let model = kicked();
    let opts = SimOptions {
        execution_policy: SimExecutionPolicy::Interpreter,
        dt: Some(0.001),
        t_end: 0.55,
        ..SimOptions::default()
    };
    let result = simulate_with_diagnostics(&model, &opts).unwrap();
    let work = result.work_counts.unwrap();
    assert!(work.explicit_steps > 0, "{work:?}");
    let index = result.names.iter().position(|name| name == "x").unwrap();
    let value = result.data[index].last().unwrap();
    assert!((value - (-2.5_f64).exp()).abs() < 1e-5, "x(0.55) = {value}");

    let prepared = build_simulation(&model, &opts).unwrap();
    for _ in 0..2 {
        let rerun = prepared.run().unwrap();
        assert_eq!(rerun.work_counts, Some(work));
        assert_eq!(rerun.data, result.data);
    }

    let fixed = SimOptions {
        solver_mode: SimSolverMode::Bdf,
        ..opts
    };
    let fixed = simulate_with_diagnostics(&model, &fixed).unwrap();
    assert_eq!(fixed.work_counts.unwrap().explicit_steps, 0);
    assert_eq!(rumoca_solver::step_counts().integrator, Some("bdf"));
}

#[test]
fn a_switch_preserves_both_methods_in_the_report() {
    let mut compiler = Session::new(SessionConfig::default());
    compiler
        .add_document(
            "GrowingRate.mo",
            "model GrowingRate Real x(start=1, fixed=true); equation \
             der(x) = -(1 + 1e4*time*time)*x; end GrowingRate;",
        )
        .unwrap();
    let model = compiler.compile_model("GrowingRate").unwrap().dae;
    let opts = options(SimSolverMode::Auto, 1.0);
    let result = simulate_with_diagnostics(&model, &opts).unwrap();
    let work = result.work_counts.unwrap();
    assert!(
        0 < work.explicit_steps && work.explicit_steps < work.steps,
        "{work:?}"
    );
    assert_eq!(rumoca_solver::step_counts().integrator, Some("rk45+bdf"));
}

#[test]
fn recurring_resets_reuse_only_the_explicit_step_suggestion() {
    let mut compiler = Session::new(SessionConfig::default());
    compiler
        .add_document(
            "Alternating.mo",
            r#"model Alternating
                 discrete Real direction(start=1, fixed=true);
                 Real x(start=0, fixed=true);
               equation
                 der(x) = direction;
                 when sample(0.015, 0.015) then
                   direction = -pre(direction);
                 end when;
               end Alternating;"#,
        )
        .unwrap();
    let model = compiler.compile_model("Alternating").unwrap().dae;
    let opts = options(SimSolverMode::Auto, 0.145);
    let result = simulate_with_diagnostics(&model, &opts).unwrap();
    let index = result.names.iter().position(|name| name == "x").unwrap();
    for (&time, &value) in result.times.iter().zip(&result.data[index]) {
        let expected = 0.015 - (time.rem_euclid(0.03) - 0.015).abs();
        assert!((value - expected).abs() < 1e-10, "x({time}) = {value}");
    }
    let work = result.work_counts.unwrap();
    assert_eq!(work.explicit_steps, work.steps);
    assert_eq!(rumoca_solver::step_counts().integrator, Some("rk45"));
    // Two steps establish the first interval. The new slope is evaluated
    // after each reversal, but a single checked trial now spans the gap.
    assert_eq!(work.steps, 11, "{work:?}");
}

#[test]
fn a_run_whose_backend_keeps_no_statistics_reports_none_not_zeros() {
    let result =
        simulate_with_diagnostics(&kicked(), &options(SimSolverMode::RkLike, 0.55)).unwrap();
    assert_eq!(result.work_counts, None);
}
