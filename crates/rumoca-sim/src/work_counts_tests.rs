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
    assert!(
        across.rhs_evaluations > before.rhs_evaluations,
        "{before:?} then {across:?}"
    );
}

#[test]
fn a_run_whose_backend_keeps_no_statistics_reports_none_not_zeros() {
    let result =
        simulate_with_diagnostics(&kicked(), &options(SimSolverMode::RkLike, 0.55)).unwrap();
    assert_eq!(result.work_counts, None);
}
