//! An if-expression arm is read only on its relation's pre-event side: an
//! output point between the checked event-left point and the located root
//! holds the value at the checked left point (MLS 8.5: the relation keeps
//! its value until the event).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model IfLog
  Real x(start = 1, fixed = true);
  Real y;
equation
  der(x) = -1;
  y = if x > 0 then log(x) else 0;
end IfLog;
"#;

fn check_if_log(solver_mode: SimSolverMode) {
    let compiled = Compiler::new()
        .model("IfLog")
        .compile_str(SOURCE, "IfLog.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 2.0,
            solver_mode,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{solver_mode:?}: {error}"));
    let y = &result.data[result.names.iter().position(|name| name == "y").unwrap()];
    assert!(
        y.iter().all(|value| value.is_finite()),
        "{solver_mode:?}: y not finite"
    );
    assert_eq!(*y.last().unwrap(), 0.0, "{solver_mode:?}");
    // Before the crossing the arm is log(x) = log(1 - t).
    let early = result.times.iter().position(|&t| t >= 0.5).unwrap();
    let expected = (1.0 - result.times[early]).ln();
    assert!(
        (y[early] - expected).abs() < 1e-4,
        "{solver_mode:?}: y({}) = {} vs {expected}",
        result.times[early],
        y[early]
    );
}

#[test]
fn an_if_arm_is_not_read_past_its_crossing_with_bdf() {
    check_if_log(SimSolverMode::Bdf);
}

#[test]
fn an_if_arm_is_not_read_past_its_crossing_with_rk_like() {
    check_if_log(SimSolverMode::RkLike);
}

#[test]
fn a_relation_involving_time_uses_the_checked_left_coordinate() {
    let source = r#"
model IfLogMixed
  Real x(start = 0.5, fixed = true);
  Real y;
equation
  der(x) = -1e-9;
  y = if x - time > 0 then log(x - time) else 0;
end IfLogMixed;
"#;
    let compiled = Compiler::new()
        .model("IfLogMixed")
        .compile_str(source, "IfLogMixed.mo")
        .unwrap();
    for solver_mode in [SimSolverMode::Bdf, SimSolverMode::RkLike] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 1.0,
                dt: Some(0.4999999995),
                solver_mode,
                ..SimOptions::default()
            },
        )
        .unwrap_or_else(|error| panic!("{solver_mode:?}: {error}"));
        let y = &result.data[result.names.iter().position(|name| name == "y").unwrap()];
        assert!(y.iter().all(|value| value.is_finite()), "{solver_mode:?}");
        assert_eq!(*y.last().unwrap(), 0.0, "{solver_mode:?}");
    }
}
