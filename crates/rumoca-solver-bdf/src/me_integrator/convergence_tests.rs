use super::{
    Equations, MeNumericalSetup, MeWorkCounts, Settings,
    equations::Failure,
    history::{Differences, Order, Step},
    newton::{Newton, Problem},
    tests::Scalar,
};
use std::cell::Cell;

/// At h=alpha and zero harmonic sum, f(x)=x-predictor-R(x) makes the
/// shifted equation exactly R(x)=0, with iteration matrix equal to slope.
fn solve(
    prediction: f64,
    slope: f64,
    residual: impl Fn(f64) -> f64,
) -> (Result<f64, Failure>, MeWorkCounts) {
    let setup = MeNumericalSetup::new(1e-6, 1e-6, vec![1.0], 1, None).unwrap();
    let settings = Settings::new(&setup).unwrap();
    let h = Order::FIRST.alpha();
    let step = Step {
        end: h,
        h,
        order: Order::FIRST,
    };
    let mut table = Differences::new(1);
    table.prediction[0] = prediction;
    let mut newton = Newton::new(1, &[vec![0]]).unwrap();
    let source = Scalar(|_, x| x - prediction - residual(x), 1.0 - slope);
    let mut counts = MeWorkCounts::default();
    let mut calls = Equations::new(&source, &mut counts);
    let result = newton.solve(
        &mut calls,
        &Problem {
            step,
            settings: &settings,
            table: &table,
        },
    );
    (result.map(|()| newton.state()[0]), counts)
}

#[test]
fn affine_solve_checks_the_returned_point() {
    for root in [0.0, 2.0] {
        let (value, counts) = solve(1.0, 1.0, |x| x - root);
        assert_eq!(value.unwrap(), root);
        assert_eq!(counts.rhs_evaluations, 2);
        assert_eq!(counts.newton_iterations, 1);
    }
}

#[test]
fn backtracking_applies_the_correction_whose_remaining_error_it_certifies() {
    let (value, counts) = solve(1.0, 1.02, |x| x + 0.01 * x * x);
    assert!(value.unwrap().abs() < 1e-8);
    assert!(counts.rhs_evaluations >= 3);
}

#[test]
fn backtracking_does_not_certify_a_point_after_crossing_into_a_slow_branch() {
    let (value, counts) = solve(
        1.0,
        1.0,
        |x| if x >= 1e-5 / 0.99 { x } else { 0.01 * x + 1e-5 },
    );
    assert_eq!(value, Err(Failure::Convergence));
    assert_eq!(counts.newton_failures, 1);
    assert!(counts.newton_iterations <= 8);
}

#[test]
fn backtracking_uses_an_armijo_reduction_for_a_large_nonlinear_step() {
    let observed = Cell::new(false);
    let (value, counts) = solve(0.1, 0.03, |x| {
        observed.set(observed.get() || (x > 0.1 && (x * x * x - 1.0).abs() < 0.999));
        x * x * x - 1.0
    });
    assert!(observed.get());
    assert!(counts.rhs_evaluations > counts.newton_iterations + 1);
    if let Ok(x) = value {
        assert!((x - 1.0).abs() < 1e-6);
    }
}

#[test]
fn singular_shift_does_not_reuse_unrelated_factors() {
    let (value, counts) = solve(1.0, 0.0, |_| 1.0);
    assert!(matches!(value, Err(Failure::Singular | Failure::NonFinite)));
    assert_eq!(counts.factorizations, 1);
}
