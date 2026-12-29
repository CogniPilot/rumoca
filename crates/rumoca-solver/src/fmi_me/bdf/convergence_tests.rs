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
    let h = Order::First.alpha();
    let step = Step {
        end: h,
        h,
        order: Order::First,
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

/// At time zero the Jacobian is zero. At h=alpha the shifted system has
/// matrix [[4, 1], [1, 2]] and solution [1, -1]. Its first chord step
/// overshoots. Two independent secants determine the inverse.
struct MovingMatrix(f64);

impl super::equations::Source for MovingMatrix {
    fn rhs(&self, t: f64, x: &[f64], out: &mut [f64]) -> super::equations::Trial<()> {
        self.product(t, x, x, out)?;
        out[0] += 3.0;
        out[1] -= 1.0;
        Ok(())
    }

    fn product(
        &self,
        t: f64,
        _: &[f64],
        seed: &[f64],
        out: &mut [f64],
    ) -> super::equations::Trial<()> {
        out[0] = -(3.0 * seed[0] + seed[1]) * (t / self.0);
        out[1] = -(seed[0] + seed[1]) * (t / self.0);
        Ok(())
    }
}

#[test]
fn two_secants_recover_a_changed_operator_without_refactoring() {
    let setup = MeNumericalSetup::new(1e-6, 1e-6, vec![1.0, 2.0], 2, None).unwrap();
    let h = Order::First.alpha();
    let problem = Problem {
        step: Step {
            end: h,
            h,
            order: Order::First,
        },
        settings: &Settings::new(&setup).unwrap(),
        table: &Differences::new(2),
    };
    let source = MovingMatrix(h);
    let mut counts = MeWorkCounts::default();
    let mut calls = Equations::new(&source, &mut counts);
    let mut newton = Newton::new(2, &[vec![0, 1], vec![0, 1]]).unwrap();
    newton.initialize(&mut calls, 0.0, &[0.0, 0.0]).unwrap();
    for _ in 0..2 {
        newton.solve(&mut calls, &problem).unwrap();
        assert!((newton.state()[0] - 1.0).abs() < 1.0e-10);
        assert!((newton.state()[1] + 1.0).abs() < 1.0e-10);
    }
    assert_eq!(counts.jacobian_products, 2);
    assert_eq!(counts.factorizations, 1);
    // Each solve needs its own two secants and a fresh check at [1, -1].
    assert_eq!(counts.rhs_evaluations, 8);
}

#[test]
fn a_flat_residual_cannot_certify_an_accelerated_step() {
    let setup = MeNumericalSetup::new(1e-6, 1e-6, vec![1.0], 1, None).unwrap();
    let h = Order::First.alpha();
    let problem = Problem {
        step: Step {
            end: h,
            h,
            order: Order::First,
        },
        settings: &Settings::new(&setup).unwrap(),
        table: &Differences::new(1),
    };
    let source = Scalar(|t, x| 1.0 + (t / h) * x, 0.0);
    let mut counts = MeWorkCounts::default();
    let mut calls = Equations::new(&source, &mut counts);
    let mut newton = Newton::new(1, &[vec![0]]).unwrap();
    newton.initialize(&mut calls, 0.0, &[0.0]).unwrap();
    assert_eq!(
        newton.solve(&mut calls, &problem),
        Err(Failure::Convergence)
    );
    assert_eq!(counts.newton_failures, 1);
    assert!(!newton.can_refresh());
}

/// A stiff inverse compresses a sizeable equation residual below the
/// correction tolerance. The retained chord is exact at zero and the
/// shifted slope has grown by 40 percent at the proposed endpoint.
#[test]
fn a_small_correction_on_a_retained_chord_still_refines_the_equation() {
    let setup = MeNumericalSetup::new(1e-6, 1e-6, vec![1.0], 1, None).unwrap();
    let h = Order::First.alpha();
    let problem = Problem {
        step: Step {
            end: h,
            h,
            order: Order::First,
        },
        settings: &Settings::new(&setup).unwrap(),
        table: &Differences::new(1),
    };
    let root = 1e-9;
    let slope = 1e8;
    let source = Scalar(
        |t, x| x - slope * (1.0 + 0.4 * t / h) * (x - root),
        1.0 - slope,
    );
    let mut counts = MeWorkCounts::default();
    let mut calls = Equations::new(&source, &mut counts);
    let mut newton = Newton::new(1, &[vec![0]]).unwrap();
    newton.initialize(&mut calls, 0.0, &[0.0]).unwrap();
    newton.solve(&mut calls, &problem).unwrap();
    assert!(!newton.unresolved_residual(problem.settings));
    assert!((newton.state()[0] - root).abs() <= 1e-20);
    assert_eq!(counts.jacobian_products, 1);
    assert_eq!(counts.factorizations, 1);
}

/// With h = alpha, the shifted equation in units of d is
/// z + c*z² = 1. The first correction gives z = 1 and the next has
/// magnitude c. The chord built at zero is exact there for every c.
#[test]
fn extra_secants_follow_the_measured_chord_contraction_and_residual() {
    let setup = MeNumericalSetup::new(1e-6, 1e-6, vec![1.0], 1, None).unwrap();
    let h = Order::First.alpha();
    let problem = Problem {
        step: Step {
            end: h,
            h,
            order: Order::First,
        },
        settings: &Settings::new(&setup).unwrap(),
        table: &Differences::new(1),
    };
    let d = 5e-10;
    let iterations = |c: f64, slope: f64| {
        let source = Scalar(|_, x| x - slope * (x + c * x * x / d - d), 1.0 - slope);
        let mut counts = MeWorkCounts::default();
        let mut calls = Equations::new(&source, &mut counts);
        let mut newton = Newton::new(1, &[vec![0]]).unwrap();
        newton.initialize(&mut calls, 0.0, &[0.0]).unwrap();
        newton.solve(&mut calls, &problem).unwrap();
        let exact = 2.0 * d / (1.0 + (1.0 + 4.0 * c).sqrt());
        assert!((newton.state()[0] - exact).abs() < 1e-11);
        counts.newton_iterations
    };
    assert_eq!(iterations(0.1, 1e4), 2);
    assert!(iterations(0.8, 1e4) > 2);
    assert!(iterations(0.1, 1e8) > 2);
}
