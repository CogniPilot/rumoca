use super::{
    equations::{Source, Trial},
    history::Order,
    tests::{Experiment, Scalar, scalar},
};
use std::cell::Cell;

#[test]
fn quadratic_start_resolves_short_decaying_and_growing_transients() {
    let mut decay = Experiment::new(Scalar(|_, x| -x, -1.0), 0.01, 1e-6, &[1.0], &[vec![0]]);
    let error = decay.finish(0.1)[0] - (-0.1_f64).exp();
    assert!(
        5.0 * error.abs() < 1e-6,
        "scaled decay error = {}",
        5.0 * error
    );

    let mut growth = Experiment::new(
        Scalar(|_, x| 3.0 * (x + 0.5), 3.0),
        0.001,
        1e-6,
        &[1.0],
        &[vec![0]],
    );
    // x = 1.5 exp(3t) - 0.5 reaches 1.5 at this time.
    let crossing = (4.0_f64 / 3.0).ln() / 3.0;
    let error = growth.finish(crossing)[0] - 1.5;
    assert!(error.abs() < 1.5e-6, "growth error = {error}");
}

#[test]
fn quadratic_start_keeps_a_stationary_left_endpoint_after_correction() {
    // At x(0) = 0, x' = t - 100 x starts at rest and then increases.
    // The Euler probe sees only t. A quadratic matching the initial
    // tangent and the corrected endpoint has x(h/4) = x(h)/16.
    let mut test = Experiment::new(
        Scalar(|t, x| t - 100.0 * x, -100.0),
        0.001,
        1e-7,
        &[0.0],
        &[vec![0]],
    );
    let point = test.advance(0.001).unwrap();
    let h = point.accepted_time();
    let end = point.accepted_states()[0];
    assert_eq!(test.method.next.order, Order::Second);
    assert!(end > 0.0);
    assert!(test.sample(h / 100.0)[0] > 0.0);
    let quarter = test.sample(h / 4.0)[0];
    assert!(
        (16.0 * quarter - end).abs() < 1e-12 * end,
        "{quarter} {end}"
    );
}

#[test]
fn native_bdf_first_order_accepts_correction_inside_ndf_budget() {
    let h = 0.0016;
    let mut test = scalar(|_, x| -x, -1.0, h, 1.0);
    let point = test.advance(1.0).unwrap();
    let correction = h * h / (1.185 + h);
    let exact_ndf = 1.0 - h + correction;
    assert!(0.315 * correction < 1e-10 + 1e-6 * exact_ndf.abs());
    assert_eq!(point.accepted_time(), h);
    assert!((point.accepted_states()[0] - exact_ndf).abs() < 1e-14);
    assert_eq!(test.work.rejected_steps, 0);
}

#[test]
fn native_bdf_relative_error_scale_uses_the_new_zero_crossing_state() {
    let h = 0.001;
    let mut test = scalar(|t, _| -1000.0 + 0.001 * t, 0.0, h, 1.0);
    let point = test.advance(h).unwrap();
    let t = point.accepted_time();
    let y = point.accepted_states()[0];
    let exact = 1.0 - 1000.0 * t + 0.0005 * t * t;
    assert!((y - exact).abs() <= 1e-10 + 1e-6 * exact.abs());
    assert!(test.work.rejected_steps >= 1);
    assert!(t < h);
}

#[test]
fn a_large_offset_cannot_hide_the_transient_in_a_cooling_body() {
    // A single first-order step meets the tolerance on the absolute
    // temperature while losing over 5% of the change over this interval.
    let h: f64 = 0.05;
    let initial = 300.01;
    let change = 0.01 * (-4.0 * h).exp_m1();
    for start in [initial, 0.0] {
        let mut test = scalar(|_, y| -4.0 * (y - 300.0), -4.0, h, start);
        if start != initial {
            // Reinitialization must discard the previous temperature scale.
            test.reset(0.0, &[initial]);
            test.method.skip_startup();
        }
        let error = (test.finish(h)[0] - initial - change).abs();
        assert!(error <= 1e-10 + 1e-3 * change.abs(), "error={error}");
        assert!(test.work.rejected_steps > 0);
    }
}

#[test]
fn replaced_bdf_state_starts_a_new_equal_step_history() {
    let mut test = scalar(|_, _| 1.0, 0.0, 0.001, 0.0);
    test.advance(1.0).unwrap();
    test.reset(0.01, &[1.0]);
    assert_eq!(test.method.history.regular_steps, 0);
    assert!(test.method.history.sample(0.0, &mut [0.0]).is_err());
    test.advance(1.0).unwrap();
    assert_eq!(test.method.history.regular_steps, 1);
    assert_eq!(test.method.next.order, Order::First);
    assert_eq!(test.method.next.h, 0.001);
}

#[test]
fn stiff_tracking_dense_output_preserves_derivative_accuracy() {
    for (quadratic, h) in [(true, 0.001), (false, 0.01)] {
        let exact = |t| if quadratic { 1.0 + t * t } else { 1.0 + t };
        let rhs = |t, x| -1e4 * (x - exact(t)) + if quadratic { 2.0 * t } else { 1.0 };
        let mut test = scalar(rhs, -1e4, h, 1.0);
        let step = test.advance(1.0).unwrap().accepted_time();
        let mid = step * 0.5;
        let sample = test.sample(mid)[0];
        assert!(step * 1e4 * (sample - exact(mid)).abs() <= 1e-10 + 1e-6 * exact(mid).abs());
        if !quadratic {
            assert_eq!(step, h);
            assert_eq!(test.work.rejected_steps, 0);
        }
    }
}

#[test]
fn nominal_offset_does_not_reverse_the_rate_of_a_rising_signal() {
    // The solution is x = origin + t². For the full trial the endpoint
    // satisfies its tolerance, but the dense midpoint gives x' < 0.
    let h = 5e-4;
    for origin in [-1.0, 1.0] {
        let rhs = |t, x| -1e4 * (x - (origin + t * t)) + 2.0 * t;
        let mut test = Experiment::new(Scalar(rhs, -1e4), h, 1e-6, &[origin], &[vec![0]]);
        test.method.skip_startup();
        let mid = test.advance(h).unwrap().accepted_time() * 0.5;
        let rate = rhs(mid, test.sample(mid)[0]);
        assert!((rate - 2.0 * mid).abs() < 2.0 * mid, "t={mid}, rate={rate}");
    }
}

#[test]
fn stationary_states_cannot_dilute_a_stiff_midpoint_defect() {
    // Only the first coordinate moves. The exact solution there is 1 + t²,
    // and a dense-output error in that coordinate is amplified by 10,000.
    let h = 0.001;
    let rhs = |t, x| -1e4 * (x - (1.0 + t * t)) + 2.0 * t;
    for n in [1, 16] {
        let pattern = (0..n).map(|i| vec![i]).collect::<Vec<_>>();
        let mut test = Experiment::new(Scalar(rhs, -1e4), h, 1e-6, &vec![1.0; n], &pattern);
        test.method.skip_startup();
        let step = test.advance(h).unwrap().accepted_time();
        let mid = step * 0.5;
        let exact = 1.0 + mid * mid;
        let scaled_error = step * 1e4 * (test.sample(mid)[0] - exact).abs();
        assert!(
            scaled_error <= 1e-6 + 1e-6 * exact,
            "n={n}, error={scaled_error}"
        );
    }
}

#[test]
fn native_bdf_retries_a_forced_trial_outside_the_rhs_domain() {
    let refused = Cell::new(0);
    let rhs = |_: f64, x: f64| {
        if x < 0.0 {
            refused.set(refused.get() + 1);
            return f64::NAN;
        }
        -x
    };
    let mut test = scalar(rhs, -1.0, 2.0, 1.0);
    let step = test.advance(2.0).unwrap();
    let t = step.accepted_time();
    let actual = step.accepted_states()[0];
    assert!(refused.get() > 0);
    assert!(test.work.rejected_steps > 0);
    assert!(t > 0.0 && t < 2.0);
    assert!((actual - (-t).exp()).abs() <= 1e-10 + 1e-6 * actual.abs());
}

#[test]
fn native_bdf_rejects_nonfinite_midpoint_without_poisoning_history() {
    for invalid in [f64::NAN, f64::INFINITY] {
        let h = 0.001;
        let refused = Cell::new(false);
        let endpoint = Cell::new(false);
        let rhs = |t: f64, x: f64| {
            assert!(t.is_finite() && x.is_finite());
            let excess = x - (1.0 + t * t);
            if excess > 1e-7 {
                refused.set(refused.get() || t == 0.5 * h);
                return invalid;
            }
            endpoint.set(endpoint.get() || (t == h && excess > 0.0));
            -1e4 * excess + 2.0 * t
        };
        let mut test = scalar(rhs, -1e4, h, 1.0);
        let step = test.advance(h).unwrap();
        assert!(endpoint.get() && refused.get());
        assert!(step.accepted_time() < h);
        assert!(test.work.rejected_steps > 0);
        assert!(test.sample(0.5 * step.accepted_time())[0].is_finite());
    }
}

#[test]
fn coefficients_are_for_orders_one_through_five() {
    for (i, kappa) in [-0.185, -1.0 / 9.0, -0.0823, -0.0415, 0.0]
        .into_iter()
        .enumerate()
    {
        let k = i + 1;
        let order = Order::from_degree(k as i64).unwrap();
        let harmonic = (1..=k).map(|j| 1.0 / j as f64).sum::<f64>();
        assert!((order.alpha() - (1.0 - kappa) * harmonic).abs() < 1e-14);
        assert!((order.coefficient() - kappa * harmonic - 1.0 / (k as f64 + 1.0)).abs() < 1e-14);
    }
    assert!(Order::from_degree(0).is_none());
    assert!(Order::from_degree(6).is_none());
}

/// On a stiff tracking equation the midpoint defect can dominate the NDF
/// estimate by several orders of magnitude. Comparing these two quantities
/// to choose an order repeatedly discards a useful quadratic difference.
#[test]
fn a_large_midpoint_defect_does_not_force_a_return_to_first_order() {
    let stiffness = 1e9;
    let mut test = scalar(
        |t, x| -stiffness * (x - t.cos()) - t.sin(),
        -stiffness,
        0.001,
        1.0,
    );
    while test.method.history.time < 1.0 {
        let start = test.method.history.time;
        let step = test.advance(1.0).unwrap();
        let middle = (start + step.accepted_time()) / 2.0;
        let sample = test.sample(middle)[0];
        assert!((sample - middle.cos()).abs() < 1.0e-6);
        assert!(test.work.steps < 300, "lost the high-order history");
    }
    assert!(test.work.rejected_steps < 30);
}

/// The exact solution is cos(t). Even though its time scale is constant, the
/// transverse stiffness doubles over the interval.
struct MovingStiffness;

impl Source for MovingStiffness {
    fn rhs(&self, t: f64, state: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = -1e9 * (1.0 + t) * (state[0] - t.cos()) - t.sin();
        Ok(())
    }

    fn product(&self, t: f64, _: &[f64], seed: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = -1e9 * (1.0 + t) * seed[0];
        Ok(())
    }
}

#[test]
fn a_changing_stiff_slope_is_resolved_with_the_retained_factorization() {
    let mut test = Experiment::new(MovingStiffness, 0.001, 1e-10, &[1.0], &[vec![0]]);
    while test.method.history.time < 1.0 {
        let start = test.method.history.time;
        let step = test.advance(1.0).unwrap();
        let middle = (start + step.accepted_time()) / 2.0;
        assert!((test.sample(middle)[0] - middle.cos()).abs() < 1e-9);
        assert!((step.accepted_states()[0] - step.accepted_time().cos()).abs() < 1e-9);
        assert!(
            test.work.steps < 300,
            "step size collapsed on a smooth trajectory"
        );
    }
    assert_eq!(test.work.jacobian_products, 1);
    assert!(test.work.rejected_steps < 30);
}

/// The stiff correction rounds back to the same floating-point endpoint.
/// A failed midpoint check with an unresolved residual must still retire
/// the chord, even when secant refinement cannot move the endpoint.
#[test]
fn an_unresolved_endpoint_and_rejected_defect_retire_the_chord() {
    let stiffness = 1e12;
    let h = 0.001;
    let exact = |t: f64| 1.0 + t * t;
    let mut test = scalar(
        |t, x| -stiffness * (x - exact(t)) + 2.0 * t,
        -stiffness,
        h,
        1.0,
    );
    let step = test.advance(h).unwrap();
    assert!(test.work.rejected_steps > 0);
    assert!(test.work.jacobian_products > 1);
    assert!(step.accepted_time() < h);
    assert!((step.accepted_states()[0] - exact(step.accepted_time())).abs() < 1e-12);
}

#[test]
fn a_rate_jump_after_a_smooth_interval_recovers_with_the_same_error_tests() {
    // A discontinuous forcing gives an O(h) defect even with a high-order
    // accepted history. No event or restart is supplied to the method.
    let mut test = scalar(
        |t, x| if t > 0.5 { 1000.0 - x } else { -x },
        -1.0,
        0.001,
        1.0,
    );
    let before = loop {
        let point = test.advance(0.5).unwrap();
        if point.accepted_time() == 0.5 {
            break point.accepted_states()[0];
        }
    };
    let rejected = test.work.rejected_steps;
    let first = test.advance(0.51).expect("resolve the jump");
    assert!(test.work.rejected_steps > rejected);
    let h = first.accepted_time() - 0.5;
    let exact = before - (1000.0 - before) * (-h).exp_m1();
    assert!((first.accepted_states()[0] - exact).abs() <= 1e-10 + 1e-6 * exact.abs());
}
