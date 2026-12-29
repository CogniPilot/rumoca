use super::{
    MeIntegrationError, MeNumericalFailure, MeNumericalSetup, MeStepCandidate, MeWorkCounts,
    Method, Settings,
    equations::{Equations, Source, Trial},
};

/// A scalar equation optionally padded with stationary coordinates.
pub(super) struct Scalar<F>(pub(super) F, pub(super) f64);

impl<F: Fn(f64, f64) -> f64> Source for Scalar<F> {
    fn rhs(&self, time: f64, state: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = (self.0)(time, state[0]);
        out[1..].fill(0.0);
        Ok(())
    }

    fn product(&self, _: f64, _: &[f64], seed: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = self.1 * seed[0];
        out[1..].fill(0.0);
        Ok(())
    }
}

pub(super) struct Oscillator;

impl Source for Oscillator {
    fn rhs(&self, _: f64, x: &[f64], out: &mut [f64]) -> Trial<()> {
        out.copy_from_slice(&[x[1], -x[0]]);
        Ok(())
    }

    fn product(&self, time: f64, _: &[f64], seed: &[f64], out: &mut [f64]) -> Trial<()> {
        self.rhs(time, seed, out)
    }
}

pub(super) struct Experiment<M> {
    setup: MeNumericalSetup,
    pub(super) source: M,
    pub(super) method: Method,
    pub(super) work: MeWorkCounts,
}

impl<M: Source> Experiment<M> {
    pub(super) fn new(source: M, h: f64, atol: f64, state: &[f64], pattern: &[Vec<usize>]) -> Self {
        let n = state.len();
        let setup = MeNumericalSetup::new(1e-6, atol, vec![1.0; n], n, Some(h)).unwrap();
        let method = Method::new(Settings::new(&setup).unwrap(), pattern).unwrap();
        let mut result = Self {
            source,
            method,
            setup,
            work: MeWorkCounts::default(),
        };
        result.reset(0.0, state);
        result
    }

    pub(super) fn reset(&mut self, time: f64, state: &[f64]) {
        let mut calls = Equations::new(&self.source, &mut self.work);
        self.method
            .restart(
                &mut calls,
                time,
                state,
                self.setup.state_nominals(),
                MeNumericalFailure::Reset,
            )
            .unwrap();
    }

    pub(super) fn advance(&mut self, end: f64) -> Result<MeStepCandidate, MeIntegrationError> {
        let mut calls = Equations::new(&self.source, &mut self.work);
        self.method.advance(&mut calls, end)
    }

    pub(super) fn sample(&self, t: f64) -> Vec<f64> {
        let mut values = vec![f64::NAN; self.method.settings.atol.len()];
        self.method.history.sample(t, &mut values).unwrap();
        values
    }

    pub(super) fn finish(&mut self, end: f64) -> Vec<f64> {
        while self.method.history.time < end {
            self.advance(end).unwrap();
            assert!(self.work.steps < 100_000);
        }
        self.sample(end)
    }
}

pub(super) fn scalar<F: Fn(f64, f64) -> f64>(
    rhs: F,
    jacobian: f64,
    h: f64,
    initial: f64,
) -> Experiment<Scalar<F>> {
    let mut test = Experiment::new(Scalar(rhs, jacobian), h, 1e-10, &[initial], &[vec![0]]);
    // Force the stated trial size, bypassing only the startup heuristic.
    test.method.skip_startup();
    test.method.next.h = h;
    test
}

#[test]
fn native_bdf_minimum_step_still_rejects_unresolved_dynamics() {
    let mut test = scalar(|_, x| -1e24 * x, -1e24, 1e-3, 1.0);
    assert!(test.advance(1.0).is_err());
    assert_eq!(test.work.steps, 0);
    assert!(test.method.history.starts_at(0.0, &[1.0]));
}

#[test]
fn startup_after_reset_respects_the_hosts_roundoff_window() {
    let time = 1e10;
    let mut test = scalar(|_, _| 0.0, 0.0, 1e-10, 1.0);
    test.reset(time, &[1.0]);
    let step = test.advance(time + 0.1).unwrap();
    let duration = step.accepted_time() - time;
    assert!(duration > super::accepted_step_roundoff(time, duration));
    assert_eq!(step.accepted_states(), &[1.0]);
}

#[test]
fn startup_probe_keeps_the_tighter_bound_and_ignores_stationary_coordinates() {
    use crate::numerics::bdf_startup::array_initial_step;
    let bound = array_initial_step(1, &[-2.0], &[100.0], &[1.0], 0.0, 0.1).unwrap();
    assert!((bound - 0.0002).abs() < 1e-18);
    for rate in [0.0, 0.5, -0.5] {
        assert_eq!(
            array_initial_step(2, &[-2.0, 0.0], &[100.0, rate], &[1.0; 2], 0.0, 0.1),
            Some(bound)
        );
    }
}

#[test]
fn startup_limits_the_first_trial_before_evaluating_a_fast_coordinate() {
    let rate = 5.0e19;
    let source = Scalar(
        |_: f64, x: f64| {
            assert!(x.abs() <= 0.02, "trial outside the initial domain at {x}");
            rate
        },
        0.0,
    );
    let mut test = Experiment::new(source, 1e-10, 1e-6, &[0.0], &[vec![0]]);
    for start in [0.0, 2e-9] {
        test.reset(start, &[0.0]);
        let step = test.advance(start + 1e-10).unwrap();
        let dt = step.accepted_time() - start;
        assert!(dt > 0.0);
        let rounding = rate * start * f64::EPSILON;
        assert!((step.accepted_states()[0] - rate * dt).abs() < 1e-6 + rounding);
    }
}

#[test]
fn quadratic_start_preserves_slope_and_respects_a_shortened_host_interval() {
    let mut test = Experiment::new(
        Scalar(|t, _| 4.0 + 0.04 * t, 0.0),
        0.025,
        1e-10,
        &[1.0],
        &[vec![]],
    );
    for start in [0.0, 3.0] {
        test.reset(start, &[1.0]);
        let stop = start + 0.015;
        let step = test.advance(stop).unwrap();
        assert_eq!(step.accepted_time(), stop);
        assert_eq!(test.method.next.order.index(), 2);
        assert_eq!(test.method.history.regular_steps, 1);
        for t in [start, start + 0.003, start + 0.0075, stop] {
            let exact = 1.0 + (t - start) * (4.0 + 0.02 * (t + start));
            assert!((test.sample(t)[0] - exact).abs() < 2e-14);
        }
    }
    assert_eq!(test.work.rejected_steps, 0);
}

#[test]
fn stiff_tracking_limits_the_startup_curvature_without_rejecting_the_grid() {
    let exact = |t: f64| 1.0 + t + t * t;
    // The intermediate rate can take a shorter quadratic step. At the
    // faster rate it would cover less than two first-order steps.
    for (rate, order) in [(5000.0, 2), (100_000.0, 1)] {
        let mut run = Experiment::new(
            Scalar(|t, x| -rate * (x - exact(t)) + 1.0 + 2.0 * t, -rate),
            8e-4,
            1e-10,
            &[1.0],
            &[vec![0]],
        );
        let mut calls = Equations::new(&run.source, &mut run.work);
        run.method
            .restart(
                &mut calls,
                0.0,
                &[1.0],
                run.setup.state_nominals(),
                MeNumericalFailure::Construction,
            )
            .unwrap();
        let step = run.advance(0.01).unwrap();
        let h = step.accepted_time();
        assert_eq!(run.work.rejected_steps, 0, "first accepted spacing {h}");
        assert_eq!(run.method.next.order.index(), order);
        assert_eq!(run.work.jacobian_products, 1);
        for t in [h / 2.0, h] {
            assert!((run.sample(t)[0] - exact(t)).abs() < 1e-6);
        }
    }
}

#[test]
fn a_failed_quadratic_trial_retries_from_the_linear_history() {
    let mut test = Experiment::new(
        Scalar(|t, _| if t > 0.005 { -10.0 } else { 4.0 + 0.04 * t }, 0.0),
        0.025,
        1e-10,
        &[1.0],
        &[vec![]],
    );
    let step = test.advance(0.015).unwrap();
    let t = step.accepted_time();
    assert!(t > 0.0 && t < 0.005);
    assert_eq!(test.work.rejected_steps, 1);
    assert_eq!(test.work.steps, 1);
    assert_eq!(test.method.next.order.index(), 1);
    assert_eq!(test.method.history.regular_steps, 1);
    assert_eq!(test.sample(0.0), [1.0]);
    assert!((step.accepted_states()[0] - (1.0 + 4.0 * t + 0.02 * t * t)).abs() < 1e-7);
}

#[test]
fn native_bdf_initial_step_near_zero_state_can_grow() {
    let time = 0.01333333333333379;
    let initial = 3.31e-11;
    let slope = 72599.85;
    let mut test = scalar(|_, _| slope, 0.0, 1e-3, initial);
    test.reset(time, &[initial]);
    let x = test.finish(time + 0.1);
    assert!((x[0] - (initial + 0.1 * slope)).abs() < 1e-6);
    assert!(test.work.steps < 20);
}

#[test]
fn native_bdf_can_continue_after_a_short_stop_interval() {
    let mut test = scalar(|_, _| 1.0, 0.0, 1e-3, 0.0);
    assert_eq!(test.advance(5e-15).unwrap().accepted_time(), 5e-15);
    assert!((test.finish(1e-3)[0] - 1e-3).abs() < 1e-12);
}

#[test]
fn native_bdf_endpoint_matches_its_continuous_extension() {
    let mut test = scalar(|_, x| -x, -1.0, 1e-4, 1.0);
    let mut prev = 1.0;
    let mut max_order = 0;
    while test.method.history.time < 1.0 {
        let start = test.method.history.time;
        let next = test.advance(1.0).unwrap();
        let end = next.accepted_time();
        assert_eq!(test.sample(start)[0], prev);
        assert_eq!(test.sample(end), next.accepted_states());
        let mid = (start + end) / 2.0;
        assert!((test.sample(mid)[0] - (-mid).exp()).abs() < 2e-5);
        prev = next.accepted_states()[0];
        max_order = max_order.max(test.method.next.order.index());
        assert!(test.work.steps < 300);
    }
    assert!(max_order >= 4);
    assert!(test.method.history.sample(0.0, &mut [0.0]).is_err());
    assert!(test.method.history.sample(1.0, &mut []).is_err());
}

#[test]
fn native_bdf_previous_point_survives_a_close_hard_stop() {
    for extra in 0..5 {
        let mut test = Experiment::new(Oscillator, 1e-4, 1e-6, &[60.0, 15.0], &[vec![1], vec![0]]);
        let mut seen = 0;
        let mut previous = vec![60.0, 15.0];
        loop {
            let start = test.method.history.time;
            let step = test.advance(10.0).unwrap();
            assert_eq!(test.sample(start), previous);
            previous = step.accepted_states().to_vec();
            let high_order = test.method.next.order.index() >= 4;
            if high_order && seen == extra {
                break;
            }
            seen += usize::from(high_order);
            assert!(test.work.steps < 500);
        }
        let time = test.method.history.time;
        let stop = time + 1e-4 * test.method.next.h;
        let next = test.advance(stop).unwrap();
        assert_eq!(next.accepted_time(), stop);
        assert_eq!(test.sample(time), previous);
        assert_eq!(test.sample(stop), next.accepted_states());
        let expected = 60.0 * stop.cos() + 15.0 * stop.sin();
        assert!((test.sample(stop)[0] - expected).abs() < 0.002);
    }
}

#[test]
fn shortened_bdf_step_preserves_the_stiff_voltage_solution() {
    const R: f64 = 3e6;
    const W: f64 = 100.0 * std::f64::consts::PI;
    const L: f64 = 0.1 / W;
    let source = Scalar(|t: f64, x: f64| (100.0 * (W * t).sin() - R * x) / L, -R / L);
    let mut test = Experiment::new(source, 1e-3, 1e-6, &[0.0], &[vec![0]]);
    let t = 0.02;
    let voltage = 100.0 * (W * t).sin() - R * test.finish(t)[0];
    let exact =
        100.0 * W * L * (R * (W * t).cos() + W * L * (W * t).sin() - R * (-R * t / L).exp())
            / (R.powi(2) + (W * L).powi(2));
    assert!(
        (voltage - exact).abs() < 1e-5,
        "voltage {voltage}, expected {exact}"
    );
}

#[test]
fn invalid_structural_columns_fail_before_calling_the_source() {
    let setup = MeNumericalSetup::new(1e-6, 1e-9, vec![1.0], 1, None).unwrap();
    for pattern in [vec![], vec![vec![1]], vec![vec![0], vec![0]]] {
        assert!(Method::new(Settings::new(&setup).unwrap(), &pattern).is_err());
    }
}

#[test]
fn a_smooth_probe_resolves_phase_during_order_changes() {
    let mut run = Experiment::new(Oscillator, 0.01, 1e-6, &[0.4, 0.3], &[vec![1], vec![0]]);
    let end = 2.0;
    while run.method.history.time < end {
        let left = run.method.history.time;
        let right = run.advance(end).unwrap().accepted_time();
        for t in [(left + right) / 2.0, right] {
            let sample = run.sample(t);
            let (sin, cos) = t.sin_cos();
            assert!(
                (sample[0] - (0.4 * cos + 0.3 * sin)).abs() < 1e-6,
                "q at {t}"
            );
            assert!(
                (sample[1] - (0.3 * cos - 0.4 * sin)).abs() < 1e-6,
                "v at {t}"
            );
        }
    }
}

#[test]
fn a_small_excursion_can_raise_order_at_the_growth_ceiling() {
    let mut run = Experiment::new(
        Scalar(|t: f64, _| -1e-3 * t.sin(), 0.0),
        0.001,
        1e-6,
        &[300.0],
        &[vec![]],
    );
    run.advance(1.0).unwrap();
    run.advance(1.0).unwrap();
    assert_eq!(run.method.next.order.index(), 2);
}

struct SaturatingGrowth;

impl Source for SaturatingGrowth {
    fn rhs(&self, _: f64, x: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = 2.0e6 * x[0] * (1.0 - x[0]);
        Ok(())
    }

    fn product(&self, _: f64, x: &[f64], seed: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = 2.0e6 * (1.0 - 2.0 * x[0]) * seed[0];
        Ok(())
    }
}

#[test]
fn native_bdf_resolves_growth_from_below_the_absolute_tolerance() {
    let mut test = Experiment::new(SaturatingGrowth, 1.0e-4, 1.0e-6, &[1.0e-14], &[vec![0]]);
    // A large implicit step damps the small positive seed. Its local
    // error and midpoint residual can both pass on that wrong branch.
    let value = test.finish(1.0e-4)[0];
    assert!((value - 1.0).abs() < 1.0e-5, "final value {value}");
    assert!(test.work.steps < 1000);
}

#[test]
fn exact_equilibrium_does_not_pay_for_an_unexcited_growing_mode() {
    let mut test = Experiment::new(SaturatingGrowth, 1.0, 1.0e-6, &[0.0], &[vec![0]]);
    assert_eq!(test.finish(1.0), [0.0]);
    assert_eq!(test.work.steps, 1);
    assert_eq!(test.work.rejected_steps, 0);
}
