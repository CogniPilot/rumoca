use super::{
    MeIntegrationError, accepted_step_roundoff,
    equations::{Failure, Source, Trial},
    tests::{Experiment, Scalar},
};

#[test]
fn rapid_decay_resolves_the_whole_extension_after_each_restart() {
    let lambda = -500_000.0;
    let mut run = Experiment::new(
        Scalar(|_, x| lambda * x, lambda),
        0.01,
        1e-10,
        &[1.0],
        &[vec![0]],
    );
    for (start, amplitude) in [(0.0, 1.0), (0.05, -0.25), (0.1, 0.002)] {
        run.reset(start, &[amplitude]);
        let until = start + 0.05;
        let before = run.work.rhs_evaluations;
        while run.method.history.time < until {
            let left = run.method.history.time;
            let step = run.advance(until).unwrap();
            let right = step.accepted_time();
            assert!(right <= until);
            assert_eq!(step.accepted_states(), run.sample(right));
            for fraction in [0.0, 0.1, 0.35, 0.5, 0.73, 1.0] {
                let t = left + fraction * (right - left);
                let want = amplitude * (lambda * (t - start)).exp();
                let got = run.sample(t)[0];
                assert!(
                    (got - want).abs() < 2e-10 + 2e-6 * want.abs(),
                    "t={t}, got {got}, expected {want}"
                );
            }
        }
        let work = run.work.rhs_evaluations - before;
        assert!(work < 100, "{work} RHS evaluations after reset");
    }
}

struct Cascade;

impl Source for Cascade {
    fn rhs(&self, _: f64, state: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = -500_000.0 * state[0];
        out[1] = 500_000.0 * (state[0] - state[1]);
        Ok(())
    }

    fn product(&self, time: f64, _: &[f64], seed: &[f64], out: &mut [f64]) -> Trial<()> {
        self.rhs(time, seed, out)
    }
}

#[test]
fn a_nearby_stop_leaves_too_little_time_to_amortize_a_decay_trial() {
    // The layer has a 2 us time constant. Even its large Euler defect
    // should not trigger a speculative callback at the 1.8 us boundary.
    let mut run = Experiment::new(
        Scalar(
            |time, state| {
                assert!(time < 1.8e-6);
                -500_000.0 * state
            },
            -500_000.0,
        ),
        0.01,
        1e-10,
        &[1.0],
        &[vec![0]],
    );
    let first = run.advance(1.8e-6).unwrap();
    assert!(first.accepted_time() < 1.8e-6);
    assert!(!run.method.history.has_series());
}

#[test]
fn coupled_decay_honors_a_short_hard_stop_and_drops_the_series_on_reset() {
    let mut run = Experiment::new(Cascade, 0.01, 1e-10, &[1.0, 0.0], &[vec![0, 1], vec![1]]);
    let stop = 5e-6;
    let step = run.advance(stop).unwrap();
    assert_eq!(step.accepted_time(), stop);
    assert!(run.method.history.has_series());
    assert_eq!(run.method.history.regular_steps, 0);
    for t in [0.0, 1e-6, 2e-6, 4e-6, stop] {
        let u = 500_000.0 * t;
        let point = run.sample(t);
        assert!((point[0] - (-u).exp()).abs() < 1e-7);
        assert!((point[1] - u * (-u).exp()).abs() < 1e-7);
    }
    run.reset(stop, &[0.0, 0.0]);
    assert!(!run.method.history.has_series());
    assert_eq!(run.finish(0.1), [0.0, 0.0]);
}

struct Perturbed {
    after: f64,
    failure: Option<Failure>,
}

impl Source for Perturbed {
    fn rhs(&self, time: f64, state: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = -500_000.0 * state[0];
        if time >= self.after {
            if let Some(error) = self.failure {
                return Err(error);
            }
            out[0] += 1e5;
        }
        Ok(())
    }

    fn product(&self, _: f64, _: &[f64], seed: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = -500_000.0 * seed[0];
        Ok(())
    }
}

fn switched(after: f64, failure: Option<Failure>) -> Experiment<Perturbed> {
    Experiment::new(
        Perturbed { after, failure },
        0.01,
        1e-10,
        &[1.0],
        &[vec![0]],
    )
}

#[test]
fn a_failed_midpoint_or_endpoint_returns_to_the_original_first_order_proposal() {
    for (after, failure) in [
        (5e-6, None),
        (9e-6, None),
        (5e-6, Some(Failure::NonFinite)),
        (9e-6, Some(Failure::Discard(9e-6))),
    ] {
        let mut run = switched(after, failure);
        let next = run.advance(0.01).unwrap();
        assert!(next.accepted_time() < after);
        assert_eq!(run.work.rejected_steps, 1);
        assert_eq!(run.sample(0.0), [1.0]);
        assert!(!run.method.history.has_series());
    }
}

#[test]
fn a_terminal_derivative_refusal_does_not_retry_or_replace_the_last_extension() {
    let mut run = switched(21e-6, Some(Failure::Refused));
    let start = run.advance(0.01).unwrap().accepted_time();
    assert!(run.method.history.has_series());
    let left = run.sample(start * 0.5);
    assert!(matches!(
        run.advance(0.01),
        Err(MeIntegrationError::DerivativeRefused)
    ));
    assert_eq!(run.work.steps, 1);
    assert_eq!(run.method.history.time, start);
    assert_eq!(run.sample(start * 0.5), left);
}

#[test]
fn a_rejected_continuation_keeps_the_last_endpoint_as_the_next_bdf_origin() {
    let mut run = switched(17e-6, None);
    let first = run.advance(0.01).unwrap();
    assert!(run.method.history.has_series());
    let next = run.advance(0.01).unwrap();
    assert!(!run.method.history.has_series());
    assert!(next.accepted_time() < 17e-6);
    assert_eq!(run.sample(first.accepted_time()), first.accepted_states());
    assert_eq!(run.method.history.regular_steps, 1);
}

#[test]
fn an_unresolved_series_tail_requires_bdf_even_for_an_affine_equation() {
    let mut run = Experiment::new(
        Scalar(|_, x| -500_000.0 * x, -500_000.0),
        0.01,
        1e-10,
        &[1e6],
        &[vec![0]],
    );
    let step = run.advance(0.01).unwrap();
    assert!(!run.method.history.has_series());
    assert!(step.accepted_time() < 1e-6);
    assert_eq!(run.work.rejected_steps, 1);
}

#[test]
fn a_probe_inconsistent_with_the_jacobian_does_not_attempt_a_long_extrapolation() {
    // The forward Euler probe takes 20 ns. A longer speculative request
    // would cross the component's time boundary and cause a fatal refusal.
    let mut run = Experiment::new(
        Scalar(
            |t, x| {
                assert!(t < 1e-6);
                -500_000.0 * x + 1e9 * t
            },
            -500_000.0,
        ),
        0.01,
        1e-10,
        &[1.0],
        &[vec![0]],
    );
    run.advance(0.01).unwrap();
    assert!(!run.method.history.has_series());
}

struct DampedOscillator;

impl Source for DampedOscillator {
    fn rhs(&self, t: f64, x: &[f64], out: &mut [f64]) -> Trial<()> {
        self.product(t, x, x, out)?;
        out[0] += 1.0;
        Ok(())
    }

    fn product(&self, _: f64, _: &[f64], v: &[f64], out: &mut [f64]) -> Trial<()> {
        out[0] = -1e4 * v[0] - 1e9 * v[1];
        out[1] = v[0];
        Ok(())
    }
}

#[test]
fn a_fast_oscillator_starting_from_rest_preserves_the_initial_tangent() {
    let mut run = oscillator();
    for start in [0.0, 0.1] {
        run.reset(start, &[0.0; 2]);
        let end = start + 0.01;
        run.advance(end).unwrap();
        // Initial velocity is zero and acceleration is one. A straight
        // chord gives the displacement a spurious nonzero initial slope,
        // even when the endpoint is within the absolute tolerance.
        let dt = 1e-10;
        let displacement = run.sample(start + dt)[1];
        assert!(
            (displacement / (dt * dt) - 0.5).abs() < 0.01,
            "{displacement:e}"
        );
    }
}

fn oscillator() -> Experiment<DampedOscillator> {
    Experiment::new(
        DampedOscillator,
        0.01,
        1e-8,
        &[0.0; 2],
        &[vec![0, 1], vec![0]],
    )
}

#[test]
fn growing_the_grid_after_a_rapid_restart_does_not_cross_the_restart() {
    let mut run = oscillator();
    let restart = 0.1;
    run.reset(restart, &[0.0; 2]);
    let end = restart + 0.01;
    let mut grew = false;
    for _ in 0..24 {
        let t = run.method.history.time;
        let accepted = run.advance(end).unwrap().accepted_time();
        let next = run.method.next;
        let roundoff = accepted_step_roundoff(t, accepted - t);
        if next.h > accepted - t + roundoff {
            grew = true;
            let oldest = accepted - next.order.index() as f64 * next.h;
            assert!(oldest >= restart - roundoff);
        }
    }
    assert!(grew);
}

#[test]
fn an_expanding_mode_never_uses_the_decay_grid() {
    let mut run = Experiment::new(
        Scalar(|_, x| 500_000.0 * x, 500_000.0),
        0.01,
        1e-10,
        &[1.0],
        &[vec![0]],
    );
    let step = run.advance(0.01).unwrap();
    assert!(step.accepted_states()[0] > 1.0);
    assert!(!run.method.history.has_series());
    assert_eq!(run.work.rejected_steps, 0);
}
