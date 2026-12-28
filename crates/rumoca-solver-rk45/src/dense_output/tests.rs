use super::*;
use rumoca_solver::fmi_me::ode_driver::{ContinuousOde, OdeRun, integrate_ode};
use std::{cell::Cell, rc::Rc};

struct StartingJump;

impl ContinuousOde for StartingJump {
    fn width(&self) -> usize {
        1
    }

    fn derivatives_into(&self, t: f64, _: &[f64], out: &mut [f64]) -> Result<(), String> {
        out[0] = if t == 0.0 { 2.0 } else { 1.0 };
        Ok(())
    }
}

#[test]
fn a_jump_below_the_embedded_error_threshold_still_resolves_the_endpoint() {
    // At h=0.0005 the embedded difference is 6.16e-7 while the
    // contribution from the isolated rate at zero is 4.56e-5.
    let run = OdeRun {
        relative_tolerance: 1e-6,
        absolute_tolerance: 1e-6,
        nominals: vec![1.0],
        initial_step: Some(0.0005),
        t_start: 0.0,
        t_end: 1.0,
        initial_state: vec![0.0],
        breakpoints: Vec::new(),
        extension_order_limit: None,
    };
    integrate_ode(
        Rc::new(StartingJump),
        &run,
        &crate::me_integrator::model_exchange_integrator,
        |interval| {
            let error = (interval.end_state()[0] - interval.end_time()).abs();
            assert!(error <= run.absolute_tolerance, "error = {error}");
            Ok(())
        },
    )
    .unwrap();
}

#[derive(Default)]
struct Quintic(Cell<usize>);

impl ContinuousOde for Quintic {
    fn width(&self) -> usize {
        1
    }

    fn derivatives_into(&self, t: f64, _: &[f64], out: &mut [f64]) -> Result<(), String> {
        self.0.set(self.0.get() + 1);
        out[0] = 5.0 * t.powi(4);
        Ok(())
    }
}

#[test]
fn accepted_step_history_improves_samples_without_more_derivative_requests() {
    let system = Rc::new(Quintic::default());
    let run = OdeRun {
        relative_tolerance: 1e-3,
        absolute_tolerance: 1e-2,
        nominals: vec![1.0],
        initial_step: Some(1.0),
        t_start: 0.0,
        t_end: 2.0,
        initial_state: vec![0.0],
        breakpoints: Vec::new(),
        extension_order_limit: None,
    };
    let mut samples = Vec::new();
    integrate_ode(
        system.clone(),
        &run,
        &crate::me_integrator::model_exchange_integrator,
        |interval| {
            let mut value = [0.0];
            let t = interval.start_time() + 0.25;
            interval.sample(t, &mut value).map_err(|e| e.to_string())?;
            samples.push(value[0]);
            Ok(())
        },
    )
    .unwrap();
    assert_eq!(samples.len(), 2);
    assert!((samples[1] - 1.25_f64.powi(5)).abs() < 1e-13);
    assert_eq!(system.0.get(), 7 + 6);
}

fn quintic(start: f64, step: f64, previous: Option<&Dopri5DenseOutput>) -> Dopri5DenseOutput {
    // y(t) = t^5 has exact fifth-order endpoints, but is outside
    // the space of the single-interval quartic.
    let stages =
        [0.0, 0.2, 0.3, 0.8, 8.0 / 9.0, 1.0, 1.0].map(|c| [5.0 * (start + c * step).powi(4)]);
    Dopri5DenseOutput::new(
        start,
        step,
        &[start.powi(5)],
        stages.each_ref().map(|stage| stage.as_slice()),
        previous,
    )
    .unwrap()
}

#[test]
fn two_adjacent_steps_reproduce_a_quintic_on_unequal_grids() {
    let single = quintic(0.0, 1.0, None);
    assert!((single.evaluate(0.25).unwrap()[0] - 0.25_f64.powi(5)).abs() > 1e-4);
    for width in [0.5, 0.75, 1.0, 1.5, 2.0] {
        let previous = quintic(-width, width, None);
        let dense = quintic(0.0, 1.0, Some(&previous));
        for time in [0.0, 0.125, 0.25, 0.5, 0.625, 0.875, 1.0] {
            let value = dense.evaluate(time).unwrap()[0];
            assert!(
                (value - time.powi(5)).abs() < 1e-13,
                "{width} {time} {value}"
            );
        }
    }
}

#[test]
fn separated_or_disparate_steps_keep_the_single_step_extension() {
    let single = quintic(0.0, 1.0, None);
    for (start, width) in [(-2.0, 1.0), (-0.25, 0.25), (-3.0, 3.0)] {
        let previous = quintic(start, width, None);
        let dense = quintic(0.0, 1.0, Some(&previous));
        assert_eq!(dense.polynomial, single.polynomial);
    }
}

#[test]
fn dense_output_matches_constant_derivative_throughout_step() {
    let stages = [
        [2.0_f64],
        [2.0_f64],
        [2.0_f64],
        [2.0_f64],
        [2.0_f64],
        [2.0_f64],
        [2.0_f64],
    ];
    let dense = Dopri5DenseOutput::new(
        1.0,
        0.5,
        &[3.0],
        stages.each_ref().map(|stage| stage.as_slice()),
        None,
    )
    .expect("valid dense output");

    assert!((dense.evaluate(1.0).unwrap()[0] - 3.0).abs() < 1.0e-14);
    assert!((dense.evaluate(1.25).unwrap()[0] - 3.5).abs() < 1.0e-14);
    assert!((dense.evaluate(1.5).unwrap()[0] - 4.0).abs() < 1.0e-14);
}

#[test]
fn dense_output_endpoint_matches_dopri5_fifth_order_weights() {
    let stages = [
        [1.0_f64],
        [2.0_f64],
        [3.0_f64],
        [4.0_f64],
        [5.0_f64],
        [6.0_f64],
        [7.0_f64],
    ];
    let step = 0.25;
    let dense = Dopri5DenseOutput::new(
        0.0,
        step,
        &[2.0],
        stages.each_ref().map(|stage| stage.as_slice()),
        None,
    )
    .expect("valid dense output");
    let expected = 2.0
        + step
            * (35.0 / 384.0 * stages[0][0]
                + 500.0 / 1113.0 * stages[2][0]
                + 125.0 / 192.0 * stages[3][0]
                - 2187.0 / 6784.0 * stages[4][0]
                + 11.0 / 84.0 * stages[5][0]);

    assert!((dense.evaluate(step).unwrap()[0] - expected).abs() < 1.0e-13);
}
