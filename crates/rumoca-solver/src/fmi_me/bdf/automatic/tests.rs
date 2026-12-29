use std::{cell::Cell, rc::Rc};

use crate::fmi_me::{
    MeWorkCounts, MeWorkCountsSink,
    ode_driver::{ContinuousOde, DenseOdeJacobian, OdeDriveError, OdeRun, integrate_ode},
};

use crate::fmi_me::bdf::{automatic_integrator, model_exchange_integrator_with_work_counts};

// cos(t) is the exact solution for all choices of the attracting rate.
struct Tracking {
    rate: fn(f64) -> f64,
    jacobian: DenseOdeJacobian,
    evaluations: Cell<u64>,
    products: Rc<Cell<u64>>,
    refuse_after: f64,
}

impl Tracking {
    fn new(rate: fn(f64) -> f64) -> Self {
        let products = Rc::new(Cell::new(0));
        let counter = Rc::clone(&products);
        let jacobian = DenseOdeJacobian::new(1, move |time, _, seed, out| {
            counter.set(counter.get() + 1);
            out[0] = -rate(time) * seed[0];
            Ok(())
        })
        .unwrap();
        Self {
            rate,
            jacobian,
            products,
            evaluations: Cell::new(0),
            refuse_after: f64::INFINITY,
        }
    }
}

impl ContinuousOde for Tracking {
    fn width(&self) -> usize {
        1
    }

    fn derivatives_into(&self, time: f64, state: &[f64], out: &mut [f64]) -> Result<(), String> {
        self.evaluations.set(self.evaluations.get() + 1);
        if time > self.refuse_after {
            return Err("tracking component refused the trial".to_owned());
        }
        out[0] = -(self.rate)(time) * (state[0] - time.cos()) - time.sin();
        Ok(())
    }

    fn jacobian(&self) -> Option<&DenseOdeJacobian> {
        Some(&self.jacobian)
    }
}

fn run(
    system: Rc<Tracking>,
    end: f64,
    automatic: bool,
) -> Result<(MeWorkCounts, Vec<(f64, f64)>), OdeDriveError> {
    let config = OdeRun {
        relative_tolerance: 1e-6,
        absolute_tolerance: 1e-9,
        nominals: vec![1.0],
        initial_step: Some(0.001),
        t_start: 0.0,
        t_end: end,
        initial_state: vec![1.0],
        breakpoints: Vec::new(),
        extension_order_limit: None,
    };
    let sink = MeWorkCountsSink::new();
    let mut samples = Vec::new();
    let build = if automatic {
        automatic_integrator
    } else {
        model_exchange_integrator_with_work_counts
    };
    integrate_ode(
        system.clone(),
        &config,
        &|setup| build(setup, None, Some(sink.clone())),
        |step| {
            for t in [
                step.start_time(),
                f64::midpoint(step.start_time(), step.end_time()),
                step.end_time(),
            ] {
                let mut value = [0.0];
                step.sample(t, &mut value).map_err(|e| e.to_string())?;
                assert!(
                    (value[0] - t.cos()).abs() < 1e-5,
                    "error at {t} for {value:?}"
                );
                samples.push((t, value[0]));
            }
            Ok(())
        },
    )?;
    let counts = sink.get().unwrap();
    assert_eq!(counts.rhs_evaluations, system.evaluations.get());
    assert_eq!(counts.jacobian_products, system.products.get());
    Ok((counts, samples))
}

#[test]
fn one_explicit_step_uses_the_existing_slope_and_capability_product() {
    let (counts, _) = run(Rc::new(Tracking::new(|_| 0.5)), 0.001, true).unwrap();
    assert_eq!(counts.steps, 1);
    assert_eq!(counts.explicit_steps, 1);
    assert_eq!(counts.rhs_evaluations, 7);
    assert_eq!(counts.jacobian_products, 1);
    assert_eq!(counts.factorizations, 0);
}

#[test]
fn fast_initial_linearization_preserves_every_bdf_sample_and_call() {
    let system = || Rc::new(Tracking::new(|_| 10_000.0));
    let fixed = run(system(), 0.25, false).unwrap();
    assert_eq!(fixed.0.explicit_steps, 0);
    assert_eq!(run(system(), 0.25, true).unwrap(), fixed);
}

#[test]
fn a_growing_rate_switches_on_the_same_trajectory_with_native_sampling() {
    let system = Rc::new(Tracking::new(|t| 1.0 + 1e4 * t * t));
    let (counts, _) = run(system, 1.0, true).unwrap();
    assert!(counts.explicit_steps > 0);
    assert!(counts.explicit_steps < counts.steps, "{counts:?}");
    assert!(counts.factorizations > 0);
}

#[test]
fn explicit_refusal_cannot_restart_the_trajectory_on_bdf() {
    let mut system = Tracking::new(|_| 0.5);
    system.refuse_after = 0.0;
    let system = Rc::new(system);
    let error = run(Rc::clone(&system), 0.1, true).unwrap_err();
    assert!(
        error.to_string().contains("tracking component refused"),
        "{error}"
    );
    assert_eq!(system.evaluations.get(), 2);
    assert_eq!(system.products.get(), 1);
}
