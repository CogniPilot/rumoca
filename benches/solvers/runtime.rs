//! Run the production BDF plugin through the same checked standalone ODE host
//! as other continuous, event-free systems.

mod workload;

use rumoca_solver::fmi_me::{
    MeWorkCountsSink,
    ode_driver::{ContinuousOde, DenseOdeJacobian, OdeRun, integrate_ode},
};
use std::rc::Rc;
use workload::{CHECKPOINTS, Measurement, Problem};

struct System {
    rhs: fn(f64, &[f64], &mut [f64]),
    jacobian: DenseOdeJacobian,
}

impl ContinuousOde for System {
    fn width(&self) -> usize {
        2
    }

    fn derivatives_into(&self, t: f64, x: &[f64], out: &mut [f64]) -> Result<(), String> {
        (self.rhs)(t, x, out);
        Ok(())
    }

    fn jacobian(&self) -> Option<&DenseOdeJacobian> {
        Some(&self.jacobian)
    }
}

fn solve(p: &Problem, method: &str, rtol: f64) -> Measurement {
    assert_eq!(method, "bdf");
    let exact = p.exact.expect("problem with an analytic solution");
    let product = p.jacobian_product.expect("analytic state Jacobian");
    let jacobian = DenseOdeJacobian::new(p.x0.len(), move |_, _, seed, out| {
        product(seed, out);
        Ok(())
    })
    .unwrap();
    let system = Rc::new(System {
        rhs: p.rhs,
        jacobian,
    });
    let run = OdeRun {
        relative_tolerance: rtol,
        absolute_tolerance: rtol,
        nominals: vec![1.0; p.x0.len()],
        initial_step: Some(p.t_end * 1e-3),
        t_start: 0.0,
        t_end: p.t_end,
        initial_state: p.x0.clone(),
        breakpoints: CHECKPOINTS[..CHECKPOINTS.len() - 1].to_vec(),
        extension_order_limit: None,
    };
    let work = MeWorkCountsSink::new();
    let mut x = p.x0.clone();
    let mut max_error = 0.0_f64;
    let mut checkpoint = 0;
    integrate_ode(
        system,
        &run,
        &|setup| {
            rumoca_solver_bdf::model_exchange_integrator_with_work_counts(
                setup,
                None,
                Some(work.clone()),
            )
        },
        |interval| {
            if interval.end_time() == CHECKPOINTS[checkpoint] {
                x.copy_from_slice(interval.end_state());
                for (&got, want) in x.iter().zip(exact(interval.end_time())) {
                    max_error = max_error.max((got - want).abs());
                }
                checkpoint += 1;
            }
            Ok(())
        },
    )
    .expect("integrate benchmark problem");
    assert_eq!(checkpoint, CHECKPOINTS.len());
    let work = work.get().expect("BDF work counts");
    (
        x,
        work.steps as usize,
        work.rhs_evaluations as usize,
        Some(max_error),
    )
}

fn main() {
    workload::run("Rumoca runtime", solve);
}
