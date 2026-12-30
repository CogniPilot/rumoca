//! diffsol on the benchmark problems of `examples/benchmarks/solvers/SolverBench.mo`, with
//! the same right-hand sides, start values and end times.
//!
//! Built only by `cargo xtask verify solver-benchmark`. The runner supplies
//! `<problem> <method> <rtol> [repeats]`. Each JSON line reports the end state,
//! accepted steps, right-hand side evaluations, and the best and worst of 5 hot
//! samples after one warm-up. A sample is `repeats` whole solves, each
//! accumulated into the reported mean end state, exactly as the Modelica
//! bench's `repeats`. Each solve steps to the end time without storing output,
//! as the Modelica side does.

use std::cell::Cell;

use diffsol::{
    NalgebraLU, NalgebraMat, NalgebraVec, OdeBuilder, OdeEquations, OdeSolverMethod,
    OdeSolverStopReason, VectorHost,
};

type Matrix = NalgebraMat<f64>;

mod workload;

use workload::Problem;

/// One solve: the end state, accepted steps and right-hand side evaluations.
fn solve(p: &Problem, method: &str, rtol: f64) -> (Vec<f64>, usize, usize, Option<f64>) {
    let n = p.x0.len();
    let evaluations = Cell::new(0usize);
    let rhs = p.rhs;
    let x0 = p.x0.clone();
    let builder = OdeBuilder::<Matrix>::new()
        .rtol(rtol)
        .atol(vec![rtol; n])
        .h0(p.t_end * 1e-3)
        .init(
            move |_p, _t, out| out.as_mut_slice().copy_from_slice(&x0),
            n,
        );
    let evaluate = |x: &NalgebraVec<f64>, _: &NalgebraVec<f64>, t, out: &mut NalgebraVec<f64>| {
        evaluations.set(evaluations.get() + 1);
        rhs(t, x.as_slice(), out.as_mut_slice());
    };
    let (x, steps, max_error) = if method == "tsit45" {
        let problem = builder.rhs(evaluate).build().expect("explicit problem");
        run(problem.tsit45().expect("tsit45"), p)
    } else {
        let jacobian = p
            .jacobian_product
            .expect("analytic Jacobian for implicit benchmark");
        let problem = builder
            .rhs_implicit(evaluate, |_, _, _, v, out| {
                jacobian(v.as_slice(), out.as_mut_slice())
            })
            .build()
            .expect("implicit problem");
        match method {
            "bdf" => run(problem.bdf::<NalgebraLU<f64>>().expect("bdf"), p),
            "trbdf2" => run(problem.tr_bdf2::<NalgebraLU<f64>>().expect("trbdf2"), p),
            "esdirk34" => run(problem.esdirk34::<NalgebraLU<f64>>().expect("esdirk34"), p),
            other => panic!("unknown method {other}"),
        }
    };
    (x, steps, evaluations.get(), max_error)
}

fn run<'a, E, S>(mut solver: S, problem: &Problem) -> (Vec<f64>, usize, Option<f64>)
where
    E: OdeEquations<T = f64, V = NalgebraVec<f64>> + 'a,
    S: OdeSolverMethod<'a, E>,
{
    let endpoint = [problem.t_end];
    let checkpoints: &[f64] = if problem.exact.is_some() {
        &workload::CHECKPOINTS
    } else {
        &endpoint
    };
    let mut steps = 0;
    let mut max_error = 0.0_f64;
    for (index, &time) in checkpoints.iter().enumerate() {
        solver.set_stop_time(time).expect("stop time");
        loop {
            steps += 1;
            match solver.step().expect("step") {
                OdeSolverStopReason::TstopReached => break,
                OdeSolverStopReason::InternalTimestep => {}
                OdeSolverStopReason::RootFound(..) => unreachable!("no roots"),
            }
        }
        if problem.exact.is_some() {
            max_error = max_error.max(problem.checkpoint_error(index, solver.state().y.as_slice()));
        }
    }
    (
        solver.state().y.as_slice().to_vec(),
        steps,
        problem.exact.as_ref().map(|_| max_error),
    )
}

fn main() {
    workload::run("diffsol", solve);
}
