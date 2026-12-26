//! diffsol on the benchmark problems of `benches/solvers/SolverBench.mo`, with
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
use std::time::Instant;

use diffsol::{
    FaerLU, FaerMat, FaerVec, OdeBuilder, OdeEquations, OdeSolverMethod, OdeSolverStopReason,
    VectorHost,
};

type Matrix = FaerMat<f64>;

const ARENSTORF_MU: f64 = 0.012277471;
/// Period of the Arenstorf orbit; the state returns to its start value.
const ARENSTORF_PERIOD: f64 = 17.065_216_560_157_962_558_891_720_624_9;

type JacobianProduct = fn(&[f64], &mut [f64]);

struct Problem {
    x0: Vec<f64>,
    t_end: f64,
    rhs: fn(f64, &[f64], &mut [f64]),
    jacobian_product: Option<JacobianProduct>,
    exact: Option<fn(f64) -> [f64; 2]>,
}

fn problem(name: &str) -> Problem {
    match name {
        "decay" => Problem {
            x0: vec![1.0],
            t_end: 10.0,
            rhs: |_, x, dx| dx[0] = -x[0],
            jacobian_product: Some(|v, out| out[0] = -v[0]),
            exact: None,
        },
        "oscillator" => Problem {
            x0: vec![1.0, 0.0],
            t_end: 10.0,
            rhs: |_, x, dx| {
                dx[0] = x[1];
                dx[1] = -x[0];
            },
            jacobian_product: Some(|v, out| {
                out[0] = v[1];
                out[1] = -v[0];
            }),
            exact: Some(|t| [t.cos(), -t.sin()]),
        },
        "stiff" => Problem {
            x0: vec![1.1, 1.0],
            t_end: 10.0,
            rhs: |t, x, dx| {
                dx[0] = -1000.0 * (x[0] - t.cos()) - t.sin();
                dx[1] = -x[1] + x[0] - t.cos();
            },
            jacobian_product: Some(|v, out| {
                out[0] = -1000.0 * v[0];
                out[1] = v[0] - v[1];
            }),
            exact: Some(|t| {
                [
                    t.cos() + 0.1 * (-1000.0 * t).exp(),
                    (-t).exp() * (1.0 - 0.1 / 999.0 * (-999.0 * t).exp_m1()),
                ]
            }),
        },
        "arenstorf" => Problem {
            x0: vec![0.994, 0.0, 0.0, -2.001_585_106_379_082_5],
            t_end: ARENSTORF_PERIOD,
            rhs: |_, x, dx| {
                let mu = ARENSTORF_MU;
                let nu = 1.0 - mu;
                let d1 = ((x[0] + mu).powi(2) + x[1].powi(2)).powf(1.5);
                let d2 = ((x[0] - nu).powi(2) + x[1].powi(2)).powf(1.5);
                dx[0] = x[2];
                dx[1] = x[3];
                dx[2] = x[0] + 2.0 * x[3] - nu * (x[0] + mu) / d1 - mu * (x[0] - nu) / d2;
                dx[3] = x[1] - 2.0 * x[2] - nu * x[1] / d1 - mu * x[1] / d2;
            },
            jacobian_product: None,
            exact: None,
        },
        "vanderpol" => Problem {
            x0: vec![2.0, 0.0],
            t_end: 20.0,
            rhs: |_, x, dx| {
                dx[0] = x[1];
                dx[1] = (1.0 - x[0] * x[0]) * x[1] - x[0];
            },
            jacobian_product: None,
            exact: None,
        },
        other => panic!("unknown problem {other}"),
    }
}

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
    let evaluate = |x: &FaerVec<f64>, _: &FaerVec<f64>, t, out: &mut FaerVec<f64>| {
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
            "bdf" => run(problem.bdf::<FaerLU<f64>>().expect("bdf"), p),
            "trbdf2" => run(problem.tr_bdf2::<FaerLU<f64>>().expect("trbdf2"), p),
            "esdirk34" => run(problem.esdirk34::<FaerLU<f64>>().expect("esdirk34"), p),
            other => panic!("unknown method {other}"),
        }
    };
    (x, steps, evaluations.get(), max_error)
}

fn run<'a, E, S>(mut solver: S, problem: &Problem) -> (Vec<f64>, usize, Option<f64>)
where
    E: OdeEquations<T = f64, V = FaerVec<f64>> + 'a,
    S: OdeSolverMethod<'a, E>,
{
    let endpoint = [problem.t_end];
    let checkpoints: &[f64] = if problem.exact.is_some() {
        &[0.001, 0.01, 0.1, 1.0, 5.0, 10.0]
    } else {
        &endpoint
    };
    let mut steps = 0;
    let mut max_error = 0.0_f64;
    for &time in checkpoints {
        solver.set_stop_time(time).expect("stop time");
        loop {
            steps += 1;
            match solver.step().expect("step") {
                OdeSolverStopReason::TstopReached => break,
                OdeSolverStopReason::InternalTimestep => {}
                OdeSolverStopReason::RootFound(..) => unreachable!("no roots"),
            }
        }
        if let Some(exact) = problem.exact {
            for (got, expected) in solver.state().y.as_slice().iter().zip(exact(time)) {
                max_error = max_error.max((got - expected).abs());
            }
        }
    }
    (
        solver.state().y.as_slice().to_vec(),
        steps,
        problem.exact.map(|_| max_error),
    )
}

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let (name, method, rtol, repeats) = match args.as_slice() {
        [_, name, method, rtol] => (name, method, rtol, "1"),
        [_, name, method, rtol, repeats] => (name, method, rtol, repeats.as_str()),
        _ => panic!("usage: solver_bench <problem> <method> <rtol> [repeats]"),
    };
    let rtol: f64 = rtol.parse().expect("rtol");
    let repeats: usize = repeats.parse().expect("repeats");
    assert!(repeats >= 1, "repeats must be positive");
    let p = problem(name);
    // One sample is `repeats` whole solves, each accumulated into the reported
    // end state, as the Modelica bench does.
    let sample = || {
        let mut total = vec![0.0; p.x0.len()];
        let (mut steps, mut evaluations) = (0, 0);
        let mut max_error = None;
        for _ in 0..repeats {
            let (x, solve_steps, solve_evaluations, error) = solve(&p, method, rtol);
            max_error = error;
            total
                .iter_mut()
                .zip(&x)
                .for_each(|(sum, value)| *sum += value);
            steps += solve_steps;
            evaluations += solve_evaluations;
        }
        let mean = total
            .iter()
            .map(|sum| sum / repeats as f64)
            .collect::<Vec<_>>();
        (mean, steps / repeats, evaluations / repeats, max_error)
    };
    let _ = sample();
    let mut seconds = Vec::with_capacity(5);
    let mut last = None;
    for _ in 0..5 {
        let start = Instant::now();
        let result = sample();
        seconds.push(start.elapsed().as_secs_f64());
        last = Some(result);
    }
    let (x, steps, evaluations, max_error) = last.expect("five samples");
    let max_error = max_error.map_or("null".to_owned(), |error| format!("{error:e}"));
    let best = seconds.iter().copied().fold(f64::INFINITY, f64::min);
    let worst = seconds.iter().copied().fold(0.0, f64::max);
    println!(
        "{{\"problem\":\"{name}\",\"method\":\"diffsol {method}\",\"rtol\":{rtol:e},\"repeats\":{repeats},\"x\":{x:?},\"steps\":{steps},\"f\":{evaluations},\"max_error\":{max_error},\"best_seconds\":{best:e},\"worst_seconds\":{worst:e}}}"
    );
}
