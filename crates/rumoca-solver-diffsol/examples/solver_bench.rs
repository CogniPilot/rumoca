//! diffsol on the benchmark problems of `benches/solvers/SolverBench.mo`, with
//! the same right-hand sides, start values and end times.
//!
//! `cargo run --release -p rumoca-solver-diffsol --example solver_bench --
//! <problem> <method> <rtol> [repeats]` prints one JSON line: the end state,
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

struct Problem {
    x0: Vec<f64>,
    t_end: f64,
    rhs: fn(&[f64], &mut [f64]),
}

fn problem(name: &str) -> Problem {
    match name {
        "decay" => Problem {
            x0: vec![1.0],
            t_end: 10.0,
            rhs: |x, dx| dx[0] = -x[0],
        },
        "oscillator" => Problem {
            x0: vec![1.0, 0.0],
            t_end: 10.0,
            rhs: |x, dx| {
                dx[0] = x[1];
                dx[1] = -x[0];
            },
        },
        "arenstorf" => Problem {
            x0: vec![0.994, 0.0, 0.0, -2.001_585_106_379_082_5],
            t_end: ARENSTORF_PERIOD,
            rhs: |x, dx| {
                let mu = ARENSTORF_MU;
                let nu = 1.0 - mu;
                let d1 = ((x[0] + mu).powi(2) + x[1].powi(2)).powf(1.5);
                let d2 = ((x[0] - nu).powi(2) + x[1].powi(2)).powf(1.5);
                dx[0] = x[2];
                dx[1] = x[3];
                dx[2] = x[0] + 2.0 * x[3] - nu * (x[0] + mu) / d1 - mu * (x[0] - nu) / d2;
                dx[3] = x[1] - 2.0 * x[2] - nu * x[1] / d1 - mu * x[1] / d2;
            },
        },
        "vanderpol" => Problem {
            x0: vec![2.0, 0.0],
            t_end: 20.0,
            rhs: |x, dx| {
                dx[0] = x[1];
                dx[1] = (1.0 - x[0] * x[0]) * x[1] - x[0];
            },
        },
        other => panic!("unknown problem {other}"),
    }
}

/// One solve: the end state, accepted steps and right-hand side evaluations.
fn solve(p: &Problem, method: &str, rtol: f64) -> (Vec<f64>, usize, usize) {
    let n = p.x0.len();
    let evaluations = Cell::new(0usize);
    let rhs = p.rhs;
    let x0 = p.x0.clone();
    let problem = OdeBuilder::<Matrix>::new()
        .rtol(rtol)
        .atol(vec![rtol; n])
        .rhs_implicit(
            |x, _p, _t, out| {
                evaluations.set(evaluations.get() + 1);
                rhs(x.as_slice(), out.as_mut_slice());
            },
            // J·v by central difference; the explicit method never calls it.
            move |x, _p, _t, v, out| {
                let h = 1e-7;
                let xs = x.as_slice();
                let vs = v.as_slice();
                let xp: Vec<f64> = xs.iter().zip(vs).map(|(a, b)| a + h * b).collect();
                let xm: Vec<f64> = xs.iter().zip(vs).map(|(a, b)| a - h * b).collect();
                let mut plus = vec![0.0; xs.len()];
                let mut minus = vec![0.0; xs.len()];
                rhs(&xp, &mut plus);
                rhs(&xm, &mut minus);
                for (o, (a, b)) in out.as_mut_slice().iter_mut().zip(plus.iter().zip(&minus)) {
                    *o = (a - b) / (2.0 * h);
                }
            },
        )
        .init(
            move |_p, _t, out| out.as_mut_slice().copy_from_slice(&x0),
            n,
        )
        .build()
        .expect("problem");
    let (x, steps) = match method {
        "tsit45" => run(problem.tsit45().expect("tsit45"), p.t_end),
        "bdf" => run(problem.bdf::<FaerLU<f64>>().expect("bdf"), p.t_end),
        "esdirk34" => run(
            problem.esdirk34::<FaerLU<f64>>().expect("esdirk34"),
            p.t_end,
        ),
        "tr_bdf2" => run(problem.tr_bdf2::<FaerLU<f64>>().expect("tr_bdf2"), p.t_end),
        other => panic!("unknown method {other}"),
    };
    (x, steps, evaluations.get())
}

fn run<'a, E, S>(mut solver: S, t_end: f64) -> (Vec<f64>, usize)
where
    E: OdeEquations<T = f64, V = FaerVec<f64>> + 'a,
    S: OdeSolverMethod<'a, E>,
{
    solver.set_stop_time(t_end).expect("stop time");
    let mut steps = 0;
    loop {
        steps += 1;
        match solver.step().expect("step") {
            OdeSolverStopReason::TstopReached => break,
            OdeSolverStopReason::InternalTimestep => {}
            OdeSolverStopReason::RootFound(..) => unreachable!("no roots"),
        }
    }
    (solver.state().y.as_slice().to_vec(), steps)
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
        for _ in 0..repeats {
            let (x, solve_steps, solve_evaluations) = solve(&p, method, rtol);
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
        (mean, steps / repeats, evaluations / repeats)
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
    let (x, steps, evaluations) = last.expect("five samples");
    let best = seconds.iter().copied().fold(f64::INFINITY, f64::min);
    let worst = seconds.iter().copied().fold(0.0, f64::max);
    println!(
        "{{\"problem\":\"{name}\",\"method\":\"diffsol {method}\",\"rtol\":{rtol:e},\"repeats\":{repeats},\"x\":{x:?},\"steps\":{steps},\"f\":{evaluations},\"best_seconds\":{best:e},\"worst_seconds\":{worst:e}}}"
    );
}
