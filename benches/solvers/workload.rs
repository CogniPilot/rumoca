//! Matched initial states, analytic derivatives, checkpoints and sampling
//! for both Rust executables in the solver comparison.

use std::time::Instant;

#[rustfmt::skip]
mod heat;

pub(super) const CHECKPOINTS: [f64; 6] = [0.001, 0.01, 0.1, 1.0, 5.0, 10.0];

const ARENSTORF_MU: f64 = 0.012277471;
/// Period of the Arenstorf orbit; the state returns to its start value.
const ARENSTORF_PERIOD: f64 = 17.065_216_560_157_964;

type JacobianProduct = fn(&[f64], &mut [f64]);

pub(super) struct Problem {
    pub(super) x0: Vec<f64>,
    pub(super) t_end: f64,
    pub(super) rhs: fn(f64, &[f64], &mut [f64]),
    pub(super) jacobian_product: Option<JacobianProduct>,
    /// Compute references once, outside both timed solver loops.
    pub(super) exact: Option<[Vec<f64>; CHECKPOINTS.len()]>,
}

impl Problem {
    pub(super) fn checkpoint_error(&self, index: usize, measured: &[f64]) -> f64 {
        let expected = &self.exact.as_ref().expect("analytic solution")[index];
        assert_eq!(measured.len(), expected.len());
        measured
            .iter()
            .zip(expected)
            .fold(0.0, |error, (got, want)| {
                let difference = (got - want).abs();
                assert!(difference.is_finite(), "non-finite checkpoint error");
                error.max(difference)
            })
    }
}

fn heat_problem(n: usize) -> Problem {
    assert!(n >= 2, "two distinct heat modes required");
    let profile = |t| {
        (1..=n)
            .map(|i| heat::solution([n as f64, i as f64, t])[0])
            .collect()
    };
    Problem {
        x0: profile(0.0),
        t_end: CHECKPOINTS[CHECKPOINTS.len() - 1],
        rhs: |_, x, dx| heat_operator(x, dx),
        jacobian_product: Some(heat_operator),
        exact: Some(CHECKPOINTS.map(profile)),
    }
}

// The Dirichlet endpoints are fixed. The same linear operator supplies
// both f(x) and J(x)v to both solvers.
fn heat_operator(x: &[f64], out: &mut [f64]) {
    assert_eq!(x.len(), out.len());
    for (i, value) in out.iter_mut().enumerate() {
        let left = if i == 0 { 0.0 } else { x[i - 1] };
        let right = x.get(i + 1).copied().unwrap_or(0.0);
        *value = heat::row([x.len() as f64, left, x[i], right])[0];
    }
}

fn problem(name: &str) -> Problem {
    if let Some(width) = name.strip_prefix("heat-") {
        return heat_problem(width.parse().expect("number of interior nodes"));
    }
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
            exact: Some(CHECKPOINTS.map(|t| vec![t.cos(), -t.sin()])),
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
            exact: Some(CHECKPOINTS.map(|t| {
                vec![
                    t.cos() + 0.1 * (-1000.0 * t).exp(),
                    (-t).exp() * (1.0 - 0.1 / 999.0 * (-999.0 * t).exp_m1()),
                ]
            })),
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

pub(super) type Measurement = (Vec<f64>, usize, usize, Option<f64>);

pub(super) fn run(backend: &str, solve: fn(&Problem, &str, f64) -> Measurement) {
    let args: Vec<String> = std::env::args().collect();
    let (name, method, rtol, repeats) = match args.as_slice() {
        [_, name, method, rtol] => (name, method, rtol, "1"),
        [_, name, method, rtol, repeats] => (name, method, rtol, repeats.as_str()),
        _ => panic!("usage: solver_bench <problem> <method> <rtol> [repeats]"),
    };
    let rtol: f64 = rtol.parse().expect("rtol");
    let repeats: usize = repeats.parse().expect("repeats");
    assert!(
        rtol.is_finite() && rtol > 0.0,
        "positive finite tolerance required"
    );
    assert!(repeats >= 1, "repeats must be positive");
    let p = problem(name);
    // One sample is `repeats` whole solves, each accumulated into the reported
    // end state, as the Modelica bench does.
    let sample = || {
        let mut total = vec![0.0; p.x0.len()];
        let (mut steps, mut evaluations) = (0, 0);
        let mut max_error: Option<f64> = None;
        for _ in 0..repeats {
            let (x, solve_steps, solve_evaluations, error) = solve(&p, method, rtol);
            if let Some(error) = error {
                max_error = Some(max_error.unwrap_or_default().max(error));
            }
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
        "{{\"problem\":\"{name}\",\"method\":\"{backend} {method}\",\"rtol\":{rtol:e},\"repeats\":{repeats},\"x\":{x:?},\"steps\":{steps},\"f\":{evaluations},\"max_error\":{max_error},\"best_seconds\":{best:e},\"worst_seconds\":{worst:e}}}"
    );
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn two_cell_heat_modes_match_the_dirichlet_matrix() {
        let heat = problem("heat-2");
        let mut applied = [0.0; 2];
        for (vector, eigenvalue) in [([1.0, 1.0], -0.9), ([1.0, -1.0], -2.7)] {
            heat.jacobian_product.unwrap()(&vector, &mut applied);
            for (got, want) in applied.into_iter().zip(vector) {
                assert!((got - eigenvalue * want).abs() < 1e-14);
            }
        }
        let profile = |t: f64| {
            let slow = (-0.9 * t).exp();
            let fast = 0.1 * (-2.7 * t).exp();
            [slow + fast, slow - fast].map(|x| 0.5 * 3.0_f64.sqrt() * x)
        };
        for (got, expected) in heat.x0.iter().zip(profile(0.0)) {
            assert!((got - expected).abs() < 1e-14);
        }
        for (index, t) in CHECKPOINTS.into_iter().enumerate() {
            assert!(heat.checkpoint_error(index, &profile(t)) < 1e-14);
        }
    }

    #[test]
    fn checkpoint_error_covers_every_state_and_the_boundary_stencil() {
        let p = problem("heat-32");
        let mut impulse = vec![0.0; 32];
        impulse[31] = 1.0;
        let mut out = vec![0.0; 32];
        (p.rhs)(0.0, &impulse, &mut out);
        assert_eq!(&out[..30], &[0.0; 30]);
        assert!((out[30] - 108.9).abs() < 1e-12);
        assert!((out[31] + 217.8).abs() < 1e-12);
        let mut measured = p.exact.as_ref().unwrap()[2].clone();
        measured[31] += 1.0;
        assert!((p.checkpoint_error(2, &measured) - 1.0).abs() < 1e-14);
    }
}
