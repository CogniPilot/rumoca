//! One interleaved timing protocol for all library adapters.

use std::hint::black_box;
use std::time::{Duration, Instant};

use serde::Serialize;

use crate::problems::{Case, Family, Problem, Sample};

pub trait Backend: Sized {
    const NAME: &'static str;
    fn prepare(problem: &Problem) -> Self;
    fn validate_layout(&self, _problem: &Problem) {}
    fn factor(&mut self, coefficients: &[f64]);
    fn solve(&mut self, rhs: &[f64], result: &mut [f64]);
}

#[derive(Serialize, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
#[serde(rename_all = "snake_case")]
pub enum Phase {
    Setup,
    Factor,
    Solve,
    EndToEnd,
}

#[derive(Serialize)]
pub struct Timing {
    pub case: Case,
    pub entries: usize,
    pub phase: Phase,
    pub repeats: u32,
    pub participants: Vec<Measurement>,
}

#[derive(Serialize)]
pub struct Measurement {
    pub name: &'static str,
    pub accuracy: Accuracy,
    pub samples_ns: Vec<f64>,
    pub median_ns: f64,
    pub speedup: f64,
}

#[derive(Default, Clone, Copy, Serialize)]
pub struct Accuracy {
    pub relative_solution_error: f64,
    pub scaled_residual: f64,
}

impl Accuracy {
    /// Independent of the factorization library. For rectangular cases
    /// the generated right-hand side belongs to the image of A.
    pub(crate) fn check(&mut self, problem: &Problem, sample: &Sample, result: &[f64]) {
        let max = |x: &[f64]| x.iter().copied().map(f64::abs).fold(0., f64::max);
        assert_eq!(result.len(), sample.exact.len());
        assert!(result.iter().all(|x| x.is_finite()), "non-finite solution");
        let n = problem.case.rows;
        let mut residual = sample.rhs.clone();
        let mut row_norms = vec![0.; n];
        for (&(row, col), &value) in problem.coordinates.iter().zip(&sample.coefficients) {
            residual[row] -= value * result[col];
            row_norms[row] += value.abs();
        }
        let scale = max(&row_norms) * max(result) + max(&sample.rhs);
        let backward = max(&residual) / scale;
        let delta = sample
            .exact
            .iter()
            .zip(result)
            .map(|(x, y)| (x - y).abs())
            .fold(0., f64::max);
        let forward = delta / max(&sample.exact);
        assert!(
            backward <= 1e-10 && forward <= 1e-9,
            "incorrect solution: scaled residual {backward:e}, relative error {forward:e}"
        );
        self.scaled_residual = self.scaled_residual.max(backward);
        self.relative_solution_error = self.relative_solution_error.max(forward);
    }
}

pub struct Runner<'a> {
    name: &'static str,
    accuracy: Accuracy,
    time: Box<dyn FnMut(Phase, u32) -> Duration + 'a>,
}

pub fn runner<B: Backend + 'static>(p: &Problem) -> Runner<'_> {
    let mut backend = B::prepare(p);
    backend.validate_layout(p);
    let mut result = vec![0.; p.case.columns];
    let mut accuracy = Accuracy::default();
    // Exercise replacement and restoration. Check the same factors again
    // with another RHS, without using a reference solver as the oracle.
    for i in [0, 1, 0] {
        let sample = &p.samples[i];
        let mut fresh = B::prepare(p);
        fresh.factor(&sample.coefficients);
        fresh.solve(&sample.rhs, &mut result);
        accuracy.check(p, sample, &result);
        backend.factor(&sample.coefficients);
        backend.solve(&sample.rhs, &mut result);
        accuracy.check(p, sample, &result);
        let opposite = sample.rhs.iter().map(|v| -*v).collect::<Vec<_>>();
        backend.solve(&opposite, &mut result);
        result.iter_mut().for_each(|v| *v = -*v);
        accuracy.check(p, sample, &result);
    }
    let time = move |phase, count| {
        let base = &p.samples[0];
        if matches!(phase, Phase::Factor | Phase::Solve) {
            backend.factor(&base.coefficients);
        }
        let start = Instant::now();
        for turn in 0..count {
            let next = &p.samples[1 - (turn as usize % 2)];
            match phase {
                Phase::Setup => {
                    black_box(B::prepare(black_box(p)));
                }
                Phase::Factor => {
                    backend.factor(black_box(&next.coefficients));
                    black_box(&backend);
                }
                Phase::Solve => {
                    backend.solve(black_box(&base.rhs), black_box(&mut result));
                    black_box(&result);
                }
                Phase::EndToEnd => {
                    let mut fresh = B::prepare(black_box(p));
                    fresh.factor(black_box(&next.coefficients));
                    fresh.solve(black_box(&next.rhs), black_box(&mut result));
                    black_box(&result);
                }
            }
        }
        start.elapsed()
    };
    Runner {
        name: B::NAME,
        accuracy,
        time: Box::new(time),
    }
}

/// A common batch size keeps a fast library measurable without billing
/// the faster solver for extra work in the reported per-operation times.
fn warm_up(runners: &mut [Runner<'_>], phase: Phase, fixed: Option<u32>) -> u32 {
    let mut count = 1;
    loop {
        let fastest = runners
            .iter_mut()
            .map(|b| (b.time)(phase, count))
            .min()
            .unwrap();
        if let Some(n) = fixed {
            return n;
        }
        if fastest >= Duration::from_micros(250) || count >= 16384 {
            return count;
        }
        count *= 2;
    }
}

pub fn compare(
    p: &Problem,
    runners: &mut [Runner<'_>],
    rounds: usize,
    fixed: Option<u32>,
) -> Vec<Timing> {
    let mut rows = Vec::new();
    for phase in [Phase::Setup, Phase::Factor, Phase::Solve, Phase::EndToEnd] {
        if phase == Phase::Setup && p.case.family != Family::SparseLu {
            continue;
        }
        let repeats = warm_up(runners, phase, fixed);
        let mut samples = vec![Vec::with_capacity(rounds); runners.len()];
        for round in 0..rounds {
            // Cycle the first participant, including in three-way races.
            for slot in 0..runners.len() {
                let index = (slot + round) % runners.len();
                let elapsed = (runners[index].time)(phase, repeats);
                let ns = elapsed.as_secs_f64() * 1e9 / f64::from(repeats);
                assert!(ns.is_finite() && ns > 0., "nonpositive duration");
                samples[index].push(ns);
            }
        }
        assert_eq!(runners[0].name, "Rumoca");
        let ours = median(&samples[0]);
        let participants = runners
            .iter()
            .zip(samples)
            .map(|(runner, samples_ns)| {
                let median_ns = median(&samples_ns);
                Measurement {
                    name: runner.name,
                    accuracy: runner.accuracy,
                    samples_ns,
                    median_ns,
                    speedup: median_ns / ours,
                }
            })
            .collect();
        rows.push(Timing {
            case: p.case,
            entries: p.coordinates.len(),
            phase,
            repeats,
            participants,
        });
    }
    rows
}

pub fn median(samples: &[f64]) -> f64 {
    let mut sorted = samples.to_vec();
    sorted.sort_by(f64::total_cmp);
    let mid = sorted.len() / 2;
    f64::midpoint(sorted[mid], sorted[(sorted.len() - 1) / 2])
}
