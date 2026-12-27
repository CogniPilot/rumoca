//! Limited-memory inverse multisecant updates for a retained chord matrix.
//! The history describes only this nonlinear equation, at this prediction.

use super::{Iterate, Problem, kernels};

const DEPTH: usize = 4;
type Pair = [f64; 2];

/// A basis column stores the change of preconditioned residual and the
/// corresponding trial displacement together. Only the first `rank` columns
/// have passed the independence test in this solve's fixed metric.
#[derive(Default)]
pub(super) struct Secants {
    columns: [Vec<Pair>; DEPTH],
    rank: usize,
    weights: Vec<f64>,
    direction: Vec<f64>,
}

impl Secants {
    pub(super) fn clear(&mut self) {
        self.rank = 0;
    }

    /// The measured correction stays untouched for the convergence test.
    pub(super) fn direction<'a>(&'a mut self, correction: &'a [f64]) -> &'a [f64] {
        if self.rank == 0 {
            return correction;
        }
        self.direction.clear();
        self.direction.extend_from_slice(correction);
        for column in &self.columns[..self.rank] {
            let projection = self
                .weights
                .iter()
                .zip(column)
                .zip(correction)
                .map(|((&w, &[q, _]), &x)| kernels::inner_product_term([w, x, q])[0])
                .sum();
            for (step, &[q, u]) in self.direction.iter_mut().zip(column) {
                *step = kernels::accelerated_step([*step, q, u, projection])[0];
            }
        }
        &self.direction
    }

    /// A rejected proposal still measures a secant. Using it changes only
    /// the next proposal, never the accepted iterate or its convergence norm.
    pub(super) fn record(&mut self, problem: &Problem, from: &Iterate, to: &Iterate) -> bool {
        let n = from.correction.len();
        if self.rank >= DEPTH.min(n) {
            self.clear();
            return false;
        }
        if self.rank == 0 {
            self.set_metric(problem);
        }
        let (basis, unused) = self.columns.split_at_mut(self.rank);
        let next = &mut unused[0];
        next.clear();
        next.extend((0..n).map(|i| {
            kernels::secant_pair([
                from.correction[i],
                from.delta[i],
                to.correction[i],
                to.delta[i],
            ])
        }));
        if !orthonormalize(&self.weights, basis, next) {
            self.clear();
            return false;
        }
        self.rank += 1;
        true
    }

    fn set_metric(&mut self, problem: &Problem) {
        let settings = problem.settings;
        self.weights.clear();
        self.weights.extend(
            problem
                .table
                .prediction
                .iter()
                .zip(&settings.atol)
                .map(|(&x, &atol)| kernels::secant_weight([x, atol, settings.rtol])[0]),
        );
    }
}

fn inner(weights: &[f64], left: &[Pair], right: &[Pair]) -> f64 {
    weights
        .iter()
        .zip(left)
        .zip(right)
        .map(|((&w, &[x, _]), &[y, _])| kernels::inner_product_term([w, x, y])[0])
        .sum()
}

fn orthonormalize(weights: &[f64], basis: &[Vec<Pair>], next: &mut [Pair]) -> bool {
    let original = inner(weights, next, next);
    for column in basis {
        let projection = inner(weights, column, next);
        for (pair, &[q, u]) in next.iter_mut().zip(column) {
            *pair = kernels::orthogonalize([pair[0], pair[1], q, u, projection]);
        }
    }
    let squared = inner(weights, next, next);
    let scale = kernels::independent_scale([squared, original, f64::EPSILON])[0];
    if !scale.is_finite() || scale <= 0.0 {
        return false;
    }
    for pair in next {
        *pair = kernels::normalize_pair([pair[0], pair[1], scale]);
        if !pair[0].is_finite() || !pair[1].is_finite() {
            return false;
        }
    }
    true
}
