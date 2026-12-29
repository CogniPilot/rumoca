//! Storage for the Modelica panel factorization and its repeated solves.
use super::{panels, symbolic::Pattern};

#[derive(Clone, Debug)]
pub(super) struct SparseFactors {
    pattern: Pattern,
    workspace: panels::FactorWorkspace,
    pivots: Vec<i64>,
    diagonal: Vec<f64>,
    first: Vec<i64>,
    lower: Vec<i64>,
    rows: Vec<i64>,
    entries: Vec<f64>,
    positions: Vec<i64>,
    reach_end: Vec<i64>,
    permutation: Vec<usize>,
    swaps: Vec<(usize, usize)>,
    valid: bool,
}

impl SparseFactors {
    pub(super) fn new(n: usize, coordinates: &[(usize, usize)]) -> Self {
        Self {
            pattern: Pattern::new(n, coordinates),
            workspace: panels::FactorWorkspace::default(),
            pivots: vec![0; n],
            diagonal: vec![0.0; n],
            first: vec![0; n + 1],
            lower: vec![0; n],
            rows: vec![0; coordinates.len()],
            entries: vec![0.0; coordinates.len()],
            positions: vec![0; n],
            reach_end: vec![0; n],
            permutation: vec![0; n],
            swaps: Vec::with_capacity(n),
            valid: false,
        }
    }

    /// A failed attempt never leaves usable factors. Only storage exhaustion
    /// can be retried, bounded by the off-diagonal entries of a full matrix.
    pub(super) fn refactor(&mut self, values: &[f64]) {
        self.valid = false;
        let n = self.pivots.len();
        let maximum = n.saturating_mul(n - 1);
        let mut begin = 1;
        loop {
            let capacity = self.entries.len();
            let result = panels::array_advance(
                (self.pattern.starts.len(), values.len(), n, capacity),
                &mut self.workspace,
                &self.pattern.starts,
                &self.pattern.rows,
                values,
                &self.pattern.order,
                &mut self.entries,
                &mut self.pivots,
                &mut self.diagonal,
                &mut self.first,
                &mut self.lower,
                &mut self.rows,
                &mut self.positions,
                &mut self.reach_end,
                begin,
                true,
            );
            match result {
                Some((true, 0)) => {
                    self.plan_swaps();
                    self.valid = true;
                    return;
                }
                Some((false, resume)) if resume >= begin && capacity < maximum => {
                    begin = resume;
                    let size = maximum.min(capacity.saturating_mul(2));
                    self.entries.resize(size, 0.0);
                    self.rows.resize(size, 0);
                }
                _ => return,
            }
        }
    }

    pub(super) fn usable(&self) -> bool {
        self.valid
    }

    pub(super) fn solve_in_place(&self, rhs: &mut [f64]) -> bool {
        if !self.valid || rhs.len() != self.pivots.len() {
            return false;
        }
        panels::array_substitute(
            (self.pivots.len(), self.first.len(), self.rows.len()),
            &self.pivots,
            &self.diagonal,
            &self.first,
            &self.lower,
            &self.rows,
            &self.entries,
            rhs,
        )
        .expect("accepted sparse factors cover the pivot permutation and column ranges");
        for &(a, b) in &self.swaps {
            rhs.swap(a, b);
        }
        true
    }

    /// Translate the one-based permutation into swaps once per factorization.
    fn plan_swaps(&mut self) {
        self.swaps.clear();
        for (&column, &row) in self.pattern.order.iter().zip(&self.pivots) {
            self.permutation[column as usize - 1] = row as usize - 1;
        }
        for start in 0..self.permutation.len() {
            self.record_cycle(start);
        }
    }

    fn record_cycle(&mut self, start: usize) {
        let mut current = start;
        loop {
            let next = std::mem::replace(&mut self.permutation[current], usize::MAX);
            if next == usize::MAX || next == start {
                return;
            }
            self.swaps.push((current, next));
            current = next;
        }
    }

    #[cfg(test)]
    pub(super) fn workspace_address(&self) -> usize {
        self.diagonal.as_ptr() as usize
    }

    #[cfg(test)]
    pub(super) fn stored_entries(&self) -> usize {
        self.pivots.len() + self.first[self.pivots.len()] as usize - 1
    }
}
