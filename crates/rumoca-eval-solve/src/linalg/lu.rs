//! Square LU in the pivot and substitution order of the FMI projection kernel.

use super::{DenseMatrix, kernels, normalize, prefer_pivot, subtract_multiple};

/// A factorization attempt with the row exchanges of each completed column.
/// A rejected factor retains its allocation, never a usable permutation.
#[derive(Clone, Debug)]
pub struct DenseLu {
    factors: DenseMatrix,
    pivots: Vec<usize>,
}

impl DenseLu {
    pub(super) fn new(matrix: DenseMatrix) -> Self {
        assert_eq!(matrix.nrows(), matrix.ncols());
        let mut lu = Self {
            pivots: Vec::with_capacity(matrix.nrows()),
            factors: matrix,
        };
        lu.factor();
        lu
    }

    /// Replace all coefficients of this square system, retaining the workspace.
    pub fn refactor(&mut self, column_major: &[f64]) -> bool {
        self.pivots.clear();
        if self.factors.as_slice().len() != column_major.len() {
            return false;
        }
        self.factors.as_mut_slice().copy_from_slice(column_major);
        self.factor();
        self.is_invertible()
    }

    /// Replace the coefficients directly in the factor buffer. This avoids
    /// materializing a shifted Jacobian before copying it into this workspace.
    pub fn refactor_with(&mut self, mut entry: impl FnMut(usize, usize) -> f64) -> bool {
        self.pivots.clear();
        for col in 0..self.factors.ncols() {
            for (row, value) in self.factors.column_mut(col).iter_mut().enumerate() {
                *value = entry(row, col);
            }
        }
        self.factor();
        self.is_invertible()
    }

    fn factor(&mut self) {
        let n = self.factors.nrows();
        if self.factors.as_slice().iter().any(|x| !x.is_finite()) {
            return;
        }
        for k in 0..n {
            let column = self.factors.column(k);
            let pivot = pivot_row(column, k);
            let diagonal = column[pivot];
            if diagonal == 0.0 || !diagonal.is_finite() {
                return;
            }
            if pivot != k {
                self.factors
                    .as_mut_slice()
                    .chunks_exact_mut(n)
                    .for_each(|column| column.swap(k, pivot));
            }
            if !eliminate_column(&mut self.factors, k, diagonal) {
                return;
            }
            self.pivots.push(pivot);
        }
    }

    pub fn is_invertible(&self) -> bool {
        self.pivots.len() == self.factors.nrows()
    }

    pub fn solve(&self, rhs: &[f64]) -> Option<Vec<f64>> {
        let mut solution = rhs.to_vec();
        self.solve_mut(&mut solution).then_some(solution)
    }

    /// Apply P, solve L with unit diagonal and back-substitute U.
    pub fn solve_mut(&self, rhs: &mut [f64]) -> bool {
        if !self.is_invertible() || rhs.len() != self.pivots.len() {
            return false;
        }
        for (k, &pivot) in self.pivots.iter().enumerate() {
            rhs.swap(k, pivot);
        }
        for k in 0..rhs.len() {
            let value = rhs[k];
            subtract_multiple(&mut rhs[k + 1..], value, &self.factors.column(k)[k + 1..]);
        }
        for k in (0..rhs.len()).rev() {
            let column = self.factors.column(k);
            let value = normalize(rhs[k], column[k]);
            rhs[k] = value;
            subtract_multiple(&mut rhs[..k], value, &column[..k]);
        }
        true
    }
}

fn pivot_row(column: &[f64], start: usize) -> usize {
    let mut pivot = start;
    for row in start + 1..column.len() {
        if prefer_pivot(column[row], column[pivot], false) {
            pivot = row;
        }
    }
    pivot
}

fn eliminate_column(matrix: &mut DenseMatrix, k: usize, diagonal: f64) -> bool {
    let n = matrix.nrows();
    let (left, right) = matrix.as_mut_slice().split_at_mut((k + 1) * n);
    let lower = &mut left[k * n + k + 1..];
    for value in lower.iter_mut() {
        [*value] = kernels::multiplier([*value, diagonal]);
    }
    for column in right.chunks_exact_mut(n) {
        let factor = column[k];
        if !factor.is_finite() {
            return false;
        }
        if factor != 0.0 {
            subtract_multiple(&mut column[k + 1..], factor, lower);
        }
    }
    true
}
