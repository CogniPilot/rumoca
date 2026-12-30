//! Reusable column-major storage for Rumoca.LinearAlgebra.ColumnLU.

// SPEC_0021: Exception - preserve the generated column operations and their grouping.
#[allow(clippy::excessive_nesting, clippy::assign_op_pattern, clippy::double_parens)]
#[rustfmt::skip]
pub(super) mod kernels;

use super::DenseMatrix;

/// An unsuccessful refactor keeps its buffers but invalidates the previous solve.
#[derive(Clone, Debug)]
pub struct DenseLu {
    factors: DenseMatrix,
    pivots: Box<[i64]>,
    accepted: bool,
}

impl DenseLu {
    pub(super) fn new(matrix: DenseMatrix) -> Self {
        assert_eq!(matrix.nrows(), matrix.ncols());
        let mut lu = Self {
            pivots: vec![0; matrix.nrows()].into_boxed_slice(),
            factors: matrix,
            accepted: false,
        };
        lu.factor();
        lu
    }

    /// Replace all coefficients of this square system, retaining the workspace.
    pub fn refactor(&mut self, column_major: &[f64]) -> bool {
        self.accepted = false;
        if self.factors.as_slice().len() != column_major.len() {
            return false;
        }
        self.factors.as_mut_slice().copy_from_slice(column_major);
        self.factor()
    }

    /// Fill the factor buffer directly, without allocating another matrix.
    pub fn refactor_with(&mut self, mut entry: impl FnMut(usize, usize) -> f64) -> bool {
        self.accepted = false;
        for col in 0..self.factors.ncols() {
            for (row, value) in self.factors.column_mut(col).iter_mut().enumerate() {
                *value = entry(row, col);
            }
        }
        self.factor()
    }

    fn factor(&mut self) -> bool {
        self.accepted = kernels::array_factor(
            self.factors.nrows(),
            self.factors.as_mut_slice(),
            &mut self.pivots,
        ) == Some(true);
        self.accepted
    }

    pub fn is_invertible(&self) -> bool {
        self.accepted
    }

    pub fn solve(&self, rhs: &[f64]) -> Option<Vec<f64>> {
        let mut solution = rhs.to_vec();
        self.solve_mut(&mut solution).then_some(solution)
    }

    pub fn solve_mut(&self, rhs: &mut [f64]) -> bool {
        self.accepted
            && kernels::array_solve(
                self.factors.nrows(),
                self.factors.as_slice(),
                &self.pivots,
                rhs,
            )
            .is_some()
    }
}
