//! Factors of one sparse matrix, for callers that keep no structure.

use faer::{
    Col,
    prelude::Solve,
    sparse::{SparseColMat, linalg::solvers::Lu},
};
use rumoca_eval_solve::dense_basis::with_wide_registers;

/// The only holder of faer's own sparse factors, so none is made or used
/// without clearing the wide registers.
#[derive(Debug, Clone)]
pub(crate) struct OneMatrixLu(Lu<usize, f64>);

impl OneMatrixLu {
    /// `None` for a matrix faer reports as singular.
    pub(crate) fn factor(matrix: &SparseColMat<usize, f64>) -> Option<Self> {
        with_wide_registers(|| matrix.sp_lu()).ok().map(Self)
    }

    pub(crate) fn solve(&self, rhs: &Col<f64>) -> Col<f64> {
        with_wide_registers(|| self.0.solve(rhs))
    }
}
