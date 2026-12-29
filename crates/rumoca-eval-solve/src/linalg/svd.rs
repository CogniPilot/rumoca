//! Thin one-sided Jacobi decomposition. Rotate the shorter set of columns,
//! transposing wide systems so storage is O(rows * columns) in either case.

use super::{DenseMatrix, arrays};

/// The nonzero left and right singular vectors are stored by column.
/// Columns of a zero singular value have no weight in a solve.
pub struct ThinSvd {
    left: DenseMatrix,
    right: DenseMatrix,
    singular: Vec<f64>,
}

impl ThinSvd {
    /// Reject non-finite input and unconverged sweeps. Rank policy belongs
    /// to the caller and never enters the orthogonalization.
    pub fn new(matrix: DenseMatrix) -> Option<Self> {
        let wide = matrix.ncols() > matrix.nrows();
        // A wide matrix's storage is the row-major input of its transpose.
        // A tall matrix can donate its buffer directly to factorTall.
        let mut working = if wide { transposed(&matrix) } else { matrix };
        let columns = working.ncols();
        let mut rotations = DenseMatrix::zeros(columns, columns);
        let mut singular = vec![0.0; columns];
        let accepted = arrays::array_factor_tall(
            working.shape(),
            working.as_mut_slice(),
            f64::EPSILON,
            rotations.as_mut_slice(),
            &mut singular,
        )?;
        if !accepted {
            return None;
        }
        let (left, right) = if wide {
            (rotations, working)
        } else {
            (working, rotations)
        };
        Some(Self {
            left,
            right,
            singular,
        })
    }

    /// Singular values in rotation order.
    pub fn singular_values(&self) -> &[f64] {
        &self.singular
    }

    /// For a single wide solve, the rotations of Aᵀ can act directly on
    /// the one row rhsᵀ. It then holds rhsᵀ U and the normalized columns
    /// of Aᵀ hold V. Only the latter matrix needs to be materialized.
    pub(crate) fn solve_once(
        matrix: &DenseMatrix,
        rhs: &mut [f64],
        cutoff: impl FnOnce(&[f64]) -> Option<f64>,
    ) -> Option<Vec<f64>> {
        let (rows, columns) = matrix.shape();
        if columns <= rows {
            let svd = Self::new(matrix.clone())?;
            return svd.solve(rhs, cutoff(svd.singular_values())?);
        }
        let mut right = transposed(matrix);
        let mut singular = vec![0.; rows];
        if !arrays::array_factor_with_rows(
            (columns, rows, 1),
            right.as_mut_slice(),
            rhs,
            f64::EPSILON,
            &mut singular,
        )? {
            return None;
        }
        let mut result = vec![0.; columns];
        arrays::array_solve_projected(
            right.shape(),
            right.as_slice(),
            &singular,
            rhs,
            cutoff(&singular)?,
            &mut result,
        )?
        .then_some(result)
    }

    /// Apply V diag(1 / sigma) Uᵀ, retaining only sigma strictly above cutoff.
    pub fn solve(&self, rhs: &[f64], cutoff: f64) -> Option<Vec<f64>> {
        let mut result = vec![0.0; self.right.nrows()];
        arrays::array_solve_svd(
            (self.left.nrows(), self.singular.len(), self.right.nrows()),
            self.left.as_slice(),
            self.right.as_slice(),
            &self.singular,
            rhs,
            cutoff,
            &mut result,
        )?
        .then_some(result)
    }

    /// Directions at the smallest singular value for failed-projection reports.
    pub fn weakest_directions(&self) -> Option<(Vec<f64>, Vec<f64>)> {
        let index = arrays::array_weakest(self.singular.len(), &self.singular)?;
        if index == 0 {
            return None;
        }
        Some((
            direction(&self.left, index)?,
            direction(&self.right, index)?,
        ))
    }
}

fn transposed(matrix: &DenseMatrix) -> DenseMatrix {
    DenseMatrix::from_row_slice(matrix.ncols(), matrix.nrows(), matrix.as_slice())
}

fn direction(matrix: &DenseMatrix, index: i64) -> Option<Vec<f64>> {
    let mut result = vec![0.0; matrix.nrows()];
    arrays::array_direction(matrix.shape(), matrix.as_slice(), index, &mut result)?;
    Some(result)
}
