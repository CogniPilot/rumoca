//! Dense numerical workspaces shared by basis selection and linked projection.
//! The model supplies shape, sparsity, rank policy and any scaling.

// SPEC_0021: Exception - generated statements retain Modelica control flow,
// explicit assignments and fully parenthesized expression trees.
#[allow(clippy::excessive_nesting, clippy::assign_op_pattern, clippy::double_parens)]
#[rustfmt::skip]
mod arrays;
#[rustfmt::skip]
mod kernels;
mod lu;
mod svd;
#[cfg(test)]
mod tests;

use std::ops::{Index, IndexMut};

pub use lu::DenseLu;
pub use svd::ThinSvd;

/// Column-major coefficients. The shape and storage length are fixed together.
#[derive(Clone, Debug, PartialEq)]
pub struct DenseMatrix {
    rows: usize,
    columns: usize,
    values: Vec<f64>,
}

impl DenseMatrix {
    pub fn from_column_major(rows: usize, columns: usize, values: Vec<f64>) -> Self {
        assert_eq!(rows.checked_mul(columns), Some(values.len()));
        Self {
            rows,
            columns,
            values,
        }
    }

    pub fn from_row_slice(rows: usize, columns: usize, values: &[f64]) -> Self {
        assert_eq!(rows.checked_mul(columns), Some(values.len()));
        Self::from_fn(rows, columns, |row, column| values[row * columns + column])
    }

    pub fn from_fn(rows: usize, columns: usize, mut f: impl FnMut(usize, usize) -> f64) -> Self {
        let mut values =
            Vec::with_capacity(rows.checked_mul(columns).expect("dense matrix extent"));
        for column in 0..columns {
            values.extend((0..rows).map(|row| f(row, column)));
        }
        Self::from_column_major(rows, columns, values)
    }

    pub fn filled(rows: usize, columns: usize, value: f64) -> Self {
        let len = rows.checked_mul(columns).expect("dense matrix extent");
        Self::from_column_major(rows, columns, vec![value; len])
    }

    pub fn zeros(rows: usize, columns: usize) -> Self {
        Self::filled(rows, columns, 0.0)
    }

    pub fn identity(n: usize) -> Self {
        let mut matrix = Self::zeros(n, n);
        for i in 0..n {
            matrix[(i, i)] = 1.0;
        }
        matrix
    }

    pub fn nrows(&self) -> usize {
        self.rows
    }
    pub fn ncols(&self) -> usize {
        self.columns
    }
    pub fn shape(&self) -> (usize, usize) {
        (self.rows, self.columns)
    }
    pub fn as_slice(&self) -> &[f64] {
        &self.values
    }
    pub fn as_mut_slice(&mut self) -> &mut [f64] {
        &mut self.values
    }

    pub fn column(&self, column: usize) -> &[f64] {
        assert!(column < self.columns);
        let start = column * self.rows;
        &self.values[start..start + self.rows]
    }

    pub fn column_mut(&mut self, column: usize) -> &mut [f64] {
        assert!(column < self.columns);
        let start = column * self.rows;
        &mut self.values[start..start + self.rows]
    }

    fn column_pair(&mut self, first: usize, second: usize) -> (&mut [f64], &mut [f64]) {
        assert!(first < second && second < self.columns);
        let (left, right) = self.values.split_at_mut(second * self.rows);
        (
            &mut left[first * self.rows..(first + 1) * self.rows],
            &mut right[..self.rows],
        )
    }

    pub fn row(&self, row: usize) -> impl Iterator<Item = f64> + '_ {
        assert!(row < self.rows);
        self.values
            .chunks_exact(self.rows)
            .map(move |column| column[row])
    }

    pub fn mul_vector(&self, vector: &[f64]) -> Vec<f64> {
        let mut result = vec![0.0; self.rows];
        arrays::array_multiply(self.rows, self.columns, &self.values, vector, &mut result)
            .expect("matrix columns and vector length agree");
        result
    }

    /// Factor a square system with row partial pivoting.
    pub fn lu(self) -> DenseLu {
        DenseLu::new(self)
    }

    /// Minimum-norm correction with the caller's absolute singular-value cutoff.
    pub fn least_squares(self, rhs: &[f64], tolerance: f64) -> Option<Vec<f64>> {
        ThinSvd::new(self)?.solve(rhs, tolerance)
    }
}

impl Index<(usize, usize)> for DenseMatrix {
    type Output = f64;
    #[inline]
    fn index(&self, (row, column): (usize, usize)) -> &f64 {
        &self.column(column)[row]
    }
}

impl IndexMut<(usize, usize)> for DenseMatrix {
    #[inline]
    fn index_mut(&mut self, (row, column): (usize, usize)) -> &mut f64 {
        &mut self.column_mut(column)[row]
    }
}

pub(crate) fn leading_pivot(matrix: &DenseMatrix) -> f64 {
    arrays::array_leading_pivot(matrix.rows, matrix.columns, &matrix.values)
        .expect("dense matrix has a checked shape")
}

pub(crate) fn qr_pivots(mut matrix: DenseMatrix) -> Vec<f64> {
    let mut diagonal = vec![0.0; matrix.rows.min(matrix.columns)];
    arrays::array_qr_pivots(
        matrix.rows,
        matrix.columns,
        &mut matrix.values,
        &mut diagonal,
    )
    .expect("QR workspace covers the diagonal of the matrix");
    diagonal
}

pub(crate) fn dot(a: &[f64], b: &[f64]) -> f64 {
    arrays::array_dot_from(a.len(), a, b, 1).expect("dot product columns have equal lengths")
}

pub(crate) fn norm(column: &[f64]) -> f64 {
    arrays::array_norm_from(column.len(), column, 1).expect("norm uses the full column")
}

#[inline]
fn accumulate(partial: f64, x: f64, y: f64) -> f64 {
    kernels::accumulate([partial, x, y])[0]
}

/// Partial pivoting for dense, sparse and rank-revealing kernels.
#[inline]
pub fn prefer_pivot(candidate: f64, current: f64, prefer_tie: bool) -> bool {
    kernels::prefer_pivot([candidate, current, f64::from(prefer_tie)])[0] != 0.0
}

/// Normalize an entry by a selected nonzero pivot or norm.
#[inline]
pub fn normalize(value: f64, divisor: f64) -> f64 {
    kernels::normalize([value, divisor])[0]
}

pub(crate) fn normalize_column(column: &mut [f64], divisor: f64) {
    arrays::array_normalized(column.len(), column, divisor)
        .expect("normalization uses the full column")
}

#[inline]
pub fn scale_entry(value: f64, weight: f64) -> f64 {
    kernels::scale_entry([value, weight])[0]
}

pub(crate) fn rank_threshold(matrix: &DenseMatrix, scale: f64) -> f64 {
    let (rows, columns) = matrix.shape();
    kernels::rank_threshold([rows as f64, columns as f64, f64::EPSILON, scale])[0]
}

pub(crate) fn is_low(size: f64, whole: f64) -> bool {
    kernels::low_line([size, whole])[0] != 0.
}

pub(crate) fn line_scale(own: f64, whole: f64, row: bool) -> f64 {
    kernels::line_scale([own, whole, f64::from(row)])[0]
}

pub(crate) fn remainder_floor(largest: f64) -> f64 {
    kernels::remainder_floor([largest])[0]
}

/// One elimination step for both contiguous columns and sparse scatter.
#[inline]
pub fn eliminate(value: f64, factor: f64, pivot: f64) -> f64 {
    kernels::eliminate([value, factor, pivot])[0]
}

#[inline]
pub(crate) fn subtract_multiple(target: &mut [f64], factor: f64, source: &[f64]) {
    arrays::array_subtract_multiple(target.len(), target, factor, source)
        .expect("column update operands have equal lengths")
}
