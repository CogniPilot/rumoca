//! Dense numerical workspaces shared by basis selection and linked projection.
//! The model supplies shape, sparsity, rank policy and any scaling.

// SPEC_0021: Exception - generated kernels retain Modelica control flow and expressions.
#[allow(clippy::excessive_nesting, clippy::assign_op_pattern, clippy::double_parens)]
#[rustfmt::skip]
pub(crate) mod arrays;
mod lu;
// SPEC_0021: Exception - preserve the expression grouping emitted from Modelica.
#[allow(clippy::double_parens)]
#[rustfmt::skip]
mod products;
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

    pub fn row(&self, row: usize) -> impl Iterator<Item = f64> + '_ {
        assert!(row < self.rows);
        self.values
            .chunks_exact(self.rows)
            .map(move |column| column[row])
    }

    /// Reduce one row in increasing column order, without allocating a vector.
    /// A malformed direction cannot certify a partial product.
    #[inline]
    fn ordered_row_dot(&self, row: usize, vector: &[f64]) -> Option<f64> {
        if row >= self.rows {
            return None;
        }
        let index = i64::try_from(row.checked_add(1)?).ok()?;
        products::array_ordered_row_dot(self.shape(), &self.values, vector, index)
    }

    /// Test matrix-vector products in row order without allocating the result.
    /// Check the first row alone so an immediate rejection costs one product.
    /// Subsequent blocks share each column load. Stop calling the predicate
    /// at its first rejection, including within a block.
    pub fn row_products_satisfy(
        &self,
        vector: &[f64],
        mut accept: impl FnMut(usize, f64) -> bool,
    ) -> bool {
        if vector.len() != self.columns {
            return false;
        }
        if self.rows == 0 {
            return true;
        }
        if !self
            .ordered_row_dot(0, vector)
            .is_some_and(|x| accept(0, x))
        {
            return false;
        }
        const WIDTH: usize = 8;
        let mut row = 1;
        while self.rows - row >= WIDTH {
            let Ok(first) = i64::try_from(row + 1) else {
                return false;
            };
            let Some(products): Option<[f64; WIDTH]> =
                products::array_ordered_row_block(self.shape(), &self.values, vector, first)
            else {
                return false;
            };
            if !products
                .into_iter()
                .enumerate()
                .all(|(offset, value)| accept(row + offset, value))
            {
                return false;
            }
            row += WIDTH;
        }
        (row..self.rows).all(|i| {
            self.ordered_row_dot(i, vector)
                .is_some_and(|x| accept(i, x))
        })
    }

    pub fn mul_vector(&self, vector: &[f64]) -> Vec<f64> {
        let mut result = vec![0.0; self.rows];
        products::array_multiply(self.shape(), &self.values, vector, &mut result)
            .expect("matrix columns and vector length agree");
        result
    }

    /// Accumulate the outer product in place. A mismatched axis leaves the matrix unchanged.
    pub fn add_outer_product(&mut self, left: &[f64], right: &[f64]) -> Option<()> {
        products::array_add_outer_product(self.shape(), &mut self.values, left, right)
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

pub(crate) fn qr_pivots(mut matrix: DenseMatrix) -> Vec<f64> {
    let mut diagonal = vec![0.0; matrix.rows.min(matrix.columns)];
    arrays::array_qr_pivots(matrix.shape(), &mut matrix.values, &mut diagonal)
        .expect("QR workspace covers the diagonal of the matrix");
    diagonal
}

/// Reduce equal-width vectors from left to right without reordering products.
#[inline]
pub fn ordered_dot(left: &[f64], right: &[f64]) -> Option<f64> {
    products::array_ordered_dot(left.len(), left, right)
}

/// Add an unscaled contribution to a matrix or vector entry.
#[inline]
pub fn add_entry(value: f64, contribution: f64) -> f64 {
    arrays::array_add_entry(value, contribution)
}

/// Residual of one explicit assignment, also used for its linearization.
#[inline]
pub fn difference(target: f64, value: f64) -> f64 {
    arrays::array_difference(target, value)
}

pub(crate) fn consistent_row(residual: f64, scale: f64, tolerance: f64) -> bool {
    arrays::array_consistent_row(residual, scale, tolerance)
}

/// Extend a sum by one product in the declared evaluation order.
#[inline]
pub fn accumulate(sum: f64, left: f64, right: f64) -> f64 {
    arrays::array_accumulate(sum, left, right)
}

/// Scale a matrix or vector entry without introducing an extra addition.
#[inline]
pub fn scale_entry(value: f64, scale: f64) -> f64 {
    arrays::array_scale_entry(value, scale)
}

/// Normalize an entry by a selected nonzero pivot or norm.
#[inline]
pub fn normalize(value: f64, divisor: f64) -> f64 {
    arrays::array_normalize(value, divisor)
}

/// Solve a scalar linearized residual with a known nonzero coefficient.
#[inline]
pub fn residual_entry(residual: f64, coefficient: f64) -> f64 {
    arrays::array_residual_entry(residual, coefficient)
}

/// One elimination step for both contiguous columns and sparse scatter.
#[inline]
pub fn eliminate(value: f64, factor: f64, pivot: f64) -> f64 {
    arrays::array_eliminate(value, factor, pivot)
}
