//! Dense numerical workspaces shared by basis selection and linked projection.
//! The model supplies shape, sparsity, rank policy and any scaling.

#[rustfmt::skip]
mod kernels;
mod lu;
mod qr;
mod svd;
#[cfg(test)]
mod tests;

use std::ops::{Index, IndexMut};

pub use lu::DenseLu;
pub(crate) use qr::{leading_pivot, qr_pivots};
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
        assert_eq!(self.columns, vector.len());
        let mut result = vec![0.0; self.rows];
        for (column, &factor) in vector.iter().enumerate() {
            for (out, &coefficient) in result.iter_mut().zip(self.column(column)) {
                *out += coefficient * factor;
            }
        }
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

/// Match the reduction order of the FMI chart conditioning kernel, including
/// the trailing entries following the last complete group of eight.
pub(crate) fn dot(a: &[f64], b: &[f64]) -> f64 {
    assert_eq!(a.len(), b.len());
    let (a, a_tail) = a.as_chunks::<8>();
    let (b, b_tail) = b.as_chunks::<8>();
    let mut sums = [0.0; 8];
    for (a, b) in a.iter().zip(b) {
        for i in 0..8 {
            sums[i] += a[i] * b[i];
        }
    }
    let mut total = 0.0;
    for i in 0..4 {
        total += sums[i] + sums[i + 4];
    }
    a_tail
        .iter()
        .zip(b_tail)
        .fold(total, |sum, (a, b)| sum + a * b)
}

pub(crate) fn norm(column: &[f64]) -> f64 {
    dot(column, column).sqrt()
}

#[inline]
pub(crate) fn subtract_multiple(target: &mut [f64], factor: f64, source: &[f64]) {
    assert_eq!(target.len(), source.len());
    for (value, &pivot) in target.iter_mut().zip(source) {
        *value = kernels::eliminate([*value, factor, pivot])[0];
    }
}
