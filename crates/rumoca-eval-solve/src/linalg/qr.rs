//! Column-pivoted Householder QR. Only the magnitudes on the diagonal of R
//! are needed for chart conditioning and the final basis rank check.

use super::{DenseMatrix, accumulate, dot, kernels, norm, normalize_column, prefer_pivot};

/// First largest entry in column order, matching rmc_col_piv_qr.
fn pivot_column(matrix: &DenseMatrix, start: usize) -> usize {
    let mut pivot = start;
    let mut largest = matrix[(start, start)];
    for column in start..matrix.ncols() {
        for entry in &matrix.column(column)[start..] {
            if prefer_pivot(*entry, largest, false) {
                largest = *entry;
                pivot = column;
            }
        }
    }
    pivot
}

pub(crate) fn leading_pivot(matrix: &DenseMatrix) -> f64 {
    norm(matrix.column(pivot_column(matrix, 0)))
}

pub(crate) fn qr_pivots(mut matrix: DenseMatrix) -> Vec<f64> {
    let steps = matrix.nrows().min(matrix.ncols());
    let mut pivots = Vec::with_capacity(steps);
    for k in 0..steps {
        let pivot = pivot_column(&matrix, k);
        if pivot != k {
            let (first, second) = matrix.column_pair(k, pivot);
            first.swap_with_slice(second);
        }
        let axis = &mut matrix.column_mut(k)[k..];
        let [increment, length] = kernels::householder([axis[0], dot(axis, axis)]);
        pivots.push(increment.abs());
        if length == 0.0 {
            continue;
        }
        axis[0] = accumulate(axis[0], 1., increment);
        normalize_column(axis, length);
        let unit = norm(axis);
        normalize_column(axis, unit);
        for j in k + 1..matrix.ncols() {
            let (first, second) = matrix.column_pair(k, j);
            let axis = &first[k..];
            let target = &mut second[k..];
            let [factor, sign] = kernels::reflector([increment, dot(axis, target)]);
            for (entry, x) in target.iter_mut().zip(axis) {
                [*entry] = kernels::reflect([*entry, *x, factor, sign]);
            }
        }
    }
    pivots
}
