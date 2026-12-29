//! Column-pivoted Householder QR. Only the magnitudes on the diagonal of R
//! are needed for chart conditioning and the final basis rank check.

use super::{DenseMatrix, dot, kernels, norm};

/// First largest entry in column order, matching rmc_col_piv_qr.
fn pivot_column(matrix: &DenseMatrix, start: usize) -> usize {
    let mut pivot = start;
    let mut largest = matrix[(start, start)].abs();
    for column in start..matrix.ncols() {
        for entry in &matrix.column(column)[start..] {
            if entry.abs() > largest {
                largest = entry.abs();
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
        axis[0] += increment;
        axis.iter_mut().for_each(|v| *v /= length);
        let unit = norm(axis);
        axis.iter_mut().for_each(|v| *v /= unit);
        let sign = (-increment).signum();
        for j in k + 1..matrix.ncols() {
            let (first, second) = matrix.column_pair(k, j);
            let axis = &first[k..];
            let target = &mut second[k..];
            let factor = dot(axis, target) * (sign * -2.0);
            for (entry, x) in target.iter_mut().zip(axis) {
                *entry = factor * x + sign * *entry;
            }
        }
    }
    pivots
}
