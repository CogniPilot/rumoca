//! Thin one-sided Jacobi decomposition. Rotate the shorter set of columns,
//! transposing wide systems so storage is O(rows * columns) in either case.

use super::{DenseMatrix, dot, kernels};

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
        if !matrix.as_slice().iter().all(|x| x.is_finite()) {
            return None;
        }
        let wide = matrix.ncols() > matrix.nrows();
        let mut working = if wide {
            DenseMatrix::from_fn(matrix.ncols(), matrix.nrows(), |i, j| matrix[(j, i)])
        } else {
            matrix
        };
        let mut rotations = DenseMatrix::identity(working.ncols());
        orthogonalize(&mut working, &mut rotations)?;
        let mut singular = Vec::with_capacity(working.ncols());
        for i in 0..working.ncols() {
            let column = working.column_mut(i);
            let length = column_norm(column);
            if !length.is_finite() {
                return None;
            }
            if length != 0.0 {
                column.iter_mut().for_each(|x| *x /= length);
            }
            singular.push(length);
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

    /// Apply V diag(1 / sigma) Uᵀ, retaining only sigma strictly above cutoff.
    pub fn solve(&self, rhs: &[f64], cutoff: f64) -> Option<Vec<f64>> {
        if rhs.len() != self.left.nrows() || !cutoff.is_finite() || cutoff < 0.0 {
            return None;
        }
        let mut result = vec![0.0; self.right.nrows()];
        for (column, &sigma) in self.singular.iter().enumerate() {
            if sigma <= cutoff {
                continue;
            }
            let projection = dot(self.left.column(column), rhs) / sigma;
            for (value, direction) in result.iter_mut().zip(self.right.column(column)) {
                *value += projection * direction;
            }
        }
        Some(result)
    }

    /// Directions at the smallest singular value for failed-projection reports.
    /// Complete an exactly zero column only when the diagnostic needs it.
    pub fn weakest_directions(&self) -> Option<(Vec<f64>, Vec<f64>)> {
        let (k, _) = self
            .singular
            .iter()
            .enumerate()
            .min_by(|(_, x), (_, y)| x.total_cmp(y))?;
        Some((direction(&self.left, k), direction(&self.right, k)))
    }
}

fn column_norm(column: &[f64]) -> f64 {
    let squared = dot(column, column);
    if squared.is_normal() {
        return squared.sqrt();
    }
    column.iter().fold(0.0_f64, |length, x| length.hypot(*x))
}

fn direction(matrix: &DenseMatrix, k: usize) -> Vec<f64> {
    let column = matrix.column(k);
    if column.iter().any(|&x| x != 0.0) {
        return column.to_vec();
    }
    // Choose the coordinate with the largest component outside the image.
    let mut best = f64::INFINITY;
    let mut pivot = 0;
    for row in 0..matrix.nrows() {
        let leverage = matrix.row(row).map(|x| x * x).sum::<f64>();
        if leverage < best {
            best = leverage;
            pivot = row;
        }
    }
    let mut vector = vec![0.0; matrix.nrows()];
    vector[pivot] = 1.0;
    for _ in 0..2 {
        for j in 0..matrix.ncols() {
            let axis = matrix.column(j);
            let component = dot(axis, &vector);
            super::subtract_multiple(&mut vector, component, axis);
        }
    }
    let length = column_norm(&vector);
    vector.iter_mut().for_each(|x| *x /= length);
    vector
}

fn orthogonalize(matrix: &mut DenseMatrix, rotations: &mut DenseMatrix) -> Option<()> {
    let n = matrix.ncols();
    let mut squares: Vec<_> = (0..n)
        .map(|j| dot(matrix.column(j), matrix.column(j)))
        .collect();
    // The convergence check bounds the rounding error of a column inner
    // product. Only the subsequent solve may discard a singular value.
    let precision = f64::EPSILON * (matrix.nrows() as f64).sqrt();
    for _ in 0..64 {
        if !sweep(matrix, rotations, &mut squares, precision) {
            return Some(());
        }
    }
    None
}

fn sweep(
    matrix: &mut DenseMatrix,
    rotations: &mut DenseMatrix,
    squares: &mut [f64],
    precision: f64,
) -> bool {
    let n = matrix.ncols();
    let mut changed = false;
    for p in 0..n {
        for q in p + 1..n {
            let (first, second) = matrix.column_pair(p, q);
            let Some(rotation) = rotation(first, second, squares[p], squares[q], precision) else {
                continue;
            };
            rotate((first, second), rotation);
            rotate(rotations.column_pair(p, q), rotation);
            squares[p] = dot(first, first);
            squares[q] = dot(second, second);
            changed = true;
        }
    }
    changed
}

/// Form only the two-column Gram matrix for each rotation. Scale both
/// columns together when direct products overflow or underflow.
fn rotation(a: &[f64], b: &[f64], alpha: f64, beta: f64, precision: f64) -> Option<[f64; 2]> {
    let [alpha, beta, gamma] = if alpha.is_normal() && beta.is_normal() {
        [alpha, beta, dot(a, b)]
    } else {
        let scale = a.iter().chain(b).map(|x| x.abs()).fold(0.0, f64::max);
        if scale == 0.0 {
            return None;
        }
        let mut sums = [0.0; 3];
        for (x, y) in a.iter().zip(b) {
            let (x, y) = (x / scale, y / scale);
            sums[0] += x * x;
            sums[1] += y * y;
            sums[2] += x * y;
        }
        sums
    };
    if gamma.abs() <= precision * alpha.sqrt() * beta.sqrt() {
        return None;
    }
    let rotation = kernels::jacobi_rotation([alpha, beta, gamma]);
    // A subnormal sine has lost relative accuracy. Applying it can alternate
    // the last representable bit of a null column on successive sweeps.
    // Leave the column intact for the caller's singular-value cutoff.
    rotation[1].is_normal().then_some(rotation)
}

fn rotate((first, second): (&mut [f64], &mut [f64]), [cos, sin]: [f64; 2]) {
    for (x, y) in first.iter_mut().zip(second) {
        [*x, *y] = kernels::rotate_pair([*x, *y, cos, sin]);
    }
}
