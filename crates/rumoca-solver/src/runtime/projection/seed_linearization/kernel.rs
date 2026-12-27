//! A local affine block can leave isolated coordinates arbitrary. Only a
//! reduced state derivative can discharge that ambiguity, after checking the
//! images of every free direction under the remaining issued sweep.
use super::*;

/// Held algebraics and parameter tangents require a unique projection and
/// never construct this witness. The particular seed sets free entries to
/// zero. Each homogeneous replay sets just one of them to one.
pub(crate) struct CoordinateKernel {
    failure: Option<RuntimeSolveError>,
    coordinates: Vec<usize>,
    basis: Option<usize>,
}

impl CoordinateKernel {
    fn new(basis: Option<usize>) -> Self {
        Self {
            failure: None,
            coordinates: Vec::new(),
            basis,
        }
    }

    /// Only this operation can lend out permission to defer a singularity.
    /// A successful mixed sweep must discharge every deferred direction
    /// before its scratch seed can reach the derivative evaluator.
    pub(crate) fn with_unique_derivative(
        derivative: Option<&solve::JacobianStructure>,
        seed: &mut [f64],
        mut sweep: impl FnMut(&mut [f64], Option<&mut Self>) -> Result<bool, RuntimeSolveError>,
    ) -> Result<bool, RuntimeSolveError> {
        let Some(derivative) = derivative else {
            return sweep(seed, None);
        };
        let mut kernel = Self::new(None);
        let applied = sweep(seed, Some(&mut kernel))?;
        let Some(error) = kernel.failure else {
            return Ok(applied);
        };
        let reads = derivative.column_rows();
        let mut tangent = vec![0.0; seed.len()];
        for &index in &kernel.coordinates {
            tangent.fill(0.0);
            let mut probe = Self::new(Some(index));
            if !matches!(sweep(&mut tangent, Some(&mut probe)), Ok(true))
                || probe.coordinates != kernel.coordinates
                || tangent.iter().enumerate().any(|(i, &v)| {
                    !v.is_finite() || (v != 0.0 && !reads.get(i).is_some_and(Vec::is_empty))
                })
            {
                return Err(error);
            }
        }
        Ok(applied)
    }

    pub(super) fn admit(
        &mut self,
        jacobian: &BlockJacobian,
        indices: &[usize],
        rhs: &DVector<f64>,
        solution: &mut DVector<f64>,
        failure: RuntimeSolveError,
    ) -> Result<(), RuntimeSolveError> {
        if rhs.iter().any(|&v| v != 0.0) {
            return Err(failure);
        }
        let Some(free) = free_columns(jacobian) else {
            return Err(failure);
        };
        self.failure.get_or_insert(failure);
        *solution = DVector::zeros(indices.len());
        for column in free {
            let index = indices[column];
            self.coordinates.push(index);
            if self.basis == Some(index) {
                solution[column] = 1.0;
            }
        }
        Ok(())
    }
}

/// A singleton row forces its sole remaining coordinate to zero in every
/// homogeneous solution. Peel these pivots until only identically zero
/// columns remain. Any coupled remainder or non-finite entry refuses proof.
fn free_columns(matrix: &BlockJacobian) -> Option<Vec<usize>> {
    // Each edge is visited once on insertion and once on elimination.
    // XOR removes a column in constant time and, when the count reaches
    // one, names the sole survivor without another scan of the row.
    let mut rows = vec![(0usize, 0usize); matrix.nrows()];
    let mut uses = vec![Vec::new(); matrix.ncols()];
    let mut queue = Vec::new();
    for (row, (count, remaining)) in rows.iter_mut().enumerate() {
        let mut finite = true;
        matrix.visit_row(row, None, &mut |column, value| {
            finite &= value.is_finite();
            if value != 0.0 {
                *count += 1;
                *remaining ^= column;
                uses[column].push(row);
            }
        });
        if !finite {
            return None;
        }
        if *count == 1 {
            queue.push(row);
        }
    }
    let free = uses
        .iter()
        .enumerate()
        .filter_map(|(i, rows)| rows.is_empty().then_some(i))
        .collect::<Vec<_>>();
    if free.is_empty() {
        return None;
    }
    while let Some(row) = queue.pop() {
        let (1, pivot) = rows[row] else { continue };
        for &other in &uses[pivot] {
            let (count, remaining) = &mut rows[other];
            *count -= 1;
            *remaining ^= pivot;
            if *count == 1 {
                queue.push(other);
            }
        }
    }
    rows.iter().all(|&(count, _)| count == 0).then_some(free)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn isolated_columns_require_a_pivot_for_every_other_coordinate() {
        for (values, expected) in [
            ([1.0, 2.0, 0.0, 0.0, 1.0, 0.0, 1.0, 3.0, 0.0], Some(vec![2])),
            ([1.0, 2.0, 0.0, 2.0, 4.0, 0.0, 1.0, 2.0, 0.0], None),
            (
                [1.0, 0.0, 0.0, 2.0, 0.0, 0.0, 1.0, 0.0, 0.0],
                Some(vec![1, 2]),
            ),
            ([1.0, 0.0, 0.0, 2.0, f64::NAN, 0.0, 1.0, 0.0, 0.0], None),
            (
                [1.0, 0.0, 0.0, 2.0, 1.0, 0.0, 1.0, 0.0, f64::MIN_POSITIVE],
                None,
            ),
        ] {
            let matrix = BlockJacobian::dense(DMatrix::from_row_slice(3, 3, &values));
            assert_eq!(free_columns(&matrix), expected);
        }
    }

    #[test]
    fn even_a_tiny_nonzero_directional_residual_needs_a_unique_solve() {
        let mut kernel = CoordinateKernel::new(None);
        let mut out = DVector::from_element(1, 9.0);
        let result = kernel.admit(
            &BlockJacobian::zeros(1, 1),
            &[3],
            &DVector::from_element(1, f64::MIN_POSITIVE),
            &mut out,
            RuntimeSolveError::solve_ir("singular"),
        );
        assert!(result.is_err());
        assert!(kernel.coordinates.is_empty());
        assert_eq!(out[0], 9.0);
    }
}
