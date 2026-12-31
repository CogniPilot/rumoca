//! Only the reduced state derivative can discharge ambiguity in the tangent
//! of an already settled block. The primal projection is unchanged.

// SPEC_0021: Exception - the generated program keeps the Modelica branch structure.
#[allow(clippy::double_parens, clippy::excessive_nesting)]
#[rustfmt::skip]
mod pivots;

use super::*;

/// Singleton rows force all coordinates outside this support to zero in
/// every homogeneous solution. Inside, even the entire coordinate subspace
/// must be invisible outside the block. No null basis or rank guess is needed.
#[derive(PartialEq)]
struct CoupledSupport {
    rows: Vec<usize>,
    columns: Vec<usize>,
}

/// Held algebraics and parameter tangents require a unique projection and
/// never construct this witness. The particular seed sets free entries to
/// zero. Each homogeneous replay sets just one of them to one.
pub(crate) struct CoordinateKernel {
    failure: Option<RuntimeSolveError>,
    coordinates: Vec<usize>,
    coupled: Vec<CoupledSupport>,
    basis: Option<usize>,
}

impl CoordinateKernel {
    fn new(basis: Option<usize>) -> Self {
        Self {
            failure: None,
            coordinates: Vec::new(),
            coupled: Vec::new(),
            basis,
        }
    }

    /// Only this operation can lend out permission to defer a singularity.
    /// A successful mixed sweep must discharge every deferred direction
    /// before its scratch seed can reach the derivative evaluator.
    pub(crate) fn with_unique_derivative(
        derivative: Option<&solve::JacobianStructure>,
        seed: &mut [f64],
        local: impl Fn(&[usize], &[usize]) -> bool,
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
        if !applied
            || !kernel.coupled.iter().all(|support| {
                support
                    .columns
                    .iter()
                    .all(|&i| reads.get(i).is_some_and(Vec::is_empty))
                    && local(&support.rows, &support.columns)
            })
        {
            return Err(error);
        }
        if kernel.coordinates.is_empty() {
            return Ok(true);
        }
        let mut tangent = vec![0.0; seed.len()];
        for &index in &kernel.coordinates {
            tangent.fill(0.0);
            let mut probe = Self::new(Some(index));
            if !matches!(sweep(&mut tangent, Some(&mut probe)), Ok(true))
                || probe.coordinates != kernel.coordinates
                || probe.coupled != kernel.coupled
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
        block: &solve::AlgebraicProjectionBlock,
        affine: bool,
        rhs: &[f64],
        solution: &mut Vec<f64>,
        failure: RuntimeSolveError,
    ) -> Result<(), RuntimeSolveError> {
        let indices = &block.y_indices;
        if indices.len() != jacobian.ncols()
            || block.rows.len() != jacobian.nrows()
            || rhs.len() != jacobian.nrows()
            || rhs.iter().any(|&v| v != 0.0)
        {
            return Err(failure);
        }
        let Some(support) = null_support(jacobian) else {
            return Err(failure);
        };
        let free = match support {
            NullSupport::Isolated(columns) if affine => columns,
            NullSupport::Coupled(columns) => {
                self.coupled.push(CoupledSupport {
                    rows: block.rows.clone(),
                    columns: columns.into_iter().map(|i| indices[i]).collect(),
                });
                Vec::new()
            }
            _ => return Err(failure),
        };
        self.failure.get_or_insert(failure);
        *solution = vec![0.0; indices.len()];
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

#[derive(Debug, PartialEq)]
enum NullSupport {
    Isolated(Vec<usize>),
    Coupled(Vec<usize>),
}

/// Pack the actual nonzeros of the checked square block as one-based CSC.
/// A missing pivot is not a rank decision. It bounds which coordinates
/// can possibly differ between two solutions of the tangent equations.
fn null_support(matrix: &BlockJacobian) -> Option<NullSupport> {
    let n = matrix.ncols();
    if n == 0 || matrix.nrows() != n {
        return None;
    }
    let mut columns = vec![Vec::new(); n];
    for row in 0..n {
        let one_based = i64::try_from(row).ok()?.checked_add(1)?;
        let mut finite = true;
        matrix.visit_row(row, None, &mut |column, value| {
            finite &= value.is_finite();
            if value != 0.0 {
                columns[column].push(one_based);
            }
        });
        if !finite {
            return None;
        }
    }
    let mut ptr = vec![1];
    let mut rows = Vec::new();
    for column in columns {
        rows.extend(column);
        ptr.push(i64::try_from(rows.len()).ok()?.checked_add(1)?);
    }
    let mut pivots = vec![0; n];
    pivots::array_singleton_pivots((ptr.len(), rows.len()), &ptr, &rows, &mut pivots)?;
    let unresolved = pivots
        .iter()
        .enumerate()
        .filter_map(|(i, &p)| (p == 0).then_some(i))
        .collect::<Vec<_>>();
    if unresolved.is_empty() {
        return None;
    }
    let isolated = |&i: &usize| ptr[i] == ptr[i + 1];
    if unresolved.iter().all(isolated) {
        Some(NullSupport::Isolated(unresolved))
    } else if unresolved.len() < n && !unresolved.iter().any(isolated) {
        Some(NullSupport::Coupled(unresolved))
    } else {
        None
    }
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
            let matrix = BlockJacobian::dense(DenseMatrix::from_row_slice(3, 3, &values));
            assert_eq!(null_support(&matrix), expected.map(NullSupport::Isolated));
        }
    }

    #[test]
    fn coupled_support_excludes_only_coordinates_forced_by_a_pivot() {
        let matrix = BlockJacobian::dense(DenseMatrix::from_row_slice(
            3,
            3,
            &[0., 1., 0., 1., -1., 1., 0., 2., 0.],
        ));
        assert_eq!(
            null_support(&matrix),
            Some(NullSupport::Coupled(vec![0, 2]))
        );
        let without_pivot =
            BlockJacobian::dense(DenseMatrix::from_row_slice(2, 2, &[1., 1., 2., 2.]));
        assert_eq!(null_support(&without_pivot), None);
    }

    #[test]
    fn even_a_tiny_nonzero_directional_residual_needs_a_unique_solve() {
        let mut kernel = CoordinateKernel::new(None);
        let mut out = vec![9.0; 1];
        let result = kernel.admit(
            &BlockJacobian::zeros(1, 1),
            &solve::AlgebraicProjectionBlock {
                rows: vec![0],
                y_indices: vec![3],
                ..Default::default()
            },
            true,
            &[f64::MIN_POSITIVE],
            &mut out,
            RuntimeSolveError::solve_ir("singular"),
        );
        assert!(result.is_err());
        assert!(kernel.coordinates.is_empty());
        assert_eq!(out[0], 9.0);
    }
}
