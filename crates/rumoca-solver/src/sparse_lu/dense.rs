//! A complete CSC pattern is already column-major dense storage. Factor a
//! copy so callers can keep filling and comparing the original coefficients.

use faer::{
    Conj, MatMut, MatRef, Par,
    dyn_stack::{MemStack, StackReq},
    linalg::lu::partial_pivoting::{factor, solve},
    perm::Perm,
};

use rumoca_eval_solve::dense_basis::with_wide_registers;

use super::LuWorkspace;

#[derive(Clone)]
pub(super) struct DenseLu {
    dimension: usize,
    values: Box<[f64]>,
    /// Only successful factorization issues a permutation for these values.
    permutation: Option<Perm<usize>>,
}

impl DenseLu {
    pub(super) fn for_complete_pattern(
        matrix: &faer::sparse::SparseColMat<usize, f64>,
    ) -> Option<Self> {
        let dimension = matrix.nrows();
        let entries = matrix.val().len();
        // The square CSC construction sorts and merges repeated coordinates.
        // Exactly n² stored entries proves that every column is 0..n, in order.
        if matrix.ncols() != dimension || dimension.checked_mul(dimension)? != entries {
            return None;
        }
        Some(Self {
            dimension,
            values: vec![0.0; entries].into_boxed_slice(),
            permutation: None,
        })
    }

    pub(super) fn scratch(&self, par: Par) -> StackReq {
        let n = self.dimension;
        StackReq::any_of(&[
            factor::lu_in_place_scratch::<usize, f64>(n, n, par, Default::default()),
            solve::solve_in_place_scratch::<usize, f64>(n, 1, par),
        ])
    }

    pub(super) fn usable(&self) -> bool {
        self.permutation.is_some()
    }

    pub(super) fn refactor(&mut self, values: &[f64], workspace: &mut LuWorkspace) {
        let n = self.dimension;
        let (mut forward, mut inverse) = self
            .permutation
            .take()
            .map(Perm::into_arrays)
            .unwrap_or_else(|| (vec![0; n].into_boxed_slice(), vec![0; n].into_boxed_slice()));
        self.values.copy_from_slice(values);
        with_wide_registers(|| {
            factor::lu_in_place(
                MatMut::from_column_major_slice_mut(&mut self.values, n, n),
                &mut forward,
                &mut inverse,
                workspace.parallelism,
                MemStack::new(&mut workspace.storage),
                Default::default(),
            );
        });
        // faer also returns factors for singular matrices. Reject a zero
        // pivot or a nonfinite factor before any right-hand side can use it.
        if self.values.iter().all(|v| v.is_finite())
            && self.values.iter().step_by(n + 1).all(|&v| v != 0.0)
        {
            self.permutation = Some(Perm::new_checked(forward, inverse, n));
        }
    }

    pub(super) fn solve_in_place(&self, rhs: &mut [f64], workspace: &mut LuWorkspace) -> bool {
        let Some(pivots) = &self.permutation else {
            return false;
        };
        let n = self.dimension;
        // faer accepts the two triangles of the same in-place factor.
        let factors = MatRef::from_column_major_slice(&self.values, n, n);
        with_wide_registers(|| {
            solve::solve_in_place_with_conj(
                factors,
                factors,
                pivots.as_ref(),
                Conj::No,
                MatMut::from_column_major_slice_mut(rhs, n, 1),
                workspace.parallelism,
                MemStack::new(&mut workspace.storage),
            );
        });
        true
    }
}
