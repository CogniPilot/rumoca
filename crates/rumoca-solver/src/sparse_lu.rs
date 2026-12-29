//! Pattern-keyed sparse LU shared by the projection Newton and the
//! linearly implicit integrators.
//!
//! The compressed-column structure fixes the storage and factorization
//! strategy at construction. Numeric factorization repeats only when
//! a stored value changed bitwise since the last one. Callers write values in
//! storage order (`coordinates`) and keep any scaling of their own.

mod dense;
mod iteration;
#[rustfmt::skip]
mod lu2;
mod one_matrix;
mod wide_registers;
use dense::DenseLu;
pub use iteration::SparseIterationLu;
pub(crate) use one_matrix::OneMatrixLu;

use wide_registers::with_wide_registers;

use faer::{
    Conj, MatMut, Par,
    dyn_stack::{MemBuffer, MemStack, StackReq},
    sparse::{
        SparseColMat, Triplet,
        linalg::lu::{LuRef, NumericLu, SymbolicLu, factorize_symbolic_lu},
    },
};

/// A square sparse matrix of fixed structure and its LU factors.
#[derive(Clone)]
pub struct SparseLuSystem {
    matrix: SparseColMat<usize, f64>,
    coordinates: Box<[(usize, usize)]>,
    factors: Factors,
    factor_values: Box<[u64]>,
    factorizations: u64,
    workspace: LuWorkspace,
}

/// The immutable CSC structure determines the representation once. All
/// three paths share the exact coefficient key, including rejected factors.
#[derive(Clone)]
enum Factors {
    Small(Option<SmallLu>),
    Dense(DenseLu),
    Sparse(Box<SparseFactors>),
}

impl Factors {
    fn new(matrix: &SparseColMat<usize, f64>) -> Option<Self> {
        let n = matrix.nrows();
        if n == 0 {
            return None;
        }
        if n <= 2 {
            return Some(Self::Small(None));
        }
        if let Some(dense) = DenseLu::for_complete_pattern(matrix) {
            return Some(Self::Dense(dense));
        }
        Some(Self::Sparse(Box::new(SparseFactors {
            symbolic: factorize_symbolic_lu(matrix.symbolic(), Default::default()).ok()?,
            numeric: NumericFactor::Unfactored,
        })))
    }

    fn usable(&self) -> bool {
        match self {
            Self::Small(factor) => factor.is_some(),
            Self::Dense(factor) => factor.usable(),
            Self::Sparse(factor) => matches!(factor.numeric, NumericFactor::Ready(_)),
        }
    }
}

#[derive(Clone)]
struct SparseFactors {
    symbolic: SymbolicLu<usize>,
    numeric: NumericFactor,
}

#[derive(Clone, Default)]
enum NumericFactor {
    #[default]
    Unfactored,
    Ready(NumericLu<usize, f64>),
    Rejected(NumericLu<usize, f64>),
}

/// One or two rows, with an identity border for the scalar case. The
/// generated kernel owns pivoting and substitution, including row order.
#[derive(Clone)]
struct SmallLu([f64; 5]);

impl SmallLu {
    fn factor(matrix: &SparseColMat<usize, f64>, coordinates: &[(usize, usize)]) -> Option<Self> {
        let mut block = [0.0; 4];
        if matrix.nrows() == 1 {
            block[3] = 1.0;
        }
        for (&(row, column), &value) in coordinates.iter().zip(matrix.val()) {
            block[2 * row + column] = value;
        }
        let factors = lu2::factor(block);
        (factors.iter().all(|v| v.is_finite()) && lu2::nonsingular(factors) == [1.0])
            .then_some(Self(factors))
    }

    fn solve_in_place(&self, rhs: &mut [f64]) {
        let [a, b, c, d, p] = self.0;
        let result = lu2::solve([a, b, c, d, p, rhs[0], rhs.get(1).copied().unwrap_or(0.0)]);
        rhs.copy_from_slice(&result[..rhs.len()]);
    }
}

impl SparseLuSystem {
    /// Prepare a `dimension` x `dimension` system whose structural nonzeros
    /// are `coordinates` (row, column); repeated coordinates are stored once.
    /// `None` for zero width, invalid coordinates, or rejected symbolic factorization.
    #[must_use]
    pub fn new(
        dimension: usize,
        coordinates: impl IntoIterator<Item = (usize, usize)>,
    ) -> Option<Self> {
        let triplets = coordinates
            .into_iter()
            .map(|(row, column)| Triplet::new(row, column, 0.0))
            .collect::<Vec<_>>();
        let matrix = SparseColMat::try_new_from_triplets(dimension, dimension, &triplets).ok()?;
        let factors = Factors::new(&matrix)?;
        let workspace = LuWorkspace::new(&factors, faer::get_global_parallelism())?;
        let coordinates = matrix
            .as_ref()
            .triplet_iter()
            .map(|entry| (entry.row, entry.col))
            .collect::<Vec<_>>()
            .into_boxed_slice();
        let factor_values = vec![0; coordinates.len()].into_boxed_slice();
        Some(Self {
            matrix,
            coordinates,
            factors,
            factor_values,
            factorizations: 0,
            workspace,
        })
    }

    /// (row, column) of each stored value, in storage (column-major) order.
    #[must_use]
    pub fn coordinates(&self) -> &[(usize, usize)] {
        &self.coordinates
    }

    /// Storage index of `(row, column)`, if it is structural.
    #[must_use]
    pub fn position(&self, row: usize, column: usize) -> Option<usize> {
        if matches!(self.factors, Factors::Dense(_)) {
            let n = self.matrix.nrows();
            return (row < n && column < n).then(|| column * n + row);
        }
        self.coordinates
            .binary_search_by(|&(r, c)| c.cmp(&column).then(r.cmp(&row)))
            .ok()
    }

    /// Set every stored value from its storage index and (row, column).
    pub fn fill(&mut self, mut value: impl FnMut(usize, usize, usize) -> f64) {
        let stored = self.matrix.val_mut().iter_mut();
        for (index, (stored, &(row, column))) in stored.zip(&self.coordinates).enumerate() {
            *stored = value(index, row, column);
        }
    }

    /// Factor the current values unless they are bitwise those of the last
    /// factorization. Returns whether usable factors are held.
    pub fn refactor_if_changed(&mut self) -> bool {
        let parallelism = faer::get_global_parallelism();
        if parallelism != self.workspace.parallelism {
            let Some(workspace) = LuWorkspace::new(&self.factors, parallelism) else {
                return false;
            };
            self.workspace = workspace;
        }
        if self.factorizations != 0
            && self
                .matrix
                .val()
                .iter()
                .zip(&self.factor_values)
                .all(|(value, cached)| value.to_bits() == *cached)
        {
            #[cfg(rumoca_qualification)]
            crate::qualification::factor(true, self.factors.usable());
            return self.factors.usable();
        }
        self.factorizations = self.factorizations.saturating_add(1);
        match &mut self.factors {
            Factors::Small(small) => *small = SmallLu::factor(&self.matrix, &self.coordinates),
            Factors::Dense(dense) => dense.refactor(self.matrix.val(), &mut self.workspace),
            Factors::Sparse(sparse) => sparse.refactor(&self.matrix, &mut self.workspace),
        }
        let succeeded = self.factors.usable();
        #[cfg(rumoca_qualification)]
        crate::qualification::factor(false, succeeded);
        for (cached, value) in self.factor_values.iter_mut().zip(self.matrix.val()) {
            *cached = value.to_bits();
        }
        succeeded
    }

    /// Address of the solve workspace, so tests can tell a reused workspace
    /// from a fresh one (a clone allocates its own).
    #[cfg(test)]
    pub(crate) fn workspace_address(&self) -> usize {
        self.workspace.storage.as_ptr() as usize
    }

    /// Overwrite `rhs` with the solution of the last successful factorization.
    /// Returns `false`, leaving `rhs` unchanged, when none is held.
    pub fn solve_in_place(&mut self, rhs: &mut [f64]) -> bool {
        if rhs.len() != self.matrix.nrows() {
            return false;
        }
        match &self.factors {
            Factors::Small(Some(small)) => {
                small.solve_in_place(rhs);
                true
            }
            Factors::Small(None) => false,
            Factors::Dense(dense) => dense.solve_in_place(rhs, &mut self.workspace),
            Factors::Sparse(sparse) => sparse.solve_in_place(rhs, &mut self.workspace),
        }
    }
}

impl SparseFactors {
    fn refactor(&mut self, matrix: &SparseColMat<usize, f64>, workspace: &mut LuWorkspace) {
        let mut numeric = match std::mem::take(&mut self.numeric) {
            NumericFactor::Unfactored => NumericLu::new(),
            NumericFactor::Ready(stored) | NumericFactor::Rejected(stored) => stored,
        };
        let succeeded = with_wide_registers(|| {
            self.symbolic
                .factorize_numeric_lu(
                    &mut numeric,
                    matrix.as_ref(),
                    workspace.parallelism,
                    MemStack::new(&mut workspace.storage),
                    Default::default(),
                )
                .is_ok()
        });
        self.numeric = if succeeded {
            NumericFactor::Ready(numeric)
        } else {
            NumericFactor::Rejected(numeric)
        };
    }

    fn solve_in_place(&self, rhs: &mut [f64], workspace: &mut LuWorkspace) -> bool {
        let NumericFactor::Ready(numeric) = &self.numeric else {
            return false;
        };
        let rows = rhs.len();
        // Only checked factorization of this owner's immutable CSC structure
        // constructs Ready; cloning preserves that pair, and refactoring takes
        // it out of Ready before mutating numeric storage.
        let factor = LuRef::new_unchecked(&self.symbolic, numeric);
        with_wide_registers(|| {
            factor.solve_in_place_with_conj(
                Conj::No,
                MatMut::from_column_major_slice_mut(rhs, rows, 1),
                workspace.parallelism,
                MemStack::new(&mut workspace.storage),
            );
        });
        true
    }
}

struct LuWorkspace {
    parallelism: Par,
    requirements: StackReq,
    storage: MemBuffer,
}

impl LuWorkspace {
    fn new(factors: &Factors, parallelism: Par) -> Option<Self> {
        let requirements = match factors {
            Factors::Small(_) => StackReq::EMPTY,
            Factors::Dense(dense) => dense.scratch(parallelism),
            Factors::Sparse(sparse) => StackReq::any_of(&[
                sparse
                    .symbolic
                    .factorize_numeric_lu_scratch::<f64>(parallelism, Default::default()),
                sparse
                    .symbolic
                    .solve_in_place_scratch::<f64>(1, parallelism),
            ]),
        };
        Some(Self {
            parallelism,
            requirements,
            storage: MemBuffer::try_new(requirements).ok()?,
        })
    }
}

impl Clone for LuWorkspace {
    fn clone(&self) -> Self {
        Self {
            parallelism: self.parallelism,
            requirements: self.requirements,
            storage: MemBuffer::new(self.requirements),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn repeated_coordinates_are_stored_once_in_column_order() {
        let system = SparseLuSystem::new(2, [(1, 0), (0, 0), (1, 0), (1, 1)]).expect("structure");
        assert_eq!(system.coordinates(), &[(0, 0), (1, 0), (1, 1)]);
        assert_eq!(system.position(1, 0), Some(1));
        assert_eq!(system.position(0, 1), None);
    }

    #[test]
    fn solves_and_skips_an_unchanged_refactor() {
        // [[2, 0], [1, 4]] x = [2, 9] has x = [1, 2].
        let mut system = SparseLuSystem::new(2, [(0, 0), (1, 0), (1, 1)]).expect("structure");
        system.fill(|_, row, column| [[2.0, 0.0], [1.0, 4.0]][row][column]);
        assert!(system.refactor_if_changed());
        assert!(system.refactor_if_changed());
        let mut rhs = [2.0, 9.0];
        assert!(system.solve_in_place(&mut rhs));
        assert!((rhs[0] - 1.0).abs() < 1.0e-15 && (rhs[1] - 2.0).abs() < 1.0e-15);
    }

    #[test]
    fn an_unfactored_system_does_not_solve() {
        let mut system = SparseLuSystem::new(1, [(0, 0)]).expect("structure");
        let mut rhs = [3.0];
        assert!(!system.solve_in_place(&mut rhs));
        assert_eq!(rhs, [3.0]);
    }

    #[test]
    fn pivoting_and_singularity_agree_with_exact_integer_matrices() {
        let mut system = SparseLuSystem::new(2, [(0, 0), (0, 1), (1, 0), (1, 1)]).unwrap();
        // Exhaust all four entries in -2..=2, including zero columns and pivot ties.
        for index in 0..625 {
            let [a, b, c, d] = [1, 5, 25, 125].map(|place| index / place % 5 - 2);
            system.fill(|_, row, column| f64::from([[a, b], [c, d]][row][column]));
            let regular = a * d != b * c;
            assert_eq!(system.refactor_if_changed(), regular);
            let mut rhs = [f64::from(2 * a - b), f64::from(2 * c - d)];
            let before = rhs;
            assert_eq!(system.solve_in_place(&mut rhs), regular);
            if regular {
                assert!((rhs[0] - 2.0).abs() < 1e-14 && (rhs[1] + 1.0).abs() < 1e-14);
            } else {
                assert_eq!(rhs, before);
            }
        }
    }

    #[test]
    fn a_uniform_scale_cannot_lose_an_invertible_pair_to_determinant_overflow_or_underflow() {
        let mut system = SparseLuSystem::new(2, [(0, 1), (1, 0), (1, 1)]).unwrap();
        for scale in [1e-200, 1e200] {
            system.fill(|_, _, _| scale);
            assert!(system.refactor_if_changed());
            for (b, expected) in [([scale, scale], [0.0, 1.0]), ([0.0, scale], [1.0, 0.0])] {
                let mut rhs = b;
                assert!(system.solve_in_place(&mut rhs));
                assert_eq!(rhs, expected);
            }
        }
    }

    #[test]
    fn scalar_shift_rejection_is_cached_and_recovery_gets_fresh_factors() {
        let mut matrix = SparseIterationLu::new(1, &[vec![0]]).unwrap();
        let mut out = [0.0];
        matrix.scatter_column(0, &[1.0]);
        assert!(matrix.factor(0.5));
        matrix.solve_into(&[4.0], &mut out);
        assert_eq!(out, [8.0]);
        for _ in 0..2 {
            assert!(!matrix.factor(1.0));
            matrix.solve_into(&[4.0], &mut out);
            assert!(out[0].is_nan());
        }
        assert_eq!(matrix.factorizations(), 2);
        assert!(matrix.factor(2.0));
        assert!(matrix.factor(2.0));
        assert_eq!(matrix.factorizations(), 3);
        matrix.solve_into(&[4.0], &mut out);
        assert_eq!(out, [-4.0]);
    }

    #[test]
    fn replacing_one_column_invalidates_a_pivoted_shift() {
        let mut matrix = SparseIterationLu::new(2, &[vec![1, 0], vec![0, 1]]).unwrap();
        let mut out = [0.0; 2];
        matrix.scatter_column(0, &[1.0, 3.0]);
        matrix.scatter_column(1, &[2.0, 1.0]);
        assert!(matrix.factor(1.0));
        matrix.solve_into(&[-4.0, -3.0], &mut out);
        assert_eq!(out, [1.0, 2.0]);
        matrix.scatter_column(0, &[f64::NAN, 0.0]);
        matrix.solve_into(&[1.0, 2.0], &mut out);
        assert!(out.iter().all(|x| x.is_nan()));
        assert!(!matrix.factor(1.0));
        matrix.clear();
        assert!(matrix.factor(1.0));
        matrix.solve_into(&[1.0, 2.0], &mut out);
        assert_eq!(out, [1.0, 2.0]);
    }

    fn complete(n: usize) -> SparseLuSystem {
        let entries = (0..n).rev().flat_map(|r| (0..n).map(move |c| (r, c)));
        SparseLuSystem::new(n, entries.chain([(0, 0), (0, 0)])).expect("complete pattern")
    }

    #[test]
    fn only_complete_patterns_admit_direct_column_major_addressing() {
        let dense = complete(4);
        assert!(matches!(dense.factors, Factors::Dense(_)));
        for (slot, &(row, col)) in dense.coordinates().iter().enumerate() {
            assert_eq!(slot, col * 4 + row);
            assert_eq!(dense.position(row, col), Some(slot));
        }
        assert_eq!(dense.position(4, 0), None);
        assert_eq!(dense.position(0, usize::MAX), None);
        let entries = dense
            .coordinates()
            .iter()
            .copied()
            .filter(|&pos| pos != (3, 1));
        let partial = SparseLuSystem::new(4, entries.chain([(1, 3)])).unwrap();
        assert!(matches!(partial.factors, Factors::Sparse(_)));
        assert_eq!(partial.position(3, 1), None);
        assert!(SparseLuSystem::new(3, [(3, 1)]).is_none());
        assert!(SparseLuSystem::new(0, []).is_none());
    }

    #[test]
    fn pivoted_dense_factors_reject_singular_and_nonfinite_replacements() {
        let mut system = complete(3);
        let matrix = [[0., 2., 3.], [0., 0., -1.], [4., 5., 6.]];
        let mut b = [7., -3., 17.];
        assert!(!system.solve_in_place(&mut b));
        system.fill(|_, i, j| matrix[i][j]);
        assert!(system.refactor_if_changed());
        assert!(system.refactor_if_changed());
        let mut clone = system.clone();
        assert_ne!(system.workspace_address(), clone.workspace_address());
        assert!(system.solve_in_place(&mut b));
        assert_eq!(b, [1., -1., 3.]);
        for (index, value) in [0., f64::INFINITY, f64::NAN].into_iter().enumerate() {
            let mut replacement = matrix;
            replacement[2][0] = value;
            system.fill(|_, i, j| replacement[i][j]);
            for _ in 0..2 {
                assert!(!system.refactor_if_changed());
                assert!(!system.solve_in_place(&mut b));
                assert_eq!(b, [1., -1., 3.]);
            }
            assert_eq!(system.factorizations, index as u64 + 2);
        }
        let mut original_rhs = [7.0, -3.0, 17.0];
        assert!(clone.solve_in_place(&mut original_rhs));
        assert_eq!(original_rhs, b);
        let mut restored = [7., -3., 17.];
        system.fill(|_, i, j| matrix[i][j]);
        assert!(system.refactor_if_changed());
        assert!(system.solve_in_place(&mut restored));
        assert_eq!(restored, [1., -1., 3.]);
        let mut short = [4.; 2];
        assert!(!system.solve_in_place(&mut short));
        assert_eq!(short, [4.; 2]);
    }

    #[test]
    fn complete_iteration_pattern_includes_the_injected_diagonal() {
        let mut shifted = SparseIterationLu::new(3, &[vec![2, 1], vec![2, 0], vec![1, 0]]).unwrap();
        assert_eq!(shifted.stored_entries(), 9);
        shifted.scatter_column(0, &[0., 2., 0.]);
        shifted.scatter_column(1, &[1., 0., 0.]);
        shifted.scatter_column(2, &[0., 0., 0.]);
        let mut out = [0.; 3];
        for h in [1., 0.5, 0.25, 0.25] {
            assert!(shifted.factor(h));
            shifted.solve_into(&[1. + h, -1. - 2. * h, 4.], &mut out);
            assert_eq!(out, [1., -1., 4.]);
        }
        assert_eq!(shifted.factorizations(), 3);
    }
}
