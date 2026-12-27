//! Pattern-keyed sparse LU shared by the projection Newton and the
//! linearly implicit integrators.
//!
//! The compressed-column structure is fixed at construction, so the symbolic
//! factorization is computed once; a numeric factorization is redone only when
//! a stored value changed bitwise since the last one. Callers write values in
//! storage order (`coordinates`) and keep any scaling of their own.

mod iteration;
#[rustfmt::skip]
mod lu2;
pub use iteration::SparseIterationLu;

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
    symbolic: SymbolicLu<usize>,
    factorization: NumericFactor,
    factor_values: Box<[u64]>,
    factorizations: u64,
    workspace: SparseWorkspace,
}

#[derive(Clone, Default)]
enum NumericFactor {
    #[default]
    Unfactored,
    Small(Option<SmallLu>),
    Ready(NumericLu<usize, f64>),
    Rejected(NumericLu<usize, f64>),
}

impl NumericFactor {
    fn usable(&self) -> bool {
        matches!(self, Self::Ready(_) | Self::Small(Some(_)))
    }

    fn into_storage(self) -> NumericLu<usize, f64> {
        match self {
            Self::Unfactored | Self::Small(_) => NumericLu::new(),
            Self::Ready(numeric) | Self::Rejected(numeric) => numeric,
        }
    }
}

/// One or two rows, with an identity border for the scalar case. The
/// generated kernel owns pivoting and substitution, including row order.
#[derive(Clone)]
struct SmallLu([f64; 5]);

impl SmallLu {
    fn factor(system: &SparseLuSystem) -> Option<Self> {
        let mut block = [0.0; 4];
        if system.matrix.nrows() == 1 {
            block[3] = 1.0;
        }
        for (&(row, column), &value) in system.coordinates.iter().zip(system.matrix.val()) {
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
    /// `None` when faer rejects the structure or its symbolic factorization.
    #[must_use]
    pub fn new(
        dimension: usize,
        coordinates: impl IntoIterator<Item = (usize, usize)>,
    ) -> Option<Self> {
        let structure = coordinates
            .into_iter()
            .map(|(row, column)| (column, row))
            .collect::<std::collections::BTreeSet<_>>();
        let triplets = structure
            .into_iter()
            .map(|(column, row)| Triplet::new(row, column, 0.0))
            .collect::<Vec<_>>();
        let matrix = SparseColMat::try_new_from_triplets(dimension, dimension, &triplets).ok()?;
        let symbolic = factorize_symbolic_lu(matrix.symbolic(), Default::default()).ok()?;
        let workspace = SparseWorkspace::new(&symbolic, faer::get_global_parallelism())?;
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
            symbolic,
            factorization: NumericFactor::Unfactored,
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
            let Some(workspace) = SparseWorkspace::new(&self.symbolic, parallelism) else {
                return false;
            };
            self.workspace = workspace;
        }
        if !matches!(self.factorization, NumericFactor::Unfactored)
            && self
                .matrix
                .val()
                .iter()
                .zip(&self.factor_values)
                .all(|(value, cached)| value.to_bits() == *cached)
        {
            #[cfg(rumoca_qualification)]
            crate::qualification::factor(true, self.factorization.usable());
            return self.factorization.usable();
        }
        self.factorizations = self.factorizations.saturating_add(1);
        self.factorization = match self.matrix.nrows() {
            1 | 2 => NumericFactor::Small(SmallLu::factor(self)),
            _ => self.sparse_factor(parallelism),
        };
        let succeeded = self.factorization.usable();
        #[cfg(rumoca_qualification)]
        crate::qualification::factor(false, succeeded);
        for (cached, value) in self.factor_values.iter_mut().zip(self.matrix.val()) {
            *cached = value.to_bits();
        }
        succeeded
    }

    fn sparse_factor(&mut self, parallelism: Par) -> NumericFactor {
        let mut numeric = std::mem::take(&mut self.factorization).into_storage();
        let succeeded = self
            .symbolic
            .factorize_numeric_lu(
                &mut numeric,
                self.matrix.as_ref(),
                parallelism,
                MemStack::new(&mut self.workspace.storage),
                Default::default(),
            )
            .is_ok();
        if succeeded {
            NumericFactor::Ready(numeric)
        } else {
            NumericFactor::Rejected(numeric)
        }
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
        let numeric = match &self.factorization {
            NumericFactor::Small(Some(small)) => {
                small.solve_in_place(rhs);
                return true;
            }
            NumericFactor::Ready(numeric) => numeric,
            _ => return false,
        };
        let rows = rhs.len();
        // Only checked factorization of this owner's immutable CSC structure
        // constructs Ready; cloning preserves that pair, and refactoring takes
        // it out of Ready before mutating numeric storage.
        let factor = LuRef::new_unchecked(&self.symbolic, numeric);
        factor.solve_in_place_with_conj(
            Conj::No,
            MatMut::from_column_major_slice_mut(rhs, rows, 1),
            self.workspace.parallelism,
            MemStack::new(&mut self.workspace.storage),
        );
        true
    }
}

struct SparseWorkspace {
    parallelism: Par,
    requirements: StackReq,
    storage: MemBuffer,
}

impl SparseWorkspace {
    fn new(symbolic: &SymbolicLu<usize>, parallelism: Par) -> Option<Self> {
        let requirements = StackReq::any_of(&[
            symbolic.factorize_numeric_lu_scratch::<f64>(parallelism, Default::default()),
            symbolic.solve_in_place_scratch::<f64>(1, parallelism),
        ]);
        Some(Self {
            parallelism,
            requirements,
            storage: MemBuffer::try_new(requirements).ok()?,
        })
    }
}

impl Clone for SparseWorkspace {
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
}
