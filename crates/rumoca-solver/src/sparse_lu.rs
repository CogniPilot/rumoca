//! Pattern-keyed LU shared by projection Newton, mass matrices and the
//! linearly implicit integrators. The structure fixes the column order.
//! Only the numerical pivots and fill can change at refactorization.

mod band;
mod factor;
mod iteration;
#[rustfmt::skip]
mod lu2;
// SPEC_0021: Exception - generated kernels retain Modelica signatures, control flow and expressions.
#[allow(clippy::excessive_nesting, clippy::assign_op_pattern, clippy::double_parens,
        clippy::too_many_arguments, clippy::too_many_lines)]
#[rustfmt::skip]
mod panels;
#[cfg(test)]
mod sparse_tests;
mod symbolic;

use band::BandFactors;
use factor::SparseFactors;
pub use iteration::{DenseIterationLu, SparseIterationLu};
use rumoca_eval_solve::linalg::{DenseLu, DenseMatrix};

/// A square matrix with fixed coordinates in column-major order.
#[derive(Clone, Debug)]
pub struct SparseLuSystem {
    dimension: usize,
    coordinates: Box<[(usize, usize)]>,
    values: Box<[f64]>,
    factors: Factors,
    factor_values: Box<[f64]>,
    factorizations: u64,
    /// True when the last attempt, successful or rejected, has these exact inputs.
    current: bool,
}

#[derive(Clone, Debug)]
enum Factors {
    Small(Option<SmallLu>),
    Dense(Option<Box<DenseLu>>),
    Band(Box<BandFactors>),
    Sparse(Box<SparseFactors>),
}

impl Factors {
    fn new(n: usize, coordinates: &[(usize, usize)]) -> Self {
        if n <= 2 {
            Self::Small(None)
        } else if n.checked_mul(n) == Some(coordinates.len()) {
            Self::Dense(None)
        } else {
            match BandFactors::try_new(symbolic::Pattern::new(n, coordinates)) {
                Ok(band) => Self::Band(Box::new(band)),
                Err(pattern) => Self::Sparse(Box::new(SparseFactors::new(pattern))),
            }
        }
    }

    fn usable(&self) -> bool {
        match self {
            Self::Small(factor) => factor.is_some(),
            Self::Dense(factor) => factor.as_ref().is_some_and(|f| f.is_invertible()),
            Self::Band(factor) => factor.usable(),
            Self::Sparse(factor) => factor.usable(),
        }
    }

    fn refactor(&mut self, n: usize, coordinates: &[(usize, usize)], values: &[f64]) {
        match self {
            Self::Small(factor) => *factor = SmallLu::factor(n, coordinates, values),
            Self::Dense(Some(factor)) => {
                factor.refactor(values);
            }
            Self::Dense(slot) => {
                let matrix = DenseMatrix::from_column_major(n, n, values.to_vec());
                *slot = Some(Box::new(matrix.lu()));
            }
            Self::Band(factor) => factor.refactor(values),
            Self::Sparse(factor) => factor.refactor(values),
        }
    }
}

/// One or two rows, with an identity border for the scalar case. The
/// generated kernel owns pivoting and substitution, including row order.
#[derive(Clone, Debug)]
struct SmallLu([f64; 5]);

impl SmallLu {
    fn factor(n: usize, coordinates: &[(usize, usize)], values: &[f64]) -> Option<Self> {
        let mut block = [0.0; 4];
        if n == 1 {
            block[3] = 1.0;
        }
        for (&(row, column), &value) in coordinates.iter().zip(values) {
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
    /// Prepare a `dimension` x `dimension` system whose structural nonzeros are
    /// given as (row, column). Coalesce repeated positions before deciding
    /// whether every column is dense.
    #[must_use]
    pub fn new(
        dimension: usize,
        coordinates: impl IntoIterator<Item = (usize, usize)>,
    ) -> Option<Self> {
        let mut coordinates = coordinates.into_iter().collect::<Vec<_>>();
        if dimension == 0
            || coordinates
                .iter()
                .any(|&(r, c)| r >= dimension || c >= dimension)
        {
            return None;
        }
        coordinates.sort_unstable_by_key(|&(r, c)| (c, r));
        coordinates.dedup();
        if dimension > 2 && coordinates.len() < dimension {
            return None;
        }
        let factors = Factors::new(dimension, &coordinates);
        Some(Self::with_factors(dimension, coordinates, factors))
    }

    fn with_factors(dimension: usize, coordinates: Vec<(usize, usize)>, factors: Factors) -> Self {
        Self {
            dimension,
            values: vec![0.; coordinates.len()].into_boxed_slice(),
            factor_values: vec![0.; coordinates.len()].into_boxed_slice(),
            coordinates: coordinates.into_boxed_slice(),
            factors,
            factorizations: 0,
            current: false,
        }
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
            let n = self.dimension;
            return (row < n && column < n).then(|| column * n + row);
        }
        self.coordinates
            .binary_search_by_key(&(column, row), |&(r, c)| (c, r))
            .ok()
    }

    /// Fill coefficients and compare their bits with the last factorization.
    /// Changed values make the old solve unavailable immediately.
    pub fn fill(&mut self, mut value: impl FnMut(usize, usize, usize) -> f64) {
        self.current = false;
        let mut same = self.factorizations != 0;
        for (index, &(row, column)) in self.coordinates.iter().enumerate() {
            let coefficient = value(index, row, column);
            same &= coefficient.to_bits() == self.factor_values[index].to_bits();
            self.values[index] = coefficient;
        }
        self.current = same;
    }

    /// Reuse both successes and rejections only for bitwise identical inputs.
    pub fn refactor_if_changed(&mut self) -> bool {
        if self.current {
            #[cfg(rumoca_qualification)]
            crate::qualification::factor(true, self.factors.usable());
            return self.factors.usable();
        }
        self.factorizations = self.factorizations.saturating_add(1);
        self.factors
            .refactor(self.dimension, &self.coordinates, &self.values);
        // A fill overwrites every slot. Retain this exact input as the cache
        // key and use the previous key's allocation for the next fill.
        std::mem::swap(&mut self.factor_values, &mut self.values);
        self.current = true;
        let succeeded = self.factors.usable();
        #[cfg(rumoca_qualification)]
        crate::qualification::factor(false, succeeded);
        succeeded
    }

    #[cfg(test)]
    pub(crate) fn workspace_address(&self) -> usize {
        match &self.factors {
            Factors::Band(factor) => factor.storage().as_ptr() as usize,
            Factors::Sparse(factor) => factor.workspace_address(),
            Factors::Dense(Some(factor)) => std::ptr::from_ref(factor.as_ref()) as usize,
            _ => self.values.as_ptr().min(self.factor_values.as_ptr()) as usize,
        }
    }

    /// Overwrite `rhs` only when a matching, successful factorization exists.
    pub fn solve_in_place(&self, rhs: &mut [f64]) -> bool {
        if !self.current || rhs.len() != self.dimension {
            return false;
        }
        match &self.factors {
            Factors::Small(Some(small)) => {
                small.solve_in_place(rhs);
                true
            }
            Factors::Small(None) | Factors::Dense(None) => false,
            Factors::Dense(Some(factor)) => factor.solve_mut(rhs),
            Factors::Band(factor) => factor.solve_in_place(rhs),
            Factors::Sparse(factor) => factor.solve_in_place(rhs),
        }
    }

    /// A fresh solution for immutable factors or callers retaining the RHS.
    pub(crate) fn solve(&self, rhs: &[f64]) -> Option<Vec<f64>> {
        let mut values = rhs.to_vec();
        (self.solve_in_place(&mut values) && values.iter().all(|x| x.is_finite())).then_some(values)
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
        let system = SparseLuSystem::new(1, [(0, 0)]).expect("structure");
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
        let clone = system.clone();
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
