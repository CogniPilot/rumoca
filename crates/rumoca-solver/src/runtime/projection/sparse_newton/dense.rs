//! Dense scaled Newton factorization reused while its system is unchanged.
//!
//! A block solve that keeps its Jacobian and scales fixed (the affine solve
//! and its original-residual refinement) previously rebuilt the scaled matrix
//! and refactored it on every right-hand side. The factorization is a pure
//! function of the Jacobian and the two scale vectors, so this owner keys it
//! on their exact bits and reuses it until any of them changes. Every solve
//! is therefore bit-identical to a fresh factorization.

use rumoca_eval_solve::linalg::{DenseLu, DenseMatrix};

use super::super::scaling::scaled_jacobian;

#[derive(Clone, Default)]
pub(super) struct DenseNewtonFactor {
    key: Vec<u64>,
    factor: Option<Factor>,
}

#[derive(Clone)]
struct Factor {
    scaled: DenseMatrix,
    lu: DenseLu,
}

impl DenseNewtonFactor {
    /// Solve the scaled square system for `rhs`, falling back to the
    /// rank-deficient least-squares solve exactly as a fresh factorization.
    pub(super) fn solve(
        &mut self,
        source: &super::super::BlockJacobian,
        rhs: &[f64],
        scales: (&[f64], &[f64]),
        tolerance: f64,
        allow_rank_deficient_fallback: bool,
    ) -> Option<Vec<f64>> {
        let (row_scales, variable_scales) = scales;
        if source.nrows() != source.ncols() {
            // A non-square system has no LU; only the least-squares fallback
            // can answer, exactly as for a fresh solve.
            return allow_rank_deficient_fallback
                .then(|| scaled_jacobian(source, row_scales, variable_scales))
                .and_then(|scaled| scaled.least_squares(rhs, tolerance));
        }
        let dense = source.as_dense();
        let factor = self.prepare(&dense, source, (row_scales, variable_scales))?;
        let direct = factor.lu.solve(rhs);
        if allow_rank_deficient_fallback {
            direct.or_else(|| factor.scaled.clone().least_squares(rhs, tolerance))
        } else {
            direct
        }
    }

    fn prepare(
        &mut self,
        dense: &DenseMatrix,
        source: &super::super::BlockJacobian,
        (row_scales, variable_scales): (&[f64], &[f64]),
    ) -> Option<&Factor> {
        let unchanged = self.factor.is_some()
            && self.key.len()
                == 2 + dense.as_slice().len() + row_scales.len() + variable_scales.len()
            && self.key[0] == source.nrows() as u64
            && self.key[1] == source.ncols() as u64
            && dense
                .as_slice()
                .iter()
                .chain(row_scales)
                .chain(variable_scales)
                .zip(&self.key[2..])
                .all(|(value, bits)| value.to_bits() == *bits);
        if unchanged {
            return self.factor.as_ref();
        }
        self.key.clear();
        self.key.push(source.nrows() as u64);
        self.key.push(source.ncols() as u64);
        self.key.extend(
            dense
                .as_slice()
                .iter()
                .chain(row_scales)
                .chain(variable_scales)
                .map(|value| value.to_bits()),
        );
        let scaled = scaled_jacobian(source, row_scales, variable_scales);
        let lu = scaled.clone().lu();
        Some(&*self.factor.insert(Factor { scaled, lu }))
    }
}
