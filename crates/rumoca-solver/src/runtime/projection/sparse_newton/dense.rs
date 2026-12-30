//! Dense scaled Newton factorization reused while its system is unchanged.
//!
//! A block solve that keeps its Jacobian and scales fixed (the affine solve
//! and its original-residual refinement) previously rebuilt the scaled matrix
//! and refactored it on every right-hand side. The factorization is a pure
//! function of the Jacobian and the two scale vectors, so this owner keys it
//! on their exact bits and reuses it until any of them changes. Every solve
//! is therefore bit-identical to a fresh factorization.

#[cfg(test)]
mod tests;

use rumoca_eval_solve::linalg::DenseLu;
use rumoca_ir_solve::CompactPatternLayout;
use std::sync::Arc;

use super::super::BlockJacobian;
use super::super::scaling::{scaled_entries, scaled_jacobian};

#[derive(Clone, Default)]
pub(super) struct DenseNewtonFactor {
    key: Vec<u64>,
    layout: Option<Arc<CompactPatternLayout>>,
    lu: Option<DenseLu>,
}

impl DenseNewtonFactor {
    /// Overwrite the scaled right-hand side with the square LU solution.
    /// The caller owns fallback for a rejected factor or solve.
    pub(super) fn solve(
        &mut self,
        source: &BlockJacobian,
        rhs: &mut [f64],
        (rows, columns): (&[f64], &[f64]),
    ) -> bool {
        debug_assert!(source.is_square());
        self.prepare(source, rows, columns);
        self.lu.as_ref().is_some_and(|lu| lu.solve_mut(rhs))
    }

    fn prepare(&mut self, source: &BlockJacobian, rows: &[f64], columns: &[f64]) {
        let layout = source.compact_storage().map(|(layout, _)| layout);
        let values = source.stored_values().iter().chain(rows).chain(columns);
        let bits = values.map(|value| value.to_bits());
        let extent = [source.nrows() as u64, source.ncols() as u64];
        let same_shape = self.key.starts_with(&extent);
        // Identical packed entries can occupy different matrix coordinates.
        if same_shape
            && self.layout.as_ref() == layout
            && self.key[extent.len()..].iter().copied().eq(bits.clone())
        {
            return;
        }
        if same_shape && let Some(lu) = &mut self.lu {
            // A failed factorization invalidates the old solve in place.
            lu.refactor_with(scaled_entries(source, rows, columns));
        } else {
            self.lu = Some(scaled_jacobian(source, rows, columns).lu());
        }
        self.layout = layout.cloned();
        self.key.clear();
        self.key.extend(extent);
        self.key.extend(bits);
    }
}
