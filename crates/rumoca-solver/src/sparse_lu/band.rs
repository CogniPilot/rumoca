//! Storage for a narrow, symmetrically reordered CSC pattern.
use super::{panels, symbolic::Pattern};

#[derive(Clone, Debug)]
pub(super) struct BandFactors {
    order: Vec<i64>,
    slots: Vec<i64>,
    below: i64,
    above: i64,
    height: usize,
    packed: Vec<f64>,
    pivots: Vec<i64>,
    pub(super) valid: bool,
}

impl BandFactors {
    /// Keep the panel path if a full band would cost more than the row and
    /// value buffers of the first sparse capacity doubling, or a dense matrix.
    pub(super) fn try_new(pattern: Pattern) -> Result<Self, Pattern> {
        let n = pattern.order.len();
        let nnz = pattern.rows.len();
        let mut order = pattern.order.clone();
        let mut slots = vec![0; nnz];
        let Some((below, above, height)) = panels::array_band_layout(
            (pattern.starts.len(), nnz, n),
            &pattern.starts,
            &pattern.rows,
            &mut order,
            &mut slots,
        ) else {
            return Err(pattern);
        };
        let height = height as usize;
        let len = height.saturating_mul(n);
        if height > n || len > nnz.saturating_mul(4) {
            return Err(pattern);
        }
        Ok(Self {
            order,
            slots,
            below,
            above,
            height,
            packed: vec![0.0; len],
            pivots: vec![0; n],
            valid: false,
        })
    }

    pub(super) fn refactor(&mut self, values: &[f64]) {
        self.valid = false;
        self.packed.fill(0.0);
        for (&slot, &value) in self.slots.iter().zip(values) {
            self.packed[slot as usize - 1] = value;
        }
        self.valid = panels::array_band_factor(
            (self.height, self.order.len()),
            &mut self.packed,
            self.below,
            self.above,
            &mut self.pivots,
        ) == Some(true);
    }

    pub(super) fn solve_in_place(&self, rhs: &mut [f64]) -> bool {
        if !self.valid || rhs.len() != self.order.len() {
            return false;
        }
        panels::array_band_solve(
            (self.height, self.order.len()),
            &self.packed,
            self.below,
            &self.pivots,
            &self.order,
            rhs,
        ) == Some(true)
    }

    #[cfg(test)]
    pub(super) fn storage(&self) -> &[f64] {
        &self.packed
    }
}
