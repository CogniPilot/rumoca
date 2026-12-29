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
    substitution: Option<Substitution>,
}

#[derive(Clone, Copy, Debug)]
enum Substitution {
    Pivoted,
    NaturalTridiagonal,
}

impl BandFactors {
    pub(super) fn usable(&self) -> bool {
        self.substitution.is_some()
    }

    pub(super) fn preserves_order(&self) -> bool {
        self.order.iter().copied().eq(1..=self.order.len() as i64)
    }

    pub(super) fn try_new(mut pattern: Pattern) -> Result<Self, Pattern> {
        let n = pattern.order.len();
        let nnz = pattern.rows.len();
        let limit = pattern.band_height_limit();
        let mut slots = vec![0; nnz];
        let (below, above, height) = panels::array_band_layout(
            (pattern.starts.len(), nnz, n),
            &pattern.starts,
            &pattern.rows,
            &mut pattern.order,
            limit,
            &mut slots,
        )
        .expect("checked square CSC pattern and permutation");
        if height == 0 {
            return Err(pattern);
        }
        let height = height as usize;
        Ok(Self {
            order: pattern.order,
            slots,
            below,
            above,
            height,
            packed: vec![0.0; height * n],
            pivots: vec![0; n],
            substitution: None,
        })
    }

    pub(super) fn refactor(&mut self, values: &[f64]) {
        self.substitution = None;
        self.packed.fill(0.0);
        for (&slot, &value) in self.slots.iter().zip(values) {
            self.packed[slot as usize - 1] = value;
        }
        if panels::array_band_factor(
            (self.height, self.order.len()),
            &mut self.packed,
            self.below,
            self.above,
            &mut self.pivots,
        ) == Some(true)
        {
            // Every refactor can change the pivots, even with fixed bandwidth.
            self.substitution = Some(
                if self.below == 1
                    && self.above == 1
                    && self.preserves_order()
                    && self.pivots == self.order
                {
                    Substitution::NaturalTridiagonal
                } else {
                    Substitution::Pivoted
                },
            );
        }
    }

    pub(super) fn solve_in_place(&self, rhs: &mut [f64]) -> bool {
        if rhs.len() != self.order.len() {
            return false;
        }
        match self.substitution {
            None => return false,
            Some(Substitution::NaturalTridiagonal) => {
                return panels::array_tridiagonal_solve(self.order.len(), &self.packed, rhs)
                    == Some(true);
            }
            Some(Substitution::Pivoted) => {}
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
