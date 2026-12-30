//! Storage for a narrow, symmetrically reordered CSC pattern.
#[cfg(test)]
mod tests;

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
        // Expose fixed packed strides and loop bounds to the generated solve.
        // Match the same pair we pass so the packing proof also covers the
        // specialization, including permutations and row exchanges.
        macro_rules! fixed_bands {
            ($($layout:tt),+) => {
                match (self.height, self.below) {
                    $($layout => self.solve_band($layout, rhs),)+
                    layout => self.solve_band(layout, rhs),
                }
            };
        }
        fixed_bands!((1, 0), (2, 0), (4, 1), (7, 2), (10, 3))
    }

    #[inline(always)]
    fn solve_band(&self, (height, below): (usize, i64), rhs: &mut [f64]) -> bool {
        panels::array_band_solve(
            (height, self.order.len()),
            &self.packed,
            below,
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
