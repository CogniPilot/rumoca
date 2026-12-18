use super::AncestryElimination;
use crate::{CompactPatternLayout, StructuralPattern};

/// Structural closure of diagonal-weighted Jacobian rows in an ancestry
/// pattern. The tensor operations and their numeric order remain with the
/// original owner. Target preparation can use this view without expanding
/// the outer product.
#[derive(Debug)]
pub struct AncestryRankUpdates<'source> {
    elimination: &'source AncestryElimination,
    jacobian: &'source StructuralPattern,
}

impl AncestryElimination {
    /// Admit `Jᵀ W J` with diagonal `W` when each Jacobian row reads only
    /// coordinates from one ancestry prefix. The deepest coordinate's
    /// checked prefix contains all earlier supported coordinates. Every
    /// pair thus has an entry in the original lower triangle.
    pub fn rank_updates<'source>(
        &'source self,
        jacobian: &'source StructuralPattern,
    ) -> Option<AncestryRankUpdates<'source>> {
        if jacobian.columns() as usize != self.layout().rows() {
            return None;
        }
        for row in 0..jacobian.rows() as usize {
            let mut previous = None;
            let mut one_path = true;
            jacobian.visit_row_columns(row, &mut |column| {
                // Prefix inclusion is transitive, so it suffices to check
                // successive supported coordinates in the ordered row.
                one_path &= previous
                    .replace(column)
                    .is_none_or(|ancestor| self.layout().slot(column, ancestor).is_some());
            });
            if !one_path {
                return None;
            }
        }
        Some(AncestryRankUpdates {
            elimination: self,
            jacobian,
        })
    }
}

impl AncestryRankUpdates<'_> {
    pub const fn jacobian(&self) -> &StructuralPattern {
        self.jacobian
    }

    pub const fn lower_layout(&self) -> &CompactPatternLayout {
        self.elimination.layout()
    }

    /// Potential contributors to one stored entry, in the original Jacobian
    /// row order. Different destinations have no shared writes. The consumer
    /// still applies the source activation test and arithmetic to each row.
    pub fn contributing_rows(
        &self,
        row: usize,
        column: usize,
    ) -> Option<impl Iterator<Item = usize> + '_> {
        self.lower_layout().slot(row, column)?;
        let row = u32::try_from(row).ok()?;
        let column = u32::try_from(column).ok()?;
        Some(
            (0..self.jacobian.rows())
                .filter(move |&source| {
                    self.jacobian.contains(source, row) && self.jacobian.contains(source, column)
                })
                .map(|source| source as usize),
        )
    }

    /// Packed columns available to this source row, including its deepest
    /// coordinate. The Jacobian pattern identifies the entries actually read.
    /// Empty source rows have an empty prefix.
    pub fn ancestry_prefix(&self, row: usize) -> Option<&[usize]> {
        if row >= self.jacobian.rows() as usize {
            return None;
        }
        let mut last_column = None;
        self.jacobian.visit_row_columns(row, &mut |column| {
            last_column = Some(column);
        });
        Some(match last_column {
            Some(column) => self.lower_layout().row(column).1,
            None => &[],
        })
    }
}
