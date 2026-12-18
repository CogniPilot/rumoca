//! Checked schedules for packed, ancestor-closed symmetric elimination.

mod chains;
mod rank_updates;

pub use chains::{AncestryChain, AncestryRootFront};
pub use rank_updates::AncestryRankUpdates;

use std::ops::Range;

use crate::{CompactPatternLayout, StructuralPattern};

/// An earlier pivot's contribution to one destination row.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EliminationContribution {
    pivot: usize,
    coefficient: usize,
    prefix: Range<usize>,
}

impl EliminationContribution {
    /// Row owning the unnormalized coefficients and the inverse diagonal.
    pub const fn pivot(&self) -> usize {
        self.pivot
    }

    /// Slot of the destination coordinate in that pivot's row.
    pub const fn coefficient(&self) -> usize {
        self.coefficient
    }

    /// Source slots corresponding to the destination row's complete column set.
    pub fn prefix(&self) -> Range<usize> {
        self.prefix.clone()
    }
}

/// A storage and dependency witness for a solver that eliminates rows in
/// descending coordinate order. This proves neither symmetry nor positive
/// definiteness of numerical values. A solver must supply those preconditions or
/// retain its original pivot checks and failure behavior.
#[derive(Debug)]
pub struct AncestryElimination {
    layout: CompactPatternLayout,
    levels: Vec<Vec<usize>>,
    contributions: Vec<Vec<EliminationContribution>>,
}

impl AncestryElimination {
    /// Admit a square lower-triangular pattern when every row consists of its
    /// parent's complete column list followed by its own diagonal. A row with
    /// only a diagonal is a root. The resulting packed factor introduces no fill.
    pub fn of(pattern: &StructuralPattern) -> Option<Self> {
        if pattern.rows() == 0 || pattern.rows() != pattern.columns() || pattern.contains(0, 1) {
            return None;
        }
        let levels = checked_levels(pattern.rows() as usize, |row, visit| {
            pattern.visit_row_columns(row, visit);
        })?;
        Some(Self::new(CompactPatternLayout::of(pattern), levels))
    }

    /// Check parent closure of a validated packed storage layout.
    pub fn from_packed(layout: CompactPatternLayout) -> Option<Self> {
        if layout.rows() == 0 || layout.rows() != layout.columns() {
            return None;
        }
        let levels = checked_levels(layout.rows(), |row, visit| {
            layout.row(row).1.iter().copied().for_each(visit);
        })?;
        Some(Self::new(layout, levels))
    }

    fn new(layout: CompactPatternLayout, levels: Vec<Vec<usize>>) -> Self {
        let contributions = ordered_contributions(&layout);
        Self {
            layout,
            levels,
            contributions,
        }
    }

    pub const fn layout(&self) -> &CompactPatternLayout {
        &self.layout
    }

    /// Rows grouped from roots to deepest leaves. Within a level, every worker
    /// writes its own row and all of its dependencies are on earlier levels in
    /// substitution or later levels in elimination.
    pub fn levels(&self) -> &[Vec<usize>] {
        &self.levels
    }

    /// Update one destination row in the original descending pivot order,
    /// including when other destination rows are updated concurrently.
    pub fn contributions(&self, row: usize) -> &[EliminationContribution] {
        &self.contributions[row]
    }
}

fn checked_levels(
    rows: usize,
    visit_row: impl Fn(usize, &mut dyn FnMut(usize)),
) -> Option<Vec<Vec<usize>>> {
    let mut parents = Vec::new();
    let mut levels = Vec::<Vec<usize>>::new();
    for row in 0..rows {
        let mut previous = None;
        let mut parent = None;
        let mut depth = 0;
        let mut complete_path = true;
        visit_row(row, &mut |column| {
            // Every ancestor must have exactly the preceding column as its
            // parent. This compares prefixes without materializing the row.
            if let Some(&ancestor_parent) = parents.get(column) {
                complete_path &= ancestor_parent == previous;
                depth += 1;
            }
            parent = previous.replace(column);
        });
        if previous != Some(row) || !complete_path {
            return None;
        }
        parents.push(parent);
        if depth == levels.len() {
            levels.push(Vec::new());
        }
        levels[depth].push(row);
    }
    Some(levels)
}

fn ordered_contributions(layout: &CompactPatternLayout) -> Vec<Vec<EliminationContribution>> {
    let mut contributions = vec![Vec::new(); layout.rows()];
    for pivot in (0..layout.rows()).rev() {
        let (slots, columns) = layout.row(pivot);
        for (index, &row) in columns[..columns.len() - 1].iter().enumerate() {
            // The witness established that the ancestor row is exactly this prefix.
            let coefficient = slots.start + index;
            contributions[row].push(EliminationContribution {
                pivot,
                coefficient,
                prefix: slots.start..coefficient + 1,
            });
        }
    }
    contributions
}

#[cfg(test)]
mod tests;
