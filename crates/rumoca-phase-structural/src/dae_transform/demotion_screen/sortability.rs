//! Graph-only sortability screen for holonomic candidates.
//!
//! A holonomic replacement keeps its owner's shape and a lifted promotion keeps
//! its variable's columns, so the rebuilt system has the pass model's rows and
//! unknowns, and only the replaced owner's rows and the rows of the promoted
//! variable's readers change (the invariant
//! [`DemotionRowBounds::holonomic_cannot_sort`](crate::dae_transform::demotion_bounds::DemotionRowBounds)
//! also rests on). Every other row keeps its exact incident unknowns. A
//! perfect matching of the rebuilt system therefore restricts to a matching of
//! the pass model's unchanged rows that covers every one of them. When the
//! maximum matching of those rows leaves one unmatched, no replacement of the
//! changed rows can sort the system, whatever the rebuild produces for them.

use super::DemotionScreen;
use crate::dae_transform::HolonomicConstraint;
use crate::incidence::rows::{IncidenceRows, IncidenceRowsBuilder};
use crate::matching::grow_maximum_matching;

impl DemotionScreen<'_> {
    /// Apply the changed-row count bound first, then use the same base
    /// matching that located the pass's overdetermined block.
    pub(in crate::dae_transform) fn holonomic_cannot_sort(
        &self,
        constraint: &HolonomicConstraint,
        residue: usize,
    ) -> bool {
        if self.bounds.holonomic_cannot_sort(
            constraint.owner_ordinal,
            constraint.lifted_algebraic,
            self.base.rows().len(),
            residue,
        ) {
            return true;
        }
        let readers = constraint
            .lifted_algebraic
            .map_or(&[][..], |variable| self.bounds.owners(variable));
        self.cannot_sort(readers.iter().copied().chain([constraint.owner_ordinal]))
    }

    /// Whether rewriting exactly the rows of `changed_owners` provably leaves
    /// the system without a perfect matching. An owner this incidence does not
    /// hold proves nothing, so the screen then answers `false`.
    fn cannot_sort(&self, changed_owners: impl IntoIterator<Item = usize>) -> bool {
        let rows = self.base.rows();
        let mut changed = vec![false; rows.len()];
        for owner in changed_owners {
            let Some(range) = self.base.owner_rows(owner) else {
                return false;
            };
            for row in range {
                changed[row] = true;
            }
        }
        let unchanged = changed.iter().filter(|changed| !**changed).count();
        let (masked, seed) = self.unchanged_rows(rows, &changed);
        grow_maximum_matching(self.bounds.unknown_count(), &masked, seed).size() < unchanged
    }

    /// The pass incidence with every changed row emptied, and the pass matching
    /// restricted to the unchanged rows as the growth seed.
    fn unchanged_rows(
        &self,
        rows: &IncidenceRows,
        changed: &[bool],
    ) -> (IncidenceRows, Vec<Option<usize>>) {
        let mut builder = IncidenceRowsBuilder::with_row_capacity(rows.len());
        let matching = self.base_matching().by_row();
        let mut seed = Vec::with_capacity(rows.len());
        for (row, &changed) in changed.iter().enumerate() {
            if changed {
                builder.push_canonical_row(&[]);
                seed.push(None);
            } else {
                builder.push_canonical_row(rows.row(row));
                seed.push(matching[row]);
            }
        }
        (builder.finish(), seed)
    }
}
