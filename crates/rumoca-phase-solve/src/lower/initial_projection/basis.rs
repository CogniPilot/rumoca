//! Choose independent initialization rows before substituting algebraic values.
//!
//! If two observations read `s = x + y`, substitution gives each row edges
//! to both x and y. A matching can then count s twice and leave an independent
//! initial equation as a surplus check. In the original system there is only
//! one s. Give it one column and its defining equation one row, then contract
//! the matched paths back to the state and parameter slots of the projection.

use super::*;

type Assignment = (usize, InitialUnknown);
type Algebraic<'dae> = (dae::AlgebraicId<'dae>, usize);

pub(super) fn preserve_shared_reads<'dae>(
    space: &InitializationUnknownSpace<'_, 'dae>,
    rows: &[InitialRowIncidence<'dae>],
    cache: &mut rumoca_eval_dae::ScalarCoordinateProjectionCache<'dae>,
    component: &ProjectionComponent,
    matched: Vec<Assignment>,
) -> Vec<Assignment> {
    // Only a surplus component has a choice of rows. Retain the existing
    // priority for undetermined states and unbound parameters.
    if matched.len() != component.unknowns.len() || component.rows.len() <= matched.len() {
        return matched;
    }
    DirectIncidence::collect(space, rows, cache, component)
        .and_then(|graph| graph.independent_rows(component, &matched))
        .unwrap_or(matched)
}

#[derive(Default)]
struct DirectIncidence<'dae> {
    // The first columns are the projection unknowns. The remaining columns
    // and the rows following the initial equations have the same owner order.
    coordinates: Vec<Algebraic<'dae>>,
    indices: BTreeMap<Algebraic<'dae>, usize>,
    reads: Vec<Vec<usize>>,
}

impl<'dae> DirectIncidence<'dae> {
    fn collect(
        space: &InitializationUnknownSpace<'_, 'dae>,
        rows: &[InitialRowIncidence<'dae>],
        cache: &mut rumoca_eval_dae::ScalarCoordinateProjectionCache<'dae>,
        component: &ProjectionComponent,
    ) -> Option<Self> {
        let mut graph = Self::default();
        for &row in &component.rows {
            graph.push(space, cache, component, &rows[row])?;
        }
        if graph.coordinates.is_empty() {
            return None;
        }
        // Visit each owner once, including algebraic loops. A definition
        // contributes its target even when the source gives only the RHS.
        let mut index = 0;
        while let Some(&(variable, scalar)) = graph.coordinates.get(index) {
            let owner = space.derivatives.algebraic_definition(variable, scalar)?;
            let row = InitialRowIncidence::Residual(owner.into_owned());
            graph.push(space, cache, component, &row)?;
            let reads = graph.reads.last_mut()?;
            let target = component.unknowns.len() + index;
            if !reads.contains(&target) {
                reads.push(target);
            }
            index += 1;
        }
        Some(graph)
    }

    fn push(
        &mut self,
        space: &InitializationUnknownSpace<'_, 'dae>,
        cache: &mut rumoca_eval_dae::ScalarCoordinateProjectionCache<'dae>,
        component: &ProjectionComponent,
        row: &InitialRowIncidence<'dae>,
    ) -> Option<()> {
        let direct = direct_or_expanded_reads(
            space,
            row,
            cache,
            DiscreteReads::Hold,
            AlgebraicReads::Direct,
        );
        if direct.excluded.is_some() {
            return None;
        }
        let mut reads = Vec::new();
        for slot in direct.unknowns {
            reads.push(component.unknowns.binary_search(&slot).ok()?);
        }
        for coordinate in direct.algebraics {
            let index = self.indices.entry(coordinate).or_insert_with(|| {
                self.coordinates.push(coordinate);
                self.coordinates.len() - 1
            });
            reads.push(component.unknowns.len() + *index);
        }
        self.reads.push(reads);
        Some(())
    }

    fn independent_rows(
        &self,
        component: &ProjectionComponent,
        matched: &[Assignment],
    ) -> Option<Vec<Assignment>> {
        let roots = component.rows.len();
        let slots = component.unknowns.len();
        // Transpose the existing augmenting search: a left vertex is now an
        // equation. Start with each algebraic matched to its own definition.
        let mut pairing =
            RowUnknownMatching::empty(self.reads.len(), slots + self.coordinates.len());
        for index in 0..self.coordinates.len() {
            pairing.row_of_unknown[roots + index] = Some(slots + index);
            pairing.unknown_of_row[slots + index] = Some(roots + index);
        }
        let preferred: BTreeSet<_> = matched.iter().map(|&(row, _)| row).collect();
        let mut order: Vec<_> = (0..roots).collect();
        order.sort_by_key(|&row| !preferred.contains(&component.rows[row]));
        let selected: Vec<_> = order
            .into_iter()
            .filter(|&row| pairing.augment_from(row, &self.reads))
            .take(slots)
            .collect();
        if selected.len() != slots
            || selected
                .iter()
                .all(|&row| preferred.contains(&component.rows[row]))
        {
            return None;
        }
        let mut result = Vec::with_capacity(slots);
        for row in selected {
            let mut column = pairing.row_of_unknown[row]?;
            // Every column occurs at most once, so a path starting at an
            // initial row cannot enter an algebraic cycle.
            while column >= slots {
                column = pairing.row_of_unknown[roots + (column - slots)]?;
            }
            result.push((component.rows[row], component.unknowns[column]));
        }
        result.sort_by_key(|&(_, slot)| slot);
        Some(result)
    }
}
