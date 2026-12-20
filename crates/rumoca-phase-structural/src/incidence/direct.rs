//! Prove a BLT order for a complete acyclic system of direct assignments.
//!
//! The whole-declaration dependency graph is conservative. A topological
//! order proves that every exact RHS read precedes its assigned result. A
//! cycle or any incomplete target coverage retains ordinary scalar incidence.

use std::collections::BTreeSet;
use std::ops::Range;

use rumoca_ir_dae as dae;

use super::{UnknownIndex, build_unknowns, matched_structured_family};
use crate::types::{BltBlock, EquationRef, SortedDae};

struct Assignment<'dae> {
    rhs: dae::ExprId<'dae>,
    target: Range<usize>,
}

pub(crate) fn order(view: dae::DaeView<'_>) -> Option<SortedDae<'_>> {
    let unknowns = build_unknowns(view).ok()?;
    let assignments = view
        .continuous_owners()
        .map(|owner| assignment(view, &unknowns.index, owner))
        .collect::<Option<Vec<_>>>()?;
    if assignments.is_empty() {
        return None;
    }
    let owners = target_owners(&assignments, unknowns.ids.len())?;
    let reads = declaration_reads(view, &unknowns.index, &owners, &assignments)?;
    let components = crate::tarjan::tarjan_scc(assignments.len(), &reads);
    if components.iter().any(|component| component.len() != 1) {
        return None;
    }

    // Coverage makes the explicit matching perfect. In a family order every
    // RHS read is in a predecessor, so each scalar row is its own SCC.
    let mut assignment_rows = Vec::with_capacity(assignments.len());
    let mut indices = Vec::with_capacity(unknowns.ids.len());
    for assignment in &assignments {
        let first = indices.len();
        indices.extend(assignment.target.clone().map(Some));
        assignment_rows.push(first..indices.len());
    }
    let matching = indices
        .iter()
        .enumerate()
        .map(|(row, target)| Some((EquationRef(row), *unknowns.ids.get((*target)?)?)))
        .collect::<Option<Vec<_>>>()?;
    let mut blocks = Vec::with_capacity(assignments.len());
    for owner in components.into_iter().flatten() {
        let rows = assignment_rows[owner].clone();
        if let Some(dae::ContinuousOwnerView::Structured { family, .. }) =
            view.continuous_owner(owner)
            && rows.len() > 1
            && let Some(family) =
                matched_structured_family(view, owner, family, rows.start, &indices)
            && family.row_range()? == rows
        {
            let base = unknowns.ids[assignments[owner].target.start];
            blocks.push(crate::blt::direct_family_block(view, family, base));
        } else {
            blocks.extend(
                matching[rows]
                    .iter()
                    .map(|&(equation, unknown)| BltBlock::Scalar { equation, unknown }),
            );
        }
    }
    Some(SortedDae {
        blocks,
        matching,
        diagnostics: Vec::new(),
    })
}

fn assignment<'dae>(
    view: dae::DaeView<'dae>,
    index: &UnknownIndex,
    owner: dae::ContinuousOwnerView<'dae>,
) -> Option<Assignment<'dae>> {
    let (root, size) = match owner {
        dae::ContinuousOwnerView::Residual { equation, .. } => (equation.residual(), 1),
        dae::ContinuousOwnerView::Structured { family, .. } => (
            crate::causal_definitions::exact_row_major_family_body(view, family)?,
            family.scalar_rows() as usize,
        ),
    };
    let (lhs, rhs) = crate::residual_normalization::equation_sides(view, root)?;
    let lhs = view.expression(lhs)?;
    let dae::ExpressionOperation::Coordinate(coordinate) = lhs.operation() else {
        return None;
    };
    if size == 0 || lhs.value_type().scalar_count()? != size {
        return None;
    }
    let first = index.resolve(coordinate, 0)?;
    let last = index.resolve(coordinate, size - 1)?;
    Some(Assignment {
        rhs,
        target: first..last + 1,
    })
}

fn target_owners(assignments: &[Assignment<'_>], cell_count: usize) -> Option<Vec<usize>> {
    let mut owners = vec![usize::MAX; cell_count];
    for (owner, assignment) in assignments.iter().enumerate() {
        for cell in owners.get_mut(assignment.target.clone())? {
            if *cell != usize::MAX {
                return None;
            }
            *cell = owner;
        }
    }
    (!owners.contains(&usize::MAX)).then_some(owners)
}

fn declaration_reads<'dae>(
    view: dae::DaeView<'dae>,
    index: &UnknownIndex,
    owners: &[usize],
    assignments: &[Assignment<'dae>],
) -> Option<Vec<Vec<usize>>> {
    let mut traversal = dae::ExpressionTraversal::new();
    let mut reads = Vec::with_capacity(assignments.len());
    for (owner, assignment) in assignments.iter().enumerate() {
        let mut sources = BTreeSet::new();
        traversal.visit_pruned(view, [assignment.rhs], |_, node| {
            if let dae::ExpressionOperation::Coordinate(coordinate) = node.operation()
                && let Some(cell) = index.resolve(coordinate, 0)
            {
                sources.insert(owners[cell]);
            }
            true
        });
        if sources.contains(&owner) {
            return None;
        }
        reads.push(sources.into_iter().collect());
    }
    Some(reads)
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_core::{SourceMap, Span, VarName};

    #[test]
    fn a_cycle_in_direct_definitions_reopens_scalar_incidence() {
        let text = "x = y; y = x;";
        let mut sources = SourceMap::new();
        let source = sources.add("cyclic_assignments.mo", text);
        let at = dae::DaeProvenance::source(Span::from_offsets(source, 0, text.len())).unwrap();
        let model = dae::Dae::construct(sources, |model| {
            let real = model
                .types(|types| types.derived(dae::ValueType::scalar(dae::ScalarType::Real), at))?;
            let (x, y) = model.variables(|vars| {
                Ok((
                    vars.algebraic(VarName::new("x"), real, at, Default::default())?,
                    vars.algebraic(VarName::new("y"), real, at, Default::default())?,
                ))
            })?;
            let (first, second) = model.expressions(|expr| {
                let x = expr.at(at).coordinate(dae::CoordinateInput::Algebraic(x))?;
                let y = expr.at(at).coordinate(dae::CoordinateInput::Algebraic(y))?;
                Ok((
                    expr.at(at).binary(dae::BinaryOperator::Subtract, x, y)?,
                    expr.at(at).binary(dae::BinaryOperator::Subtract, y, x)?,
                ))
            })?;
            model.continuous(|equations| {
                equations.equation(at, |equation| equation.residual(first))?;
                equations.equation(at, |equation| equation.residual(second))?;
                Ok(())
            })
        })
        .unwrap();
        model.inspect(|view| {
            assert!(order(view).is_none());
            let sorted = crate::sort(view).unwrap();
            assert!(matches!(
                sorted.blocks.as_slice(),
                [crate::types::BltBlock::AlgebraicLoop { .. }]
            ));
        });
    }
}
