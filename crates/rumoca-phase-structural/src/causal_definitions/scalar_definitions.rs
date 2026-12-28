//! Source-owned definitions of exact indexed array coordinates.

use std::collections::BTreeMap;

use super::{
    Definition, DefinitionCandidate, DefinitionOwner, Definitions, HashMap, HashSet, dae,
    equation_sides,
};

/// A scalar/element equality gets its direction from independent definitions.
/// A claimed scalar leaves the equality for component coverage; otherwise a
/// unique equality may define the scalar from the still-independent array.
pub(super) fn append_indexed_aliases<'dae>(
    candidates: &mut Vec<DefinitionCandidate<'dae>>,
    aliases: Vec<DefinitionCandidate<'dae>>,
) {
    let claimed = candidates
        .iter()
        .map(|(_, target, _)| target.index())
        .collect::<HashSet<_>>();
    let mut counts = HashMap::<u32, usize>::default();
    for (_, target, _) in &aliases {
        *counts.entry(target.index()).or_default() += 1;
    }
    candidates.extend(aliases.into_iter().filter(|(_, target, _)| {
        !claimed.contains(&target.index()) && counts[&target.index()] == 1
    }));
}

/// Group before checking dependencies. A duplicate or a hole invalidates
/// the entire target, even when one row has an unresolved prerequisite.
pub(super) fn indexed_candidates<'dae>(
    view: dae::DaeView<'dae>,
    whole: &[DefinitionCandidate<'dae>],
) -> Vec<(dae::AlgebraicId<'dae>, Definitions<'dae>)> {
    let mut claimed = HashSet::default();
    let mut consumed = HashSet::default();
    for (owner, target, _) in whole {
        claimed.insert(target.index());
        if let DefinitionOwner::Residual(id) = owner {
            consumed.insert(*id);
        }
    }
    let mut groups = BTreeMap::new();
    for owner in view.continuous_owners() {
        let dae::ContinuousOwnerView::Residual { id, equation } = owner else {
            continue;
        };
        if consumed.contains(&id.index()) {
            continue;
        }
        let Some((target, scalar, value)) = scalar_direct_definition(view, equation.residual())
        else {
            continue;
        };
        if !claimed.contains(&target.index()) {
            let (_, rows) = groups
                .entry(target.index())
                .or_insert_with(|| (target, Vec::new()));
            rows.push((scalar, id, value));
        }
    }
    groups
        .into_values()
        .filter_map(|(target, mut rows)| {
            let declaration = view.variable(target.into())?;
            if rows.is_empty() || rows.len() != declaration.scalar_count() {
                return None;
            }
            rows.sort_unstable_by_key(|row| row.0);
            let ordered = rows
                .into_iter()
                .enumerate()
                .map(|(position, (scalar, id, value))| {
                    (position == scalar as usize).then(|| {
                        Definition::new(view, DefinitionOwner::Residual(id.index()), value)
                    })
                })
                .collect::<Option<Vec<_>>>()?;
            Some((target, Definitions::Indexed(ordered)))
        })
        .collect()
}

fn scalar_direct_definition<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
) -> Option<(dae::AlgebraicId<'dae>, u32, dae::ExprId<'dae>)> {
    let (lhs, rhs) = equation_sides(view, residual)?;
    match (scalar_algebraic(view, lhs), scalar_algebraic(view, rhs)) {
        (Some((target, scalar)), None) => scalar_compatible_definition(view, target, scalar, rhs),
        (None, Some((target, scalar))) => scalar_compatible_definition(view, target, scalar, lhs),
        _ => None,
    }
}

fn scalar_compatible_definition<'dae>(
    view: dae::DaeView<'dae>,
    target: dae::AlgebraicId<'dae>,
    scalar: u32,
    value: dae::ExprId<'dae>,
) -> Option<(dae::AlgebraicId<'dae>, u32, dae::ExprId<'dae>)> {
    let variable = view.variable(dae::VariableId::from(target))?;
    let value_type = view.expression(value)?.value_type();
    (value_type.is_scalar() && variable.value_type().scalar_type() == value_type.scalar_type())
        .then_some((target, scalar, value))
}

pub(crate) fn scalar_algebraic<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> Option<(dae::AlgebraicId<'dae>, u32)> {
    let node = view.expression(expression)?;
    let dae::ExpressionOperation::Index { base, subscripts } = node.operation() else {
        return None;
    };
    let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(variable)) =
        view.expression(base)?.operation()
    else {
        return None;
    };
    let dimensions = view
        .variable(dae::VariableId::from(variable))?
        .value_type()
        .dimensions();
    if dimensions.len() != subscripts.len() {
        return None;
    }
    let mut scalar = 0_u32;
    for (subscript, extent) in subscripts.iter().zip(dimensions) {
        let dae::SubscriptView::Index { expression, .. } = subscript else {
            return None;
        };
        let dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(index)) =
            view.expression(expression)?.operation()
        else {
            return None;
        };
        let coordinate = u32::try_from(*index).ok()?.checked_sub(1)?;
        if coordinate >= *extent {
            return None;
        }
        scalar = scalar.checked_mul(*extent)?.checked_add(coordinate)?;
    }
    Some((variable, scalar))
}
