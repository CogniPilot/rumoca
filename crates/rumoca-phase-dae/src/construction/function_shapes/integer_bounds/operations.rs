//! Checked interval operations, never corner sampling of arbitrary syntax.

use super::*;
use crate::construction::analysis::{GuardRelation, expression_is_repeatable};
use rumoca_core::BuiltinFunction;

/// MLS §3.6.5. A selected operand satisfies the comparison that chose it.
/// Substitution can leave a complete expression in both positions, so the
/// bound requires the same repeatable operand, including resolved callees.
pub(super) fn conditional(
    shapes: &ShapeEnvironment,
    branches: &[(Expression, Expression)],
    otherwise: &Expression,
) -> IntegerInterval {
    let Some((last, _)) = branches.last() else {
        return shapes.proven_integer_interval(otherwise);
    };
    let fallback = selected_operand(shapes, last, false, otherwise);
    branches.iter().fold(fallback, |bounds, (guard, arm)| {
        bounds.hull(selected_operand(shapes, guard, true, arm))
    })
}

fn selected_operand(
    shapes: &ShapeEnvironment,
    guard: &Expression,
    holds: bool,
    arm: &Expression,
) -> IntegerInterval {
    let bounds = shapes.proven_integer_interval(arm);
    let Expression::Binary { op, lhs, rhs, .. } = guard else {
        return bounds;
    };
    let Some(relation) = GuardRelation::of(op) else {
        return bounds;
    };
    let (other, relation) = if arm.semantically_eq_ignoring_spans(lhs) {
        (rhs, relation)
    } else if arm.semantically_eq_ignoring_spans(rhs) {
        (lhs, relation.mirrored())
    } else {
        return bounds;
    };
    if !expression_is_repeatable(&shapes.shape_aware_values(), arm) {
        return bounds;
    }
    let selected = if holds { relation } else { relation.negated() };
    bounds.meet(selected.integer_bound(shapes.proven_integer_interval(other)))
}

pub(super) fn builtin(
    shapes: &ShapeEnvironment,
    function: BuiltinFunction,
    args: &[Expression],
) -> IntegerInterval {
    let [lhs, rhs] = args else {
        return IntegerInterval::UNBOUNDED;
    };
    let lhs = shapes.proven_integer_interval(lhs);
    let rhs = shapes.proven_integer_interval(rhs);
    let positive_constant = rhs
        .bounds()
        .filter(|(lower, upper)| lower == upper && *lower > 0)
        .map(|(divisor, _)| divisor);
    match (function, positive_constant) {
        (BuiltinFunction::Min, _) => lhs.minimum(rhs),
        (BuiltinFunction::Max, _) => lhs.maximum(rhs),
        (BuiltinFunction::Div, _) => lhs.divided_by_positive_interval(rhs),
        (BuiltinFunction::Mod, Some(divisor)) => IntegerInterval::finite(0, divisor - 1),
        _ => IntegerInterval::UNBOUNDED,
    }
}
