//! GALEC bounded element stores (GAL-033) as one total element update.
//!
//! GALEC spells a runtime element write `target[s1, …, sn] := value` as an
//! exhaustive chain over the enumerated axes, whose `else` stores into the
//! all-maximum (residual) element, and records the store as the chain's
//! correlation. Solve keeps the one store: every enumerated coordinate in
//! `1..=extent` stores where it points, and any other tuple stores into the
//! residual element, exactly as the chain does.
use super::*;

/// The variable a bounded store writes when every enumerated extent equals
/// the variable's declared extent on that axis, so "in range" for the chain
/// is "in bounds" for the variable. With a smaller extent a coordinate past
/// it is a real element of the variable that the chain sends to the
/// residual, so the chain is kept.
pub(super) fn whole_axis_store<'r>(
    scope: &MethodScope<'_>,
    store: &'r BoundedStore,
) -> Option<(VarId, &'r [Expression])> {
    let place = scope.resolve_place(store.target()).ok()?;
    let declared = scope.value_type(place.0);
    let enumerated_axes_match = declared.dimensions().len() == store.extents().len()
        && declared
            .dimensions()
            .iter()
            .zip(store.extents())
            .all(|(declared, extent)| extent.is_none_or(|extent| extent == *declared));
    enumerated_axes_match.then_some(place)
}

/// Lower a bounded store over whole axes as one element update, evaluating
/// in the checked chain's order so the first fault is the chain's:
///
/// 1. the enumerated subscripts, in axis order (the chain's first condition
///    compares every one of them; Solve's `and` evaluates both operands);
/// 2. the stored value (the selected branch's right-hand side);
/// 3. the remaining subscripts, in axis order (the selected branch's store
///    target, evaluated after its value as every assignment is).
///
/// An enumerated subscript outside `1..=extent` on any enumerated axis sends
/// every enumerated axis to its extent, the residual element.
pub(super) fn lower_bounded_store<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    store: &BoundedStore,
    (id, subscripts): (VarId, &[Expression]),
    span: Span,
) -> Result<(), SolveProgramConstructionError> {
    let one = lower_expression(builder, scope, env, &Expression::Integer(1), span)?;
    let mut indices = vec![None; subscripts.len()];
    let mut enumerated = Vec::new();
    let mut in_range = None;
    for (axis, (subscript, extent)) in subscripts.iter().zip(store.extents()).enumerate() {
        let Some(extent) = extent else {
            continue;
        };
        let index = lower_expression(builder, scope, env, subscript, span)?;
        let extent = lower_expression(
            builder,
            scope,
            env,
            &Expression::Integer(i64::from(*extent)),
            span,
        )?;
        let low = builder.compare(SolveCompareOperator::GreaterEqual, index, one, span)?;
        let high = builder.compare(SolveCompareOperator::LessEqual, index, extent, span)?;
        let inside = builder.binary(SolveBinaryOperator::And, low, high, span)?;
        in_range = Some(match in_range {
            Some(previous) => builder.binary(SolveBinaryOperator::And, previous, inside, span)?,
            None => inside,
        });
        enumerated.push((axis, index, extent));
    }
    let in_range =
        in_range.ok_or(SolveProgramConstructionError::InvalidRegion { provenance: span })?;
    let value = lower_expression(builder, scope, env, store.value(), span)?;
    for (axis, (subscript, extent)) in subscripts.iter().zip(store.extents()).enumerate() {
        if extent.is_none() {
            indices[axis] = Some(lower_expression(builder, scope, env, subscript, span)?);
        }
    }
    for (axis, index, extent) in enumerated {
        indices[axis] = Some(builder.select(in_range, index, extent, span)?);
    }
    let indices = indices
        .into_iter()
        .collect::<Option<Vec<_>>>()
        .ok_or(SolveProgramConstructionError::InvalidRegion { provenance: span })?;
    let current = env.read(builder, scope, id, span)?;
    let updated = builder.update_element(current, value, &indices, span)?;
    env.write(builder, scope, id, updated, span)
}
