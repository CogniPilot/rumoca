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

/// Lower a bounded store over whole axes as one element update.
///
/// The chain's first condition compares every enumerated subscript (Solve's
/// `and` evaluates both operands), and its branches evaluate every other
/// subscript, so evaluating each subscript once evaluates nothing the chain
/// did not, and any fault a subscript expression raises is raised here too.
/// The stored value is a local the GALEC lowering bound before the chain, so
/// reading it after the subscripts reads the value computed before them.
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
    let indices = lower_indices(builder, scope, env, subscripts, span)?;
    let one = lower_expression(builder, scope, env, &Expression::Integer(1), span)?;
    let mut in_range = None;
    let mut extents = Vec::with_capacity(indices.len());
    for (index, extent) in indices.iter().zip(store.extents()) {
        let Some(extent) = extent else {
            extents.push(None);
            continue;
        };
        let extent = lower_expression(
            builder,
            scope,
            env,
            &Expression::Integer(i64::from(*extent)),
            span,
        )?;
        let low = builder.compare(SolveCompareOperator::GreaterEqual, *index, one, span)?;
        let high = builder.compare(SolveCompareOperator::LessEqual, *index, extent, span)?;
        let axis = builder.binary(SolveBinaryOperator::And, low, high, span)?;
        in_range = Some(match in_range {
            Some(previous) => builder.binary(SolveBinaryOperator::And, previous, axis, span)?,
            None => axis,
        });
        extents.push(Some(extent));
    }
    let in_range =
        in_range.ok_or(SolveProgramConstructionError::InvalidRegion { provenance: span })?;
    let indices = indices
        .into_iter()
        .zip(extents)
        .map(|(index, extent)| match extent {
            Some(extent) => builder.select(in_range, index, extent, span),
            None => Ok(index),
        })
        .collect::<Result<Vec<_>, _>>()?;
    let value = lower_expression(builder, scope, env, store.value(), span)?;
    let current = env.read(builder, scope, id, span)?;
    let updated = builder.update_element(current, value, &indices, span)?;
    env.write(builder, scope, id, updated, span)
}
