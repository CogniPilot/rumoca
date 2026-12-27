//! Borrowed component selections from authored aggregate operations.

use super::*;

pub(super) fn array_scalar<'dae>(
    view: dae::DaeView<'dae>,
    elements: dae::ExpressionOperands<'dae>,
    scalar: usize,
) -> (dae::ExprId<'dae>, usize) {
    let first = elements.get(0).expect("checked array is nonempty");
    let width = view
        .expression(first)
        .unwrap()
        .value_type()
        .scalar_count()
        .unwrap();
    (
        elements
            .get(scalar / width)
            .expect("checked scalar selects an array element"),
        scalar % width,
    )
}

pub(super) fn concatenation_scalar<'dae>(
    view: dae::DaeView<'dae>,
    arguments: dae::ExpressionOperands<'dae>,
    axis: usize,
    result_dimensions: &[u32],
    scalar: usize,
) -> (dae::ExprId<'dae>, usize) {
    let mut coordinates = row_major_coordinates(result_dimensions, scalar)
        .expect("checked concatenation scalar belongs to its result shape");
    let selected = coordinates[axis];
    let mut offset = 0_u32;
    for argument in arguments.iter() {
        let dimensions = view.expression(argument).unwrap().value_type().dimensions();
        let extent = dimensions.get(axis).copied().unwrap_or(1);
        let end = offset
            .checked_add(extent)
            .expect("checked concatenation extent remains in the u32 domain");
        if selected < end {
            coordinates[axis] = selected - offset;
            let scalar = flatten_coordinates(dimensions, &coordinates[..dimensions.len()])
                .expect("checked promoted coordinate belongs to its operand shape");
            return (argument, scalar);
        }
        offset = end;
    }
    unreachable!("checked concatenation operands cover the result")
}

pub(super) fn literal_integer<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> Option<i64> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(value)) => Some(*value),
        _ => None,
    }
}

/// The base scalar a literal-subscript selection reads for result `scalar`.
pub(super) fn literal_index_scalar<'dae>(
    view: dae::DaeView<'dae>,
    base: dae::ExprId<'dae>,
    subscripts: dae::SubscriptsView<'dae>,
    result_dimensions: &[u32],
    scalar: usize,
) -> Option<usize> {
    let base_dimensions = view.expression(base)?.value_type().dimensions();
    let result = row_major_coordinates(result_dimensions, scalar)?;
    let mut result_axis = 0;
    let mut coordinates = Vec::with_capacity(base_dimensions.len());
    for (axis, &extent) in base_dimensions.iter().enumerate() {
        match subscripts.get(axis) {
            Some(dae::SubscriptView::Index { expression, .. }) => {
                let index = literal_integer(view, expression)?;
                let coordinate = u32::try_from(index.checked_sub(1)?).ok()?;
                (coordinate < extent).then_some(())?;
                coordinates.push(coordinate);
            }
            Some(dae::SubscriptView::Whole { .. }) | None => {
                coordinates.push(*result.get(result_axis)?);
                result_axis += 1;
            }
            Some(dae::SubscriptView::Slice { .. }) => return None,
        }
    }
    flatten_coordinates(base_dimensions, &coordinates)
}
