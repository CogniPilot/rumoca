//! Resolve a declared axis independently of the value that sizes a colon.

use super::*;
use rumoca_core::ExtentConstraint;

pub(super) fn declared_axis(
    value: &rumoca_core::FunctionParam,
    axis: usize,
    declared: i64,
    scope: &ShapeEnvironment,
) -> Result<ExtentConstraint, ToDaeError> {
    if declared > 0 {
        return u32::try_from(declared)
            .map(ExtentConstraint::Fixed)
            .map_err(|_| {
                shape_error(
                    value,
                    format!("extent `{declared}` exceeds the DAE shape domain"),
                )
            });
    }
    let extent = match value.shape_expr.get(axis) {
        Some(Subscript::Colon { .. }) => return Ok(ExtentConstraint::Flexible),
        Some(Subscript::Index { value, .. }) => *value,
        Some(Subscript::Expr { expr, .. }) => evaluate_shape_integer(expr, scope)?,
        None => {
            return Err(shape_error(
                value,
                format!(
                    "axis {} uses a dynamic sentinel without a symbolic declaration",
                    axis + 1
                ),
            ));
        }
    };
    concrete_extent(extent, value, axis).map(ExtentConstraint::Fixed)
}

fn concrete_extent(
    extent: i64,
    value: &rumoca_core::FunctionParam,
    axis: usize,
) -> Result<u32, ToDaeError> {
    u32::try_from(extent).ok().ok_or_else(|| {
        shape_error(
            value,
            format!("axis {} resolves to invalid extent `{extent}`", axis + 1),
        )
    })
}
