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

pub(super) fn resolve_declared_shape(
    value: &rumoca_core::FunctionParam,
    actual: Option<&ValueShape>,
    body: Option<&[rumoca_core::Statement]>,
    values: &ShapeEnvironment,
) -> Result<ValueShape, ToDaeError> {
    resolve_declared_shape_with(value, actual, body, values, |axis, declared, scope| {
        declared_axis(value, axis, declared, scope)
    })
}

pub(super) fn resolve_declared_shape_with(
    value: &rumoca_core::FunctionParam,
    actual: Option<&ValueShape>,
    body: Option<&[rumoca_core::Statement]>,
    values: &ShapeEnvironment,
    mut resolve_axis: impl FnMut(usize, i64, &ShapeEnvironment) -> Result<ExtentConstraint, ToDaeError>,
) -> Result<ValueShape, ToDaeError> {
    if let Some(actual) = actual
        && actual.len() != value.dimensions().len()
    {
        return Err(shape_error(
            value,
            format!(
                "declared rank {} does not match call-site rank {}",
                value.dimensions().len(),
                actual.len()
            ),
        ));
    }
    // MLS §12.2: a later dimension of a formal may read an earlier axis of the
    // *same* formal (`Real A[:, size(A, 1)]`). The call site pins that formal's
    // shape, so bind its own name to the actual shape before evaluating any
    // dependent extent; otherwise `size(A, 1)` reads an unbound name while `A`'s
    // own shape is still being resolved. A non-square actual is still rejected by
    // the per-axis call-site equality below.
    // Only an axis declared by an expression reads the scope, so the copy is
    // made only for such a formal.
    let reads_scope = value
        .dimensions()
        .iter()
        .enumerate()
        .any(|(axis, declared)| {
            *declared <= 0 && matches!(value.shape_expr.get(axis), Some(Subscript::Expr { .. }))
        });
    let self_scope = actual.filter(|_| reads_scope).map(|actual| {
        let mut scoped = values.clone();
        scoped.insert(VarName::new(&value.name), actual.clone());
        scoped
    });
    let scope = self_scope.as_ref().unwrap_or(values);
    // MLS §12.4.5: a local or output array dimension declared with `:` takes
    // its size from the array bound or assigned to it, so a colon axis with no
    // call-site actual is sized from the binding or, absent one, from the body
    // assignment. Computed once, and only when it can be read.
    let has_colon_axis = actual.is_none()
        && value
            .shape_expr
            .iter()
            .any(|source| matches!(source, Subscript::Colon { .. }));
    let declared_value_shape = if has_colon_axis {
        local_binding_shape(value, body, scope)?
    } else {
        None
    };
    let mut shape = Vec::with_capacity(value.dimensions().len());
    for (axis, declared) in value.dimensions().iter().copied().enumerate() {
        let resolved = match resolve_axis(axis, declared, scope)? {
            ExtentConstraint::Fixed(extent) => extent,
            ExtentConstraint::Flexible => {
                colon_axis_extent(value, axis, actual, declared_value_shape.as_ref())?
            }
        };
        if let Some(actual) = actual
            && actual[axis] != resolved
        {
            return Err(shape_error(
                value,
                format!(
                    "axis {} requires extent {resolved} but the call site proves {}",
                    axis + 1,
                    actual[axis]
                ),
            ));
        }
        shape.push(resolved);
    }
    Ok(shape)
}

/// The extent of one `:`-declared axis, from the call site or the binding.
///
/// An input's colon axis is pinned by the call site (MLS §12.2); its rank was
/// matched before this call, so the axis is present. A local or output's colon
/// axis is sized by the binding or body assignment (MLS §12.4.5), and reports a
/// precise rejection when neither proves it.
fn colon_axis_extent(
    value: &rumoca_core::FunctionParam,
    axis: usize,
    actual: Option<&ValueShape>,
    declared_value_shape: Option<&ValueShape>,
) -> Result<u32, ToDaeError> {
    if let Some(actual) = actual {
        return actual.get(axis).copied().ok_or_else(|| {
            shape_error(
                value,
                format!(
                    "axis {} is variable-size but has no call-site equality",
                    axis + 1
                ),
            )
        });
    }
    declared_value_shape
        .and_then(|proven| proven.get(axis))
        .copied()
        .ok_or_else(|| {
            shape_error(
                value,
                format!(
                    "axis {} is variable-size and neither a binding nor an assignment sizes it",
                    axis + 1
                ),
            )
        })
}
