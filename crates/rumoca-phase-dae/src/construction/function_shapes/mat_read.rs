//! Declared output extents of the Modelica MAT matrix reader.

use rumoca_core::foreign_read::MatRead;

use super::*;
use runtime_record_fields::whole_value_reference;

/// Recognize the checked source form of the matrix reader. Its two ABI sizes
/// read the declared extents, which are available before the output is filled.
pub(in crate::construction) fn mat_output_extents<'flat>(
    flat: &flat::Model,
    function: &'flat rumoca_core::Function,
) -> Option<[&'flat Expression; 2]> {
    let external = function.external.as_ref()?;
    if MatRead::from_external(&external.language, external.function_name.as_deref()?)
        != Some(MatRead::RealMatrix)
        || external.output_name.is_some()
    {
        return None;
    }

    let [result] = function.outputs.as_slice() else {
        return None;
    };
    let [
        Subscript::Expr { expr: rows, .. },
        Subscript::Expr { expr: cols, .. },
    ] = result.shape_expr.as_slice()
    else {
        return None;
    };
    let [file, matrix_name, output, row_count, col_count, verbose] = external.args.as_slice()
    else {
        return None;
    };
    let output_id = result.def_id?;
    if effective_function_scalar_type(flat, result) != Some(dae::ScalarType::Real)
        || result.dimensions().len() != 2
        || !references(output, output_id)
        || !size_of_output(row_count, output_id, 1)
        || !size_of_output(col_count, output_id, 2)
    {
        return None;
    }
    for (expression, kind) in [
        (file, dae::ScalarType::String),
        (matrix_name, dae::ScalarType::String),
        (rows.as_ref(), dae::ScalarType::Integer),
        (cols.as_ref(), dae::ScalarType::Integer),
        (verbose, dae::ScalarType::Boolean),
    ] {
        let id = whole_value_reference(expression)?.target_def_id()?;
        if !function.inputs.iter().any(|formal| {
            formal.def_id == Some(id)
                && formal.dimensions().is_empty()
                && effective_function_scalar_type(flat, formal) == Some(kind)
        }) {
            return None;
        }
    }
    Some([rows, cols])
}

fn references(expression: &Expression, def_id: DefId) -> bool {
    whole_value_reference(expression).and_then(rumoca_core::Reference::target_def_id)
        == Some(def_id)
}

fn size_of_output(expression: &Expression, output: DefId, expected: i64) -> bool {
    let Expression::BuiltinCall {
        function: BuiltinFunction::Size,
        args,
        ..
    } = expression
    else {
        return false;
    };
    let [
        array,
        Expression::Literal {
            value: Literal::Integer(axis),
            ..
        },
    ] = args.as_slice()
    else {
        return false;
    };
    *axis == expected && references(array, output)
}

pub(super) fn reader_result_axes(
    flat: &flat::Model,
    function: &rumoca_core::Function,
    output: &rumoca_core::FunctionParam,
    values: &ShapeEnvironment,
) -> Result<Option<Box<[ExtentConstraint]>>, ToDaeError> {
    let Some(extents) = mat_output_extents(flat, function) else {
        return Ok(None);
    };
    let mut axes = [ExtentConstraint::Flexible; 2];
    for (axis, expression) in extents.into_iter().enumerate() {
        let declared = output.dimensions()[axis];
        if declared > 0 || values.fold_value(expression).is_some() {
            axes[axis] = declared_axis(output, axis, declared, values)?;
        }
    }
    Ok(axes
        .contains(&ExtentConstraint::Flexible)
        .then(|| Box::<[ExtentConstraint]>::from(axes)))
}
