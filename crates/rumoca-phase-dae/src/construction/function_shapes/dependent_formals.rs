//! Function entry checks for dimensions that read a prior tensor descriptor.

use super::*;

#[derive(Clone, Copy, Debug)]
pub(in crate::construction) struct RuntimeFormalExtent {
    pub(in crate::construction) parameter: usize,
    pub(in crate::construction) axis: usize,
}

pub(super) fn parameter_axes(
    parameter: &rumoca_core::FunctionParam,
    previous_formals: &[rumoca_core::FunctionParam],
    values: &ShapeEnvironment,
    ordinal: usize,
    checks: &mut Vec<RuntimeFormalExtent>,
) -> Result<Box<[ExtentConstraint]>, ToDaeError> {
    parameter
        .dimensions()
        .iter()
        .copied()
        .enumerate()
        .map(|(axis, extent)| {
            parameter_axis(
                parameter,
                axis,
                extent,
                previous_formals,
                values,
                ordinal,
                checks,
            )
        })
        .collect()
}

pub(super) fn parameter_axis(
    parameter: &rumoca_core::FunctionParam,
    axis: usize,
    extent: i64,
    previous_formals: &[rumoca_core::FunctionParam],
    values: &ShapeEnvironment,
    ordinal: usize,
    checks: &mut Vec<RuntimeFormalExtent>,
) -> Result<ExtentConstraint, ToDaeError> {
    match declared_axis(parameter, axis, extent, values) {
        Err(_) if runtime_size_axis(parameter.shape_expr.get(axis), previous_formals, values) => {
            checks.push(RuntimeFormalExtent {
                parameter: ordinal,
                axis,
            });
            Ok(ExtentConstraint::Flexible)
        }
        result => result,
    }
}

fn runtime_size_axis(
    subscript: Option<&Subscript>,
    previous_formals: &[rumoca_core::FunctionParam],
    values: &ShapeEnvironment,
) -> bool {
    let Some(Subscript::Expr { expr, .. }) = subscript else {
        return false;
    };
    let expression = match expr.as_ref() {
        Expression::Binary {
            op: OpBinary::Add | OpBinary::Sub,
            lhs,
            rhs,
            ..
        } if matches!(
            rhs.as_ref(),
            Expression::Literal {
                value: Literal::Integer(_),
                ..
            }
        ) =>
        {
            lhs.as_ref()
        }
        expression => expression,
    };
    let Expression::BuiltinCall {
        function: BuiltinFunction::Size,
        args,
        ..
    } = expression
    else {
        return false;
    };
    let [
        tensor,
        Expression::Literal {
            value: Literal::Integer(axis),
            ..
        },
    ] = args.as_slice()
    else {
        return false;
    };
    let Some(def_id) = runtime_record_fields::whole_value_reference(tensor)
        .and_then(rumoca_core::Reference::target_def_id)
    else {
        return false;
    };
    if !previous_formals
        .iter()
        .any(|formal| formal.def_id == Some(def_id))
    {
        return false;
    }
    axis.checked_sub(1)
        .and_then(|ordinal| usize::try_from(ordinal).ok())
        .and_then(|ordinal| values.runtime_operand_axes(tensor)?.get(ordinal))
        == Some(&ExtentConstraint::Flexible)
}
