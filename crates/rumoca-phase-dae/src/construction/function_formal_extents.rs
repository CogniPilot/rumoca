//! Runtime checks for parameter dimensions derived from earlier descriptors.

use super::function_shapes::RuntimeFormalExtent;
use super::*;

pub(super) fn lower_runtime_formal_extents<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    (coordinates, functions, shapes): (
        &HashMap<VarName, Coordinate<'dae>>,
        &FunctionRegistry<'_, 'dae>,
        &ShapeEnvironment,
    ),
    body: &mut dae::FunctionBody<'dae>,
    function: &rumoca_core::Function,
    checks: &[RuntimeFormalExtent],
) -> Result<(), dae::DaeConstructionError> {
    for check in checks {
        let declaration = &function.inputs[check.parameter];
        let subscript = &declaration.shape_expr[check.axis];
        let provenance = dae::DaeProvenance::source(subscript.span())?;
        let Subscript::Expr { expr, .. } = subscript else {
            return Err(dae::DaeConstructionError::ShapeMismatch {
                span: provenance.span(),
            });
        };
        let expected =
            lower_function_expression(construction, coordinates, functions, shapes, body, expr)?;
        let Coordinate::FunctionParameter(parameter) =
            coordinates[&VarName::new(&declaration.name)]
        else {
            return Err(dae::DaeConstructionError::ShapeMismatch {
                span: provenance.span(),
            });
        };
        let axis = check.axis + 1;
        let (condition, message) = construction.expressions(|expressions| {
            let coordinate = expressions.at(provenance).function_parameter(parameter)?;
            let index = expressions
                .at(provenance)
                .literal(dae::DaeLiteral::Integer(axis as i64))?;
            let actual = expressions
                .at(provenance)
                .builtin(dae::PureBuiltin::Size, [coordinate, index])?;
            let condition =
                expressions
                    .at(provenance)
                    .binary(dae::BinaryOperator::Equal, actual, expected)?;
            let message = expressions
                .at(provenance)
                .literal(dae::DaeLiteral::String(format!(
                    "Function parameter {} has an unexpected extent on axis {axis}",
                    declaration.name
                )))?;
            Ok::<_, dae::DaeConstructionError>((condition, message))
        })?;
        construction
            .functions(|functions| functions.assertion(body, condition, message, provenance))?;
    }
    Ok(())
}
