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
        let coordinate = construction
            .expressions(|expressions| expressions.at(provenance).function_parameter(parameter))?;
        let axis = check.axis + 1;
        let message = format!(
            "Function parameter {} has an unexpected extent on axis {axis}",
            declaration.name,
        );
        assert_extent(
            construction,
            body,
            (coordinate, expected),
            axis,
            message,
            provenance,
        )?;
    }
    Ok(())
}

/// Check a received descriptor against its declared dynamic local extent.
pub(super) fn lower_tuple_extent_checks<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: function_statements::FunctionSymbols<'_, 'dae>,
    body: &mut dae::FunctionBody<'dae>,
    receiver: &VarName,
    target: dae::FunctionValueId<'dae>,
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    for check in symbols.shapes.tuple_extent_checks(receiver) {
        let expected = lower_function_expression_scoped(
            construction,
            symbols.coordinates,
            symbols.functions,
            symbols.shapes,
            body,
            symbols.binders,
            &check.expected,
        )?;
        let coordinate =
            construction.functions(|functions| functions.read(body, target, provenance))?;
        let axis = check.axis + 1;
        let message = format!("Tuple receiver {receiver} has an unexpected extent on axis {axis}");
        assert_extent(
            construction,
            body,
            (coordinate, expected),
            axis,
            message,
            provenance,
        )?;
    }
    Ok(())
}

fn assert_extent<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    body: &mut dae::FunctionBody<'dae>,
    (coordinate, expected): (dae::ExprId<'dae>, dae::ExprId<'dae>),
    axis: usize,
    message: String,
    provenance: dae::DaeProvenance,
) -> Result<(), dae::DaeConstructionError> {
    let (condition, message) = construction.expressions(|expressions| {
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
            .literal(dae::DaeLiteral::String(message))?;
        Ok::<_, dae::DaeConstructionError>((condition, message))
    })?;
    construction.functions(|functions| functions.assertion(body, condition, message, provenance))
}
