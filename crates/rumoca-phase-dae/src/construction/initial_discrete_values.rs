use super::*;

/// Lower every MLS §8.6 discrete initial value the replay proved.
///
/// The initialization system owns the value each discrete coordinate holds
/// when initialization finishes; the equation-section owner (an MLS §8.5
/// `when`, a binding, or an algorithm assignment) keeps every later instant.
/// Lower in the analysis plan's dependency order. Each read of an earlier
/// definition reuses its checked expression ID, including Integer-to-Real
/// promotion, without copying a chain of expressions into every consumer.
pub(super) fn lower_initial_discrete_values<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    analysis: &Analysis,
) -> Result<(), dae::DaeConstructionError> {
    let mut values = HashMap::new();
    for (target, definition) in &analysis.initial_discrete_values {
        let value = lower_model_algorithm_expression(
            construction,
            coordinates,
            functions,
            &values,
            &definition.value,
        )?;
        let provenance = dae::DaeProvenance::source(definition.span)?;
        let coordinate = coordinates
            .get(target)
            .copied()
            .expect("a planned discrete initial target has a lowered coordinate");
        let value = if matches!(coordinate, Coordinate::DiscreteReal(_)) {
            promote_initial_integer_to_real(construction, value, provenance)?
        } else {
            value
        };
        match coordinate {
            Coordinate::DiscreteReal(id) => construction.initialization(|initialization| {
                initialization
                    .discrete_real_initial_value(id, value, provenance)
                    .map(|_| ())
            }),
            Coordinate::DiscreteValue(id) => construction.initialization(|initialization| {
                initialization
                    .discrete_value_initial_value(id, value, provenance)
                    .map(|_| ())
            }),
            _ => Err(dae::DaeConstructionError::InvalidVariableRole {
                name: target.clone(),
                span: definition.span,
            }),
        }?;
        values.insert(target.clone(), value);
    }
    Ok(())
}

/// MLS §10.6.13 promotes an Integer expression in a Real assignment context.
///
/// DAE owners retain exact primitive types, so the phase makes the promotion
/// explicit as the checked mixed-numeric identity `value + 0.0`. The ordinary
/// binary constructor derives the Real result type and preserves the value's
/// variability and dependencies; no owner or caller supplies those facts.
fn promote_initial_integer_to_real<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    value: dae::ExprId<'dae>,
    owner: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let value_type =
        construction.expressions(|expressions| expressions.value_type(value, owner))?;
    if !value_type.is_scalar() || value_type.scalar_type() != dae::ScalarType::Integer {
        return Ok(value);
    }
    let generated =
        dae::DaeProvenance::generated(dae::DaeGeneration::InitializationEquation, owner.span())?;
    let zero = construction.expressions(|expressions| {
        expressions
            .at(generated)
            .literal(dae::DaeLiteral::Real(0.0))
    })?;
    construction.expressions(|expressions| {
        expressions
            .at(generated)
            .binary(dae::BinaryOperator::Add, value, zero)
    })
}
