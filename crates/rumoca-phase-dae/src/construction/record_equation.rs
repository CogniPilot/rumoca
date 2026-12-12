use super::*;

/// Lower one record equation as its field equations.
///
/// Each field equation joins the system its target's coordinate selects
/// (MLS 3.7 §8.3.1 expands an equality of records member-wise): continuous
/// fields are residuals of the continuous (or initialization) system, a
/// discrete Real field is a discrete Real residual, and the discrete-valued
/// fields are assignments of the equation's one planned B.1c owner. Every
/// field reads one lowering of the right side, so the call it holds is one
/// occurrence however many fields project it. `discrete` is `None` for an
/// initialization equation, whose fields are all initialization residuals.
pub(super) fn lower_record_equation<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    (equation, plan): (&flat::Equation, &RecordEquationPlan),
    (owner, occurrence): (dae::DaeProvenance, Option<rumoca_core::ComponentOccurrence>),
    mut discrete: Option<MultiOutputDiscreteOwners<'_, 'dae>>,
) -> Result<(), dae::DaeConstructionError> {
    let Expression::Binary {
        op: OpBinary::Sub,
        rhs,
        ..
    } = &equation.residual
    else {
        unreachable!("record equation certificate has a subtraction residual")
    };
    let generated =
        dae::DaeProvenance::generated(dae::DaeGeneration::RecordEquationProjection, equation.span)?;
    let shared = lower_record_aggregate(construction, coordinates, functions, plan, rhs)?;
    let discrete_owner = record_discrete_owner(coordinates, plan, discrete.as_mut(), owner)?;
    for field in &plan.fields {
        let value = record_field_value(construction, coordinates, field, &shared, generated)?;
        match (
            coordinates[&field.target],
            discrete.as_mut(),
            discrete_owner,
        ) {
            (Coordinate::DiscreteValue(target), Some(discrete), Some(handle)) => {
                discrete.discrete_values.always(
                    handle,
                    target,
                    value,
                    owner,
                    dae::DaeProvenance::source(equation.span)?,
                )?;
            }
            (coordinate, discrete, _) => define_field_residual(
                construction,
                (coordinate, value),
                (owner, generated, occurrence),
                discrete.is_some(),
            )?,
        }
    }
    Ok(())
}

/// The residual `target - value` of one field equation, in the system the
/// target's coordinate selects: initialization for an initial equation, the
/// discrete Real system for a discrete Real target, and otherwise the
/// continuous system.
fn define_field_residual<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    (coordinate, value): (Coordinate<'dae>, dae::ExprId<'dae>),
    (owner, generated, occurrence): (
        dae::DaeProvenance,
        dae::DaeProvenance,
        Option<rumoca_core::ComponentOccurrence>,
    ),
    model_equation: bool,
) -> Result<(), dae::DaeConstructionError> {
    let lhs = construction
        .expressions(|expressions| expressions.at(generated).coordinate(coordinate.current()))?;
    let residual = construction.expressions(|expressions| {
        expressions
            .at(generated)
            .binary(dae::BinaryOperator::Subtract, lhs, value)
    })?;
    match coordinate {
        _ if !model_equation => {
            construction.initialization(|system| {
                system.component_value_equation(owner, residual, occurrence)
            })?;
        }
        Coordinate::DiscreteReal(_) => {
            construction.discrete(|system| {
                system.real_equation(owner, |equation| equation.residual(residual))
            })?;
        }
        _ => {
            construction.continuous(|system| {
                system.component_value_equation(owner, residual, occurrence)
            })?;
        }
    }
    Ok(())
}

/// The planned owner of the equation's discrete-valued fields, if it has any.
fn record_discrete_owner<'dae>(
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    plan: &RecordEquationPlan,
    discrete: Option<&mut MultiOutputDiscreteOwners<'_, 'dae>>,
    owner: dae::DaeProvenance,
) -> Result<Option<DiscreteValueOwnerHandle>, dae::DaeConstructionError> {
    let targets = plan
        .fields
        .iter()
        .filter(|field| matches!(coordinates[&field.target], Coordinate::DiscreteValue(_)))
        .map(|field| field.target.clone())
        .collect::<Vec<_>>();
    let Some(discrete) = discrete.filter(|_| !targets.is_empty()) else {
        return Ok(None);
    };
    discrete
        .discrete_values
        .owner(owner, targets, coordinates, discrete.topology)
}

/// The lowered values a record equation's projections read: the whole right
/// side for [`RecordAggregate::Whole`], or each of the plan's
/// [`RecordAggregate::Values`] in order.
struct LoweredAggregate<'dae> {
    whole: Option<dae::ExprId<'dae>>,
    values: Vec<dae::ExprId<'dae>>,
}

/// Lower the plan's aggregate once: the whole right side when a field
/// projects it, or each of the plan's record values.
fn lower_record_aggregate<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    plan: &RecordEquationPlan,
    rhs: &Expression,
) -> Result<LoweredAggregate<'dae>, dae::DaeConstructionError> {
    match &plan.aggregate {
        RecordAggregate::Whole => Ok(LoweredAggregate {
            whole: plan
                .fields
                .iter()
                .any(|field| {
                    matches!(
                        field.value,
                        RecordEquationFieldValue::AggregateProjection(_)
                    )
                })
                .then(|| lower_expression(construction, coordinates, functions, rhs, None))
                .transpose()?,
            values: Vec::new(),
        }),
        RecordAggregate::Values(values) => Ok(LoweredAggregate {
            whole: None,
            values: values
                .iter()
                .map(|value| lower_expression(construction, coordinates, functions, value, None))
                .collect::<Result<_, _>>()?,
        }),
    }
}

/// The value one field equation equates its target with.
fn record_field_value<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    field: &RecordEquationFieldPlan,
    aggregate: &LoweredAggregate<'dae>,
    generated: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    match &field.value {
        RecordEquationFieldValue::AggregateProjection(projection) => lower_record_projection(
            construction,
            aggregate
                .whole
                .expect("an aggregate record field reads one lowered aggregate value"),
            projection,
            generated,
        ),
        RecordEquationFieldValue::ValueProjection { value, projection } => lower_record_projection(
            construction,
            aggregate.values[*value],
            projection,
            generated,
        ),
        RecordEquationFieldValue::Coordinate(source) => construction.expressions(|expressions| {
            expressions
                .at(generated)
                .coordinate(coordinates[source].current())
        }),
    }
}

pub(super) fn lower_record_projection<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    mut value: dae::ExprId<'dae>,
    projection: &[RecordProjectionStep],
    generated: dae::DaeProvenance,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    for step in projection {
        value = match step {
            RecordProjectionStep::Field(ordinal) => construction
                .expressions(|expressions| expressions.at(generated).field(value, *ordinal))?,
            RecordProjectionStep::Element(subscripts) => {
                let subscripts = element_subscripts(construction, subscripts, generated)?;
                construction
                    .expressions(|expressions| expressions.at(generated).index(value, subscripts))?
            }
        };
    }
    Ok(value)
}

/// The literal index subscripts of one element of an array of records.
fn element_subscripts<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    subscripts: &[i64],
    generated: dae::DaeProvenance,
) -> Result<Vec<dae::Subscript<'dae>>, dae::DaeConstructionError> {
    let mut selected = Vec::with_capacity(subscripts.len());
    for subscript in subscripts {
        let expression = construction.expressions(|expressions| {
            expressions
                .at(generated)
                .literal(dae::DaeLiteral::Integer(*subscript))
        })?;
        selected.push(dae::Subscript::Index {
            expression,
            provenance: generated,
        });
    }
    Ok(selected)
}
