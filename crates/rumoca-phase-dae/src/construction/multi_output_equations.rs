use super::*;

/// The discrete owners a model multi-output equation may define.
pub(super) struct MultiOutputDiscreteOwners<'scope, 'dae> {
    pub(super) discrete_values: &'scope mut DiscreteValueStaging<'dae>,
    pub(super) topology: &'scope DiscreteValueTopologyPlan,
    /// The clock of the partition the equation belongs to, when it is clocked.
    pub(super) owner_clock: Option<dae::ClockId<'dae>>,
}

/// The receiving tuple and the called function of one multi-result equation.
pub(super) struct MultiOutputSource<'flat> {
    pub(super) receivers: &'flat [Expression],
    pub(super) name: &'flat rumoca_core::Reference,
    pub(super) arguments: &'flat [Expression],
    pub(super) provenance: dae::DaeProvenance,
    /// The component class equation the receivers instantiate, if any.
    pub(super) occurrence: Option<rumoca_core::ComponentOccurrence>,
}

/// The receiving tuple and call of `(a, b, ...) = f(...)`; any other residual
/// is not a multi-result equation.
fn multi_output_source(
    equation: &flat::Equation,
    occurrence: Option<rumoca_core::ComponentOccurrence>,
) -> Result<MultiOutputSource<'_>, dae::DaeConstructionError> {
    let invalid = || dae::DaeConstructionError::InvalidExpressionForm {
        span: equation.span,
    };
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        rhs,
        ..
    } = &equation.residual
    else {
        return Err(invalid());
    };
    let (
        Expression::Tuple { elements, .. },
        Expression::FunctionCall {
            name,
            args,
            is_constructor: false,
            span,
        },
    ) = (lhs.as_ref(), rhs.as_ref())
    else {
        return Err(invalid());
    };
    Ok(MultiOutputSource {
        receivers: elements,
        name,
        arguments: args,
        provenance: dae::DaeProvenance::source(*span)?,
        occurrence,
    })
}

/// One retained receiver of a multi-result equation: the coordinate it
/// defines, the result ordinal it reads and the field projection of that
/// result (empty for a variable that receives the whole result). A whole
/// record receives one result as one receiver per leaf coordinate.
struct Receiver<'flat> {
    ordinal: usize,
    target: &'flat VarName,
    projection: &'flat [RecordProjectionStep],
    /// The written receiving variable, for a variable that receives a result.
    written: Option<&'flat Expression>,
}

fn plan_receivers<'flat>(
    plan: &'flat MultiOutputEquationPlan,
    source: &MultiOutputSource<'flat>,
) -> Vec<Receiver<'flat>> {
    let variables = plan
        .outputs
        .iter()
        .enumerate()
        .filter_map(|(ordinal, target)| {
            target.as_ref().map(|target| Receiver {
                ordinal,
                target,
                projection: &[],
                written: Some(&source.receivers[ordinal]),
            })
        });
    let leaves = plan.records.iter().flat_map(|record| {
        record
            .plan
            .fields
            .iter()
            .filter_map(move |field| match &field.value {
                RecordEquationFieldValue::AggregateProjection(projection) => Some(Receiver {
                    ordinal: record.ordinal,
                    target: &field.target,
                    projection,
                    written: None,
                }),
                RecordEquationFieldValue::ValueProjection { .. }
                | RecordEquationFieldValue::Coordinate(_) => None,
            })
    });
    let mut receivers = variables.chain(leaves).collect::<Vec<_>>();
    receivers.sort_by_key(|receiver| receiver.ordinal);
    receivers
}

/// The owner that defines the discrete-valued receivers of one equation.
struct DiscreteValueDefinition<'scope, 'dae> {
    staging: &'scope mut DiscreteValueStaging<'dae>,
    owner: DiscreteValueOwnerHandle,
}

pub(super) fn lower_multi_output_equation<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    equation: &flat::Equation,
    plan: &MultiOutputEquationPlan,
    (owner, occurrence): (dae::DaeProvenance, Option<rumoca_core::ComponentOccurrence>),
    discrete: Option<MultiOutputDiscreteOwners<'_, 'dae>>,
) -> Result<(), dae::DaeConstructionError> {
    if let Some(conditional) = conditional_multi_output(equation) {
        return lower_conditional_multi_output(
            construction,
            (coordinates, functions),
            &conditional,
            plan,
            (owner, occurrence),
            discrete,
        );
    }
    lower_multi_output_source(
        construction,
        coordinates,
        functions,
        multi_output_source(equation, occurrence)?,
        plan,
        owner,
        discrete,
    )
}

fn multi_output_symbols<'symbols, 'dae>(
    coordinates: &'symbols HashMap<VarName, Coordinate<'dae>>,
    functions: &'symbols FunctionRegistry<'_, 'dae>,
    discrete: Option<&MultiOutputDiscreteOwners<'_, 'dae>>,
) -> LoweringSymbols<'symbols, 'dae> {
    LoweringSymbols {
        coordinates,
        functions,
        shapes: functions.shapes.model_values(),
        function_body: None,
        values: None,
        owner_clock: discrete.and_then(|discrete| discrete.owner_clock),
        source_comprehension_binders: None,
    }
}

pub(super) fn lower_multi_output_source<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: &FunctionRegistry<'_, 'dae>,
    source: MultiOutputSource<'_>,
    plan: &MultiOutputEquationPlan,
    owner: dae::DaeProvenance,
    discrete: Option<MultiOutputDiscreteOwners<'_, 'dae>>,
) -> Result<(), dae::DaeConstructionError> {
    let symbols = multi_output_symbols(coordinates, functions, discrete.as_ref());
    let receivers = plan_receivers(plan, &source);
    let generated =
        dae::DaeProvenance::generated(dae::DaeGeneration::RecordEquationProjection, owner.span())?;
    let values = receiver_values(construction, symbols, &source, &receivers, generated)?;
    define_receivers(
        construction,
        (coordinates, functions),
        (&receivers, values),
        (owner, source.provenance, source.occurrence, generated),
        discrete,
    )
}

/// A conditional multi-output row (#1017): each receiver reads the selected
/// branch's value. A call branch's call is lowered once, its results shared
/// by every receiver (one call site per branch), and read only through the
/// conditional, so only while its branch is selected.
fn lower_conditional_multi_output<'dae, 'flat>(
    construction: &mut dae::DaeConstruction<'dae>,
    (coordinates, functions): (
        &HashMap<VarName, Coordinate<'dae>>,
        &FunctionRegistry<'_, 'dae>,
    ),
    conditional: &ConditionalMultiOutput<'flat>,
    plan: &MultiOutputEquationPlan,
    (owner, occurrence): (dae::DaeProvenance, Option<rumoca_core::ComponentOccurrence>),
    discrete: Option<MultiOutputDiscreteOwners<'_, 'dae>>,
) -> Result<(), dae::DaeConstructionError> {
    let symbols = multi_output_symbols(coordinates, functions, discrete.as_ref());
    let generated =
        dae::DaeProvenance::generated(dae::DaeGeneration::RecordEquationProjection, owner.span())?;
    let call_source = |function, arguments, span: rumoca_core::Span| {
        dae::DaeProvenance::source(span).map(|provenance| MultiOutputSource {
            receivers: conditional.receivers,
            name: function,
            arguments,
            provenance,
            occurrence,
        })
    };
    // The receivers are planned from the first call branch (analysis proved
    // there is one and that every call branch plans the same receivers).
    let first = conditional
        .branches
        .iter()
        .map(|(_, value)| value)
        .chain(std::iter::once(&conditional.fallback))
        .find_map(|value| match value {
            ConditionalBranchValue::Call {
                function,
                arguments,
                span,
            } => Some(call_source(*function, *arguments, *span)),
            ConditionalBranchValue::Values(_) => None,
        })
        .ok_or(dae::DaeConstructionError::InvalidExpressionForm {
            span: conditional.span,
        })??;
    let receivers = plan_receivers(plan, &first);
    // One branch's values in receiver order: its call lowered once, or its
    // values.
    let branch_values = |construction: &mut dae::DaeConstruction<'dae>,
                         value: &ConditionalBranchValue<'flat>| {
        match value {
            ConditionalBranchValue::Call {
                function,
                arguments,
                span,
            } => {
                let call = call_source(*function, *arguments, *span)?;
                receiver_values(construction, symbols, &call, &receivers, generated)
            }
            ConditionalBranchValue::Values(values) => receivers
                .iter()
                .map(|receiver| {
                    lower_expression(
                        construction,
                        coordinates,
                        functions,
                        &values[receiver.ordinal],
                        None,
                    )
                })
                .collect(),
        }
    };
    // Analysis checked every receiver's shape (one per retained receiver, in
    // the same result-ordinal order).
    if plan.packed.len() != receivers.len() {
        return Err(dae::DaeConstructionError::InvalidExpressionForm {
            span: conditional.span,
        });
    }
    // One conditional over every receiver's scalars: the selected arm is one
    // array, so its call is evaluated once for all the receivers, and each
    // receiver reads its own scalars back in its checked shape.
    let mut arms = Vec::with_capacity(conditional.branches.len());
    for (condition, value) in &conditional.branches {
        let condition = lower_expression(construction, coordinates, functions, condition, None)?;
        let values = branch_values(construction, value)?;
        arms.push((
            condition,
            pack_scalars(construction, generated, values, &plan.packed)?,
        ));
    }
    let fallback = branch_values(construction, &conditional.fallback)?;
    let fallback = pack_scalars(construction, generated, fallback, &plan.packed)?;
    let selected = construction
        .expressions(|expressions| expressions.at(generated).conditional(arms, fallback))?;
    let values = unpack_receivers(construction, generated, selected, &plan.packed)?;
    define_receivers(
        construction,
        (coordinates, functions),
        (&receivers, values),
        (owner, first.provenance, occurrence, generated),
        discrete,
    )
}

/// Element `position` (1-based) of `base`.
fn packed_element<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    generated: dae::DaeProvenance,
    base: dae::ExprId<'dae>,
    position: usize,
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    construction.expressions(|expressions| {
        let index = expressions
            .at(generated)
            .literal(dae::DaeLiteral::Integer(position as i64))?;
        expressions.at(generated).index(
            base,
            [dae::Subscript::Index {
                expression: index,
                provenance: generated,
            }],
        )
    })
}

/// One branch's receiver values as one array of Real scalars: a scalar
/// receiver's value, then each element of a vector receiver's value.
fn pack_scalars<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    generated: dae::DaeProvenance,
    values: Vec<dae::ExprId<'dae>>,
    shapes: &[PackedReceiver],
) -> Result<dae::ExprId<'dae>, dae::DaeConstructionError> {
    let mut scalars = Vec::new();
    for (value, shape) in values.into_iter().zip(shapes) {
        match *shape {
            PackedReceiver::Scalar => scalars.push(value),
            PackedReceiver::Vector(size) => scalars.extend(
                (1..=size)
                    .map(|position| packed_element(construction, generated, value, position))
                    .collect::<Result<Vec<_>, _>>()?,
            ),
        }
    }
    construction.expressions(|expressions| expressions.at(generated).array(scalars))
}

/// Each receiver's value read back from the packed selection, in its checked
/// shape: one element for a scalar, an array of its elements for a vector.
fn unpack_receivers<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    generated: dae::DaeProvenance,
    selected: dae::ExprId<'dae>,
    shapes: &[PackedReceiver],
) -> Result<Vec<dae::ExprId<'dae>>, dae::DaeConstructionError> {
    let mut values = Vec::with_capacity(shapes.len());
    let mut next = 1;
    for shape in shapes {
        values.push(match *shape {
            PackedReceiver::Scalar => {
                next += 1;
                packed_element(construction, generated, selected, next - 1)?
            }
            PackedReceiver::Vector(size) => {
                let elements = (next..next + size)
                    .map(|position| packed_element(construction, generated, selected, position))
                    .collect::<Result<Vec<_>, _>>()?;
                next += size;
                construction.expressions(|expressions| expressions.at(generated).array(elements))?
            }
        });
    }
    Ok(values)
}

/// Define every receiver from its value: a discrete-valued receiver through
/// its planned owner, any other by the residual `receiver - value`.
fn define_receivers<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    (coordinates, functions): (
        &HashMap<VarName, Coordinate<'dae>>,
        &FunctionRegistry<'_, 'dae>,
    ),
    (receivers, values): (&[Receiver<'_>], Vec<dae::ExprId<'dae>>),
    (owner, provenance, occurrence, generated): (
        dae::DaeProvenance,
        dae::DaeProvenance,
        Option<rumoca_core::ComponentOccurrence>,
        dae::DaeProvenance,
    ),
    discrete: Option<MultiOutputDiscreteOwners<'_, 'dae>>,
) -> Result<(), dae::DaeConstructionError> {
    let initialization = discrete.is_none();
    let selected = receivers
        .iter()
        .map(|receiver| (receiver.ordinal, receiver.target))
        .collect::<Vec<_>>();
    let mut definition = discrete_value_definition(coordinates, &selected, discrete, owner)?;
    for (receiver, value) in receivers.iter().zip(values) {
        match (coordinates[receiver.target], definition.as_mut()) {
            (Coordinate::DiscreteValue(target), Some(definition)) => {
                definition
                    .staging
                    .always(definition.owner, target, value, owner, provenance)?;
            }
            (coordinate, _) => {
                let lhs = match receiver.written {
                    Some(written) => {
                        lower_expression(construction, coordinates, functions, written, None)?
                    }
                    None => construction.expressions(|expressions| {
                        expressions.at(generated).coordinate(coordinate.current())
                    })?,
                };
                define_residual_receiver(
                    construction,
                    (lhs, value),
                    coordinate,
                    (owner, initialization, occurrence),
                )?;
            }
        }
    }
    Ok(())
}

/// The value every receiver reads, in receiver order: its result ordinal's
/// call result, projected onto its field.
///
/// Every receiver retains its projection of the same source call occurrence.
fn receiver_values<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: LoweringSymbols<'_, 'dae>,
    source: &MultiOutputSource<'_>,
    receivers: &[Receiver<'_>],
    generated: dae::DaeProvenance,
) -> Result<Vec<dae::ExprId<'dae>>, dae::DaeConstructionError> {
    let call = |construction: &mut dae::DaeConstruction<'dae>| {
        lower_call_operands(
            construction,
            symbols,
            &HashMap::new(),
            source.name,
            source.arguments,
            source.provenance,
        )
    };
    let mut ordinals = receivers
        .iter()
        .map(|receiver| receiver.ordinal)
        .collect::<Vec<_>>();
    ordinals.dedup();
    let shared =
        call(construction)?.results(construction, ordinals.iter().copied(), source.provenance)?;
    let mut values = Vec::with_capacity(receivers.len());
    for receiver in receivers {
        let result = ordinals
            .iter()
            .position(|ordinal| *ordinal == receiver.ordinal)
            .and_then(|position| shared.get(position).copied());
        let result = result.ok_or(dae::DaeConstructionError::InvalidExpressionForm {
            span: source.provenance.span(),
        })?;
        values.push(lower_record_projection(
            construction,
            result,
            receiver.projection,
            generated,
        )?);
    }
    Ok(values)
}

/// The planned B.1c owner of the discrete-valued receivers, if any. Analysis
/// admits discrete receivers only in model equations, so an initialization
/// equation has none.
fn discrete_value_definition<'scope, 'dae>(
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    selected: &[(usize, &VarName)],
    discrete: Option<MultiOutputDiscreteOwners<'scope, 'dae>>,
    owner: dae::DaeProvenance,
) -> Result<Option<DiscreteValueDefinition<'scope, 'dae>>, dae::DaeConstructionError> {
    let targets = selected
        .iter()
        .filter(|(_, target)| matches!(coordinates[*target], Coordinate::DiscreteValue(_)))
        .map(|(_, target)| (*target).clone())
        .collect::<Vec<_>>();
    let Some(discrete) = discrete.filter(|_| !targets.is_empty()) else {
        return Ok(None);
    };
    let handle = discrete
        .discrete_values
        .owner(owner, targets, coordinates, discrete.topology)?;
    Ok(handle.map(|owner| DiscreteValueDefinition {
        staging: discrete.discrete_values,
        owner,
    }))
}

/// A continuous, initialization, or discrete Real receiver is defined by the
/// residual `receiver - result`.
fn define_residual_receiver<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    (lhs, value): (dae::ExprId<'dae>, dae::ExprId<'dae>),
    coordinate: Coordinate<'dae>,
    (owner, initialization, occurrence): (
        dae::DaeProvenance,
        bool,
        Option<rumoca_core::ComponentOccurrence>,
    ),
) -> Result<(), dae::DaeConstructionError> {
    let residual = generated_residual(construction, owner, lhs, value)?;
    match coordinate {
        Coordinate::DiscreteReal(_) => {
            construction.discrete(|system| {
                system.real_equation(owner, |equation| equation.residual(residual))
            })?;
        }
        _ if initialization => {
            construction.initialization(|system| {
                system.component_value_equation(owner, residual, occurrence)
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
