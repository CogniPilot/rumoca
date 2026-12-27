use super::*;

/// Typed owner for one MLS §12.4.3 multi-result equation.
pub(in crate::construction) struct MultiOutputEquationPlan {
    /// One receiving slot per function result ordinal; `None` is an omitted
    /// receiver in the source tuple, or a whole record that `records` owns.
    pub(in crate::construction) outputs: Vec<Option<VarName>>,
    /// Scalar sizes of selected continuous receivers (MLS §10.6, §12.4.3).
    pub(super) selected_sizes: HashMap<VarName, usize>,
    /// The whole records that receive one record-valued result: each leaf
    /// coordinate reads its field projection of the result.
    pub(in crate::construction) records: Vec<MultiOutputRecord>,
    /// The checked shape of each retained receiver of a conditional row
    /// (#1017), in result-ordinal order: the row selects one packed array of
    /// every receiver's Real scalars. Empty for every other row.
    pub(in crate::construction) packed: Vec<PackedReceiver>,
}

/// The shape a receiver of a conditional multi-output row takes from, and
/// gives back to, the packed selection of Real scalars.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(in crate::construction) enum PackedReceiver {
    Scalar,
    Vector(usize),
}

/// One whole record receiving the record-valued result at `ordinal`.
pub(in crate::construction) struct MultiOutputRecord {
    pub(in crate::construction) ordinal: usize,
    pub(in crate::construction) plan: RecordEquationPlan,
}

/// A model algorithm that is one tuple call means the multi-output equation
/// with the same receivers (MLS 3.7 §11.1, §12.4.3), which owns continuous
/// and discrete receivers alike. A call that receives only discrete values
/// stays a discrete update of the event system.
pub(super) struct LoneTupleCall<'flat> {
    pub(super) comp: &'flat rumoca_core::Reference,
    pub(super) args: &'flat [Expression],
    pub(super) outputs: &'flat [Option<rumoca_core::ComponentReference>],
    pub(super) span: Span,
}

impl<'flat> LoneTupleCall<'flat> {
    pub(super) fn from_section(algorithm: &'flat flat::Algorithm) -> Option<Self> {
        let [
            rumoca_core::Statement::FunctionCall {
                comp,
                args,
                outputs,
                span,
            },
        ] = algorithm.statements.as_slice()
        else {
            return None;
        };
        Some(LoneTupleCall {
            comp,
            args,
            outputs,
            span: *span,
        })
    }

    /// The call as the right side of its multi-output equation.
    pub(super) fn call(&self) -> Expression {
        Expression::FunctionCall {
            name: self.comp.clone(),
            args: self.args.to_vec(),
            is_constructor: false,
            span: self.span,
        }
    }

    pub(super) fn receivers(&self) -> Vec<VarName> {
        self.outputs
            .iter()
            .flatten()
            .map(rumoca_core::ComponentReference::to_var_name)
            .collect()
    }
}

/// The one tuple call `algorithm` consists of, when it receives at least one
/// continuous value and every receiver is continuous or discrete.
pub(super) fn lone_tuple_call<'flat>(
    algorithm: &'flat flat::Algorithm,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<LoneTupleCall<'flat>> {
    let call = LoneTupleCall::from_section(algorithm)?;
    let role = |output: &rumoca_core::ComponentReference| roles.get(&output.to_var_name());
    let continuous = |output: &rumoca_core::ComponentReference| {
        matches!(
            role(output),
            Some(PlannedRole::State | PlannedRole::Algebraic | PlannedRole::Output)
        )
    };
    let discrete = |output: &rumoca_core::ComponentReference| {
        matches!(
            role(output),
            Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
        )
    };
    let receivers = || call.outputs.iter().flatten();
    (receivers().any(continuous)
        && receivers().all(|output| continuous(output) || discrete(output)))
    .then_some(call)
}

pub(super) fn analyze_declarative_function_call(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    shapes: &FunctionShapeAnalysis,
) -> Result<Option<ModelAlgorithmPlan>, ToDaeError> {
    let Some(call) = lone_tuple_call(algorithm, roles) else {
        return Ok(None);
    };
    require_span(algorithm.span, "model algorithm")?;
    let (receivers, plan) = checked_tuple_call(flat, roles, states, shapes, call)?;
    Ok(Some(ModelAlgorithmPlan::DeclarativeFunctionCall {
        receivers,
        plan,
    }))
}

pub(super) fn checked_tuple_call(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    shapes: &FunctionShapeAnalysis,
    call: LoneTupleCall<'_>,
) -> Result<(Vec<Expression>, MultiOutputEquationPlan), ToDaeError> {
    let LoneTupleCall {
        comp,
        args,
        outputs,
        span,
    } = call;
    super::model_algorithm_statements::validate_function_call_callee(comp, span)?;
    for output in outputs.iter().flatten() {
        let target = output.to_var_name();
        for argument in args {
            super::model_algorithms::reject_read_before_definition(flat, argument, &target, false)?;
        }
    }
    let receivers = outputs
        .iter()
        .map(|output| match output {
            Some(output) => Expression::VarRef {
                name: rumoca_core::component_ref_to_base_reference(output),
                subscripts: output
                    .parts()
                    .iter()
                    .flat_map(|part| part.subs.clone())
                    .collect(),
                span: output.span(),
            },
            None => Expression::Empty { span },
        })
        .collect::<Vec<_>>();
    let plan = validate_multi_output_equation(
        flat,
        roles,
        states,
        shapes,
        MultiOutputEquationSource {
            receivers: &receivers,
            function: comp,
            arguments: args,
            span,
        },
        false,
    )?;
    Ok((receivers, plan))
}

pub(super) fn analyze_multi_output_equations(
    flat: &flat::Model,
    equations: &[flat::Equation],
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    shapes: &FunctionShapeAnalysis,
    initialization: bool,
) -> Result<HashMap<usize, MultiOutputEquationPlan>, ToDaeError> {
    let mut plans = HashMap::new();
    for (row, equation) in equations.iter().enumerate() {
        let plan = if let Some(source) = multi_output_equation(equation) {
            validate_multi_output_equation(flat, roles, states, shapes, source, initialization)?
        } else if let Some(conditional) = conditional_multi_output(equation) {
            validate_conditional_multi_output(
                &conditional,
                (flat, roles, states, shapes, initialization),
            )?
        } else {
            continue;
        };
        plans.insert(row, plan);
    }
    Ok(plans)
}

/// One branch value of a conditional multi-output row: a call, or one value
/// per receiver.
pub(in crate::construction) enum ConditionalBranchValue<'flat> {
    Call {
        function: &'flat rumoca_core::Reference,
        arguments: &'flat [Expression],
        span: Span,
    },
    Values(&'flat [Expression]),
}

/// A run-time if-equation whose branches define the receivers of a
/// multi-output call (#1017): `if c1 then (r) - v1 elseif ... else (r) - vN`,
/// one receiver tuple in every branch.
pub(in crate::construction) struct ConditionalMultiOutput<'flat> {
    pub(in crate::construction) receivers: &'flat [Expression],
    pub(in crate::construction) branches: Vec<(&'flat Expression, ConditionalBranchValue<'flat>)>,
    pub(in crate::construction) fallback: ConditionalBranchValue<'flat>,
    pub(in crate::construction) span: Span,
}

/// The conditional multi-output row `equation` is, if any.
pub(in crate::construction) fn conditional_multi_output(
    equation: &flat::Equation,
) -> Option<ConditionalMultiOutput<'_>> {
    let Expression::If {
        branches,
        else_branch,
        ..
    } = &equation.residual
    else {
        return None;
    };
    let (receivers, fallback) = conditional_branch(else_branch)?;
    let branches = branches
        .iter()
        .map(|(condition, residual)| {
            // Flatten writes every branch with the one aligned receiver tuple.
            let (elements, value) = conditional_branch(residual)?;
            (elements == receivers).then_some((condition, value))
        })
        .collect::<Option<Vec<_>>>()?;
    let calls = branches
        .iter()
        .map(|(_, value)| value)
        .chain(std::iter::once(&fallback))
        .any(|value| matches!(value, ConditionalBranchValue::Call { .. }));
    calls.then_some(ConditionalMultiOutput {
        receivers,
        branches,
        fallback,
        span: equation.span,
    })
}

/// One branch residual `(r) - value` of a conditional multi-output row.
fn conditional_branch(
    residual: &Expression,
) -> Option<(&[Expression], ConditionalBranchValue<'_>)> {
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        rhs,
        ..
    } = residual
    else {
        return None;
    };
    let Expression::Tuple { elements, .. } = lhs.as_ref() else {
        return None;
    };
    let value = match rhs.as_ref() {
        Expression::FunctionCall {
            name,
            args,
            is_constructor: false,
            span,
        } => ConditionalBranchValue::Call {
            function: name,
            arguments: args,
            span: *span,
        },
        Expression::Tuple {
            elements: values, ..
        } if values.len() == elements.len() => ConditionalBranchValue::Values(values),
        _ => return None,
    };
    Some((elements, value))
}

/// The plan of a conditional multi-output row: every call branch must plan
/// the same receivers, each a Real scalar or vector variable, so one packed
/// array of Real scalars carries every receiver's value (see
/// `packed_receivers`). The first call branch's plan is the row's.
fn validate_conditional_multi_output(
    conditional: &ConditionalMultiOutput<'_>,
    (flat, roles, states, shapes, initialization): (
        &flat::Model,
        &HashMap<VarName, PlannedRole>,
        &HashSet<VarName>,
        &FunctionShapeAnalysis,
        bool,
    ),
) -> Result<MultiOutputEquationPlan, ToDaeError> {
    let validate = |source| {
        validate_multi_output_equation(flat, roles, states, shapes, source, initialization)
    };
    let values = conditional
        .branches
        .iter()
        .map(|(_, value)| value)
        .chain(std::iter::once(&conditional.fallback));
    let mut plan: Option<MultiOutputEquationPlan> = None;
    for value in values {
        let ConditionalBranchValue::Call {
            function,
            arguments,
            span,
        } = value
        else {
            continue;
        };
        let branch_plan = validate(MultiOutputEquationSource {
            receivers: conditional.receivers,
            function,
            arguments,
            span: *span,
        })?;
        match &plan {
            Some(first) if first.outputs != branch_plan.outputs => {
                return Err(ToDaeError::unsupported_flat(
                    "multi-output if-equation",
                    "the branches' calls define different receivers".to_string(),
                    conditional.span,
                ));
            }
            Some(_) => {}
            None => plan = Some(branch_plan),
        }
    }
    let Some(mut plan) = plan else {
        return Err(ToDaeError::unsupported_flat(
            "multi-output if-equation",
            "no branch of the row is a call".to_string(),
            conditional.span,
        ));
    };
    plan.packed = packed_receivers(conditional, &plan, flat, shapes)?;
    Ok(plan)
}

/// The packed shape of every retained receiver of a conditional row, checked
/// before anything is constructed: each must be a Real scalar or vector
/// variable. Other receivers (records, other scalar types, higher ranks) are
/// refused here rather than coerced into the packed array.
fn packed_receivers(
    conditional: &ConditionalMultiOutput<'_>,
    plan: &MultiOutputEquationPlan,
    flat: &flat::Model,
    shapes: &FunctionShapeAnalysis,
) -> Result<Vec<PackedReceiver>, ToDaeError> {
    let refuse = |detail: String| {
        ToDaeError::unsupported_flat("multi-output if-equation", detail, conditional.span)
    };
    if !plan.records.is_empty() {
        return Err(refuse(
            "a run-time if-equation cannot yet select a record receiver".to_string(),
        ));
    }
    // The branches that give the receivers' values directly; a call branch's
    // results were checked against the receivers with the plan.
    let value_branches = conditional
        .branches
        .iter()
        .map(|(_, value)| value)
        .chain(std::iter::once(&conditional.fallback))
        .filter_map(|value| match value {
            ConditionalBranchValue::Values(values) => Some(*values),
            ConditionalBranchValue::Call { .. } => None,
        })
        .collect::<Vec<_>>();
    let mut packed = Vec::new();
    for (ordinal, (receiver, target)) in conditional.receivers.iter().zip(&plan.outputs).enumerate()
    {
        let Some(target) = target else {
            continue;
        };
        let real = flat.variables.get(target).is_some_and(|variable| {
            effective_variable_scalar_type(flat, variable) == Some(dae::ScalarType::Real)
        });
        if !real {
            return Err(refuse(format!(
                "a run-time if-equation can only select Real receivers, and `{target}` is not Real"
            )));
        }
        let shape = shapes.expression_shape(receiver, shapes.model_values())?;
        // Every value a branch gives this receiver has the receiver's shape,
        // so packing reads every element of it and nothing beyond it.
        for values in &value_branches {
            let value_shape = match values.get(ordinal) {
                Some(value) => shapes.expression_shape(value, shapes.model_values())?,
                None => return Err(refuse(format!("a branch gives `{target}` no value"))),
            };
            if value_shape != shape {
                return Err(refuse(format!(
                    "a branch gives `{target}` a value of shape {value_shape:?}, but `{target}` has shape {shape:?}"
                )));
            }
        }
        packed.push(match shape.as_slice() {
            [] => PackedReceiver::Scalar,
            [0] => {
                return Err(refuse(format!(
                    "a run-time if-equation cannot yet select the empty receiver `{target}`"
                )));
            }
            [size] => PackedReceiver::Vector(*size as usize),
            _ => {
                return Err(refuse(format!(
                    "a run-time if-equation cannot yet select receiver `{target}` of rank 2 or more"
                )));
            }
        });
    }
    Ok(packed)
}

struct MultiOutputEquationSource<'source> {
    receivers: &'source [Expression],
    function: &'source rumoca_core::Reference,
    arguments: &'source [Expression],
    span: Span,
}

fn multi_output_equation(equation: &flat::Equation) -> Option<MultiOutputEquationSource<'_>> {
    let Expression::Binary {
        op: OpBinary::Sub,
        lhs,
        rhs,
        ..
    } = &equation.residual
    else {
        return None;
    };
    let Expression::Tuple { elements, .. } = lhs.as_ref() else {
        return None;
    };
    let Expression::FunctionCall {
        name,
        args,
        is_constructor: false,
        ..
    } = rhs.as_ref()
    else {
        return None;
    };
    Some(MultiOutputEquationSource {
        receivers: elements,
        function: name,
        arguments: args,
        span: equation.span,
    })
}

/// MLS §12.4.3 evaluates the call once. Every retained result is a projection
/// of one call occurrence, and Solve lowers the projections of one occurrence
/// together with one call site; an impure body is still refused until every
/// backend is shown to keep that single evaluation.
fn require_single_evaluation(
    function: &rumoca_core::Function,
    name: &rumoca_core::Reference,
    span: Span,
) -> Result<(), ToDaeError> {
    if function.body_is_pure() {
        return Ok(());
    }
    Err(ToDaeError::unsupported_flat(
        "multi-output equation",
        format!(
            "MLS §12.4.3 evaluates a multi-result call once, but the canonical DAE reads \
             each result as its own call: `{}` is impure, so repeated evaluation would not \
             preserve the source equation",
            name.as_str()
        ),
        span,
    ))
}

fn validate_multi_output_equation(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    shapes: &FunctionShapeAnalysis,
    source: MultiOutputEquationSource<'_>,
    initialization: bool,
) -> Result<MultiOutputEquationPlan, ToDaeError> {
    require_span(source.span, "multi-output equation")?;
    let call = shapes.call_certificate(
        source.function,
        source.arguments,
        shapes.model_values(),
        source.span,
    )?;
    let certificate = shapes
        .certificate(&call.specialization)
        .expect("a call-shape certificate names a function certificate");
    // MLS §12.4.3 lets the receiving list be truncated to discard trailing
    // results, so it may be shorter than the result list but never longer.
    if source.receivers.len() > certificate.results.len() {
        return Err(ToDaeError::unsupported_flat(
            "multi-output equation",
            format!(
                "`{}` returns {} values but the receiving tuple has {} slots",
                source.function.as_str(),
                certificate.results.len(),
                source.receivers.len()
            ),
            source.span,
        ));
    }
    let function = &flat.functions[&certificate.key.function];
    require_single_evaluation(function, source.function, source.span)?;
    let mut outputs = Vec::with_capacity(source.receivers.len());
    let mut records = Vec::new();
    let mut selected_sizes = HashMap::new();
    let mut claimed = HashSet::new();
    let context = ReceiverValidation {
        flat,
        shapes,
        roles,
        function,
        call_prefix: &call.prefix,
        equation_span: source.span,
        initialization,
    };
    for (ordinal, (receiver, result_shape)) in source
        .receivers
        .iter()
        .zip(&certificate.results)
        .enumerate()
    {
        let Some(result_shape) = result_shape.fixed() else {
            if matches!(receiver, Expression::Empty { .. }) {
                outputs.push(None);
                continue;
            }
            return Err(ToDaeError::unsupported_flat(
                "multi-output equation",
                format!("result {} requires a runtime tensor receiver", ordinal + 1),
                source.span,
            ));
        };
        if let Some(record) = record_receiver(flat, receiver) {
            let plan =
                validate_record_receiver(context, record, (result_shape, ordinal), &mut claimed)?;
            records.push(MultiOutputRecord { ordinal, plan });
            outputs.push(None);
            continue;
        }
        let target = validate_receiver(context, receiver, result_shape, ordinal, &mut claimed)?;
        record_selected_size(context, receiver, target.as_ref(), &mut selected_sizes)?;
        outputs.push(target);
    }
    if outputs.iter().all(Option::is_none) && records.is_empty() {
        return Err(ToDaeError::unsupported_flat(
            "multi-output equation",
            "a receiving tuple must retain at least one function result",
            source.span,
        ));
    }
    for argument in source.arguments {
        validate_model_expression_with_record_array_fields(
            flat,
            argument,
            roles,
            states,
            shapes.record_array_fields(),
            shapes.model_values(),
        )?;
    }
    Ok(MultiOutputEquationPlan {
        outputs,
        records,
        selected_sizes,
        packed: Vec::new(),
    })
}

fn record_selected_size(
    context: ReceiverValidation<'_>,
    receiver: &Expression,
    target: Option<&VarName>,
    sizes: &mut HashMap<VarName, usize>,
) -> Result<(), ToDaeError> {
    let (Some(target), Expression::VarRef { subscripts, .. }) = (target, receiver) else {
        return Ok(());
    };
    if subscripts.is_empty() {
        return Ok(());
    }
    let size = context
        .shapes
        .expression_shape(receiver, context.shapes.model_values())?
        .into_iter()
        .try_fold(1usize, |n, size| n.checked_mul(size as usize))
        .ok_or_else(|| {
            invalid_receiver(receiver, context.equation_span, "has too many elements")
        })?;
    sizes.insert(target.clone(), size);
    Ok(())
}

#[derive(Clone, Copy)]
struct ReceiverValidation<'scope> {
    flat: &'scope flat::Model,
    shapes: &'scope FunctionShapeAnalysis,
    roles: &'scope HashMap<VarName, PlannedRole>,
    function: &'scope rumoca_core::Function,
    call_prefix: &'scope [u32],
    equation_span: Span,
    initialization: bool,
}

fn validate_receiver(
    context: ReceiverValidation<'_>,
    receiver: &Expression,
    result_shape: &[u32],
    ordinal: usize,
    claimed: &mut HashSet<VarName>,
) -> Result<Option<VarName>, ToDaeError> {
    if matches!(receiver, Expression::Empty { .. }) {
        return Ok(None);
    }
    let Expression::VarRef {
        name,
        subscripts,
        span,
        ..
    } = receiver
    else {
        return Err(invalid_receiver(
            receiver,
            context.equation_span,
            "must be a direct variable reference",
        ));
    };
    if !subscripts.is_empty()
        && !matches!(
            context.roles.get(name.var_name()),
            Some(PlannedRole::State | PlannedRole::Output | PlannedRole::Algebraic)
        )
    {
        return Err(invalid_receiver(
            receiver,
            context.equation_span,
            "must receive one whole function result",
        ));
    }
    let target = name.var_name().clone();
    if !claimed.insert(target.clone()) {
        return Err(ToDaeError::unsupported_flat(
            "multi-output equation",
            format!("receiving variable `{target}` occurs more than once"),
            *span,
        ));
    }
    require_owned_receiver(context, &target, *span)?;
    validate_receiver_type_and_shape(context, receiver, result_shape, ordinal, &target, *span)?;
    Ok(Some(target))
}

/// A receiver is a coordinate this equation may own: continuous, discrete (a
/// discrete receiver is defined by its result ordinal the same way a
/// continuous one is; its owner is the discrete system, MLS Appendix B), or an
/// initial parameter of an initialization equation.
fn require_owned_receiver(
    context: ReceiverValidation<'_>,
    target: &VarName,
    span: Span,
) -> Result<(), ToDaeError> {
    let role = context.roles.get(target);
    let continuous = matches!(
        role,
        Some(PlannedRole::State | PlannedRole::Algebraic | PlannedRole::Output)
    );
    let discrete = !context.initialization
        && matches!(
            role,
            Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
        );
    let initial_parameter = context.initialization && matches!(role, Some(PlannedRole::Parameter));
    if continuous || discrete || initial_parameter {
        return Ok(());
    }
    Err(ToDaeError::unsupported_flat(
        "multi-output equation",
        format!(
            "receiving variable `{target}` is not a coordinate owned by this {} equation",
            if context.initialization {
                "initial"
            } else {
                "continuous"
            }
        ),
        span,
    ))
}

/// A receiving slot that names a whole record: a variable reference that
/// names no Flat variable.
struct RecordReceiver<'flat> {
    record: &'flat flat::RecordInstance,
    expression: &'flat Expression,
    name: &'flat rumoca_core::Reference,
    subscripts: &'flat [rumoca_core::Subscript],
    span: Span,
}

/// The whole record a receiving slot names, when it names no Flat variable.
fn record_receiver<'flat>(
    flat: &'flat flat::Model,
    receiver: &'flat Expression,
) -> Option<RecordReceiver<'flat>> {
    let Expression::VarRef {
        name,
        subscripts,
        span,
    } = receiver
    else {
        return None;
    };
    let record = (!flat.variables.contains_key(name.var_name()))
        .then(|| flat.record_instances.get(name.var_name()))
        .flatten()?;
    Some(RecordReceiver {
        record,
        expression: receiver,
        name,
        subscripts,
        span: *span,
    })
}

/// A whole record receiving one record-valued result: every leaf coordinate
/// of the record is an owned receiver and reads its field projection of the
/// result.
fn validate_record_receiver(
    context: ReceiverValidation<'_>,
    receiver: RecordReceiver<'_>,
    (result_shape, ordinal): (&[u32], usize),
    claimed: &mut HashSet<VarName>,
) -> Result<RecordEquationPlan, ToDaeError> {
    let RecordReceiver {
        record,
        expression,
        name,
        subscripts,
        span,
    } = receiver;
    if !subscripts.is_empty() || !context.call_prefix.is_empty() || !result_shape.is_empty() {
        return Err(invalid_receiver(
            expression,
            context.equation_span,
            "must receive one whole scalar record result",
        ));
    }
    let fields = record_result_fields(
        context.flat,
        record,
        name.var_name(),
        &context.function.outputs[ordinal],
        span,
    )?;
    for field in &fields {
        if !claimed.insert(field.target.clone()) {
            return Err(ToDaeError::unsupported_flat(
                "multi-output equation",
                format!(
                    "receiving variable `{}` occurs more than once",
                    field.target
                ),
                span,
            ));
        }
        require_owned_receiver(context, &field.target, span)?;
    }
    Ok(RecordEquationPlan {
        fields,
        aggregate: RecordAggregate::Whole,
    })
}

fn validate_receiver_type_and_shape(
    context: ReceiverValidation<'_>,
    receiver: &Expression,
    result_shape: &[u32],
    ordinal: usize,
    target: &VarName,
    span: Span,
) -> Result<(), ToDaeError> {
    let variable = &context.flat.variables[target];
    let declared_shape = context
        .shapes
        .expression_shape(receiver, context.shapes.model_values())?;
    let actual_shape = context
        .call_prefix
        .iter()
        .copied()
        .chain(result_shape.iter().copied())
        .collect::<Vec<_>>();
    if declared_shape != actual_shape {
        return Err(ToDaeError::unsupported_flat(
            "multi-output equation",
            format!(
                "receiver `{target}` has shape {declared_shape:?}, but result {} has shape {actual_shape:?}",
                ordinal + 1
            ),
            span,
        ));
    }
    let result = &context.function.outputs[ordinal];
    if effective_variable_scalar_type(context.flat, variable)
        != effective_function_scalar_type(context.flat, result)
    {
        return Err(ToDaeError::unsupported_flat(
            "multi-output equation",
            format!(
                "receiver `{target}` does not have the scalar type of result {}",
                ordinal + 1
            ),
            span,
        ));
    }
    Ok(())
}

fn invalid_receiver(expression: &Expression, fallback: Span, detail: &str) -> ToDaeError {
    ToDaeError::unsupported_flat(
        "multi-output equation",
        format!("a receiving tuple slot {detail}"),
        expression_span(expression).unwrap_or(fallback),
    )
}
