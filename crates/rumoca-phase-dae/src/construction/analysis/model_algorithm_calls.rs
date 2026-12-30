//! Typed proof plans for whole-coordinate and whole-record receivers of
//! event-algorithm function calls.

use super::*;
use crate::construction::terminal_print::terminal_print_message;

pub(in crate::construction) enum ModelEventFunctionCallPlan {
    Assign(Vec<Option<ModelEventFunctionOutputPlan>>),
    Message(AlgorithmMessage),
    Invoke,
}

#[derive(Clone, Copy)]
pub(in crate::construction) enum AlgorithmMessage {
    TerminalPrint,
    Terminate,
}

impl AlgorithmMessage {
    /// The first operand of either call is evaluated at its statement,
    /// under the activation and reaching definitions of that statement.
    pub(super) fn classify(
        flat: &flat::Model,
        callee: &rumoca_core::Reference,
        arguments: &[Expression],
    ) -> Option<Self> {
        if arguments.len() == 1
            && callee.target_def_id().is_some()
            && callee.target_def_id() == flat.predefined_terminate_declaration
        {
            return Some(Self::Terminate);
        }
        terminal_print_message(flat, callee, arguments).map(|_| Self::TerminalPrint)
    }
}

impl ModelEventFunctionCallPlan {
    pub(in crate::construction) fn outputs(&self) -> &[Option<ModelEventFunctionOutputPlan>] {
        match self {
            Self::Assign(outputs) => outputs,
            Self::Message(_) | Self::Invoke => &[],
        }
    }

    /// Complete primitive-coordinate closure across retained result slots.
    /// Topology and construction consume the same record receiver projections.
    pub(in crate::construction) fn receiver_targets(&self) -> impl Iterator<Item = &VarName> {
        self.outputs()
            .iter()
            .flatten()
            .flat_map(ModelEventFunctionOutputPlan::receivers)
            .map(|(target, _)| target)
    }
}

#[derive(Clone)]
pub(in crate::construction) enum ModelEventFunctionOutputPlan {
    Coordinate(VarName),
    Record(Vec<ModelEventRecordFieldPlan>),
}

impl ModelEventFunctionOutputPlan {
    /// Every coordinate this receiver assigns, with the record-field
    /// projection that selects its value from the call result.
    pub(in crate::construction) fn receivers(&self) -> Vec<(&VarName, &[usize])> {
        match self {
            Self::Coordinate(target) => vec![(target, &[])],
            Self::Record(fields) => fields
                .iter()
                .map(|field| (&field.target, &*field.projection))
                .collect(),
        }
    }
}

#[derive(Clone)]
pub(in crate::construction) struct ModelEventRecordFieldPlan {
    pub(in crate::construction) target: VarName,
    pub(in crate::construction) projection: Box<[usize]>,
}

/// One receiver of a multi-output event call: a source component reference
/// (algorithm statements) or the resolved Flat name a `when` equation carries.
#[derive(Clone, Copy)]
enum EventCallReceiver<'a> {
    Reference(&'a rumoca_core::ComponentReference),
    Name(&'a VarName),
}

struct ModelEventCallContext<'flat> {
    flat: &'flat flat::Model,
    roles: &'flat HashMap<VarName, PlannedRole>,
    shapes: &'flat FunctionShapeAnalysis,
    records: ModelRecordIndex<'flat>,
}

pub(super) fn analyze_event_function_calls(
    flat: &flat::Model,
    statements: &[rumoca_core::Statement],
    roles: &HashMap<VarName, PlannedRole>,
    shapes: &FunctionShapeAnalysis,
    plans: &mut HashMap<Span, ModelEventFunctionCallPlan>,
) -> Result<(), ToDaeError> {
    let context = ModelEventCallContext {
        flat,
        roles,
        shapes,
        records: ModelRecordIndex::new(flat),
    };
    analyze_event_function_call_statements(&context, statements, plans)
}

/// A span records provenance, while receiver InstanceIds distinguish
/// component instances that replay the same declaration and source location.
#[derive(Hash, PartialEq, Eq)]
pub(in crate::construction) struct WhenFunctionCallKey {
    source: Span,
    receivers: Box<[InstanceId]>,
}

pub(in crate::construction) fn when_function_call_key(
    flat: &flat::Model,
    outputs: &[VarName],
    span: Span,
) -> Result<WhenFunctionCallKey, ToDaeError> {
    let receivers = outputs
        .iter()
        .map(|target| {
            flat.variables
                .get(target)
                .map(|variable| variable.instance_id)
                .or_else(|| {
                    flat.record_instances
                        .get(target)
                        .map(|record| record.instance_id)
                })
                .ok_or_else(|| {
                    ToDaeError::unsupported_flat(
                        "when function-call outputs",
                        "a receiver must retain its resolved instance identity",
                        span,
                    )
                })
        })
        .collect::<Result<Box<[_]>, _>>()?;
    Ok(WhenFunctionCallKey {
        source: span,
        receivers,
    })
}

/// Resolve the issued plan by source occurrence and receiver instances, never
/// by a record's rendered leaf names or source span alone.
pub(in crate::construction) fn when_function_call_plan<'a>(
    flat: &flat::Model,
    plans: &'a HashMap<WhenFunctionCallKey, ModelEventFunctionCallPlan>,
    outputs: &[VarName],
    span: Span,
) -> Result<&'a ModelEventFunctionCallPlan, ToDaeError> {
    let key = when_function_call_key(flat, outputs, span)?;
    plans.get(&key).ok_or_else(|| {
        ToDaeError::unsupported_flat(
            "when function-call receivers",
            "requires an issued exact receiver plan",
            span,
        )
    })
}

/// The checked owner of every MLS §8.3.5 `(a, b) = f(x)` inside a `when`
/// body, identified by its checked receivers and source provenance.
///
/// A when equation's receivers are proven exactly like an event algorithm's:
/// each is one whole discrete coordinate or record whose resolved type and
/// shape equal the function result's, and a call with more than one receiver
/// must be pure so its result projections may be evaluated independently.
pub(super) fn analyze_when_function_calls(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    shapes: &FunctionShapeAnalysis,
) -> Result<HashMap<WhenFunctionCallKey, ModelEventFunctionCallPlan>, ToDaeError> {
    let context = ModelEventCallContext {
        flat,
        roles,
        shapes,
        records: ModelRecordIndex::new(flat),
    };
    let mut plans = HashMap::new();
    for chain in &flat.when_chains {
        for branch in chain.branches() {
            analyze_when_function_call_equations(&context, &branch.equations, &mut plans)?;
        }
    }
    Ok(plans)
}

fn analyze_when_function_call_equations(
    context: &ModelEventCallContext<'_>,
    equations: &[flat::WhenEquation],
    plans: &mut HashMap<WhenFunctionCallKey, ModelEventFunctionCallPlan>,
) -> Result<(), ToDaeError> {
    for equation in equations {
        match equation {
            flat::WhenEquation::Invoke { function, span, .. } => {
                let (name, args) = function_shapes::when_call_parts(function, *span)?;
                if terminal_print_message(context.flat, name, args).is_none() {
                    analyze_event_function_call(context, name, args, &[], *span)?;
                }
            }
            flat::WhenEquation::FunctionCallOutputs {
                outputs,
                function,
                span,
                ..
            } => {
                let Expression::FunctionCall {
                    name,
                    args,
                    is_constructor: false,
                    ..
                } = function
                else {
                    return Err(ToDaeError::unsupported_flat(
                        "when function-call outputs",
                        "a tuple when equation must call one function",
                        *span,
                    ));
                };
                if outputs.is_empty() {
                    return Err(ToDaeError::unsupported_flat(
                        "when function-call outputs",
                        "a tuple when equation requires at least one receiver",
                        *span,
                    ));
                }
                let receivers = outputs
                    .iter()
                    .map(|output| Some(EventCallReceiver::Name(output)))
                    .collect::<Vec<_>>();
                let plan = analyze_event_function_call(context, name, args, &receivers, *span)?;
                let key = when_function_call_key(context.flat, outputs, *span)?;
                if plans.insert(key, plan).is_some() {
                    return Err(ToDaeError::unsupported_flat(
                        "when function-call outputs",
                        "event function calls require distinct semantic owners",
                        *span,
                    ));
                }
            }
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => {
                for (_, equations) in branches {
                    analyze_when_function_call_equations(context, equations, plans)?;
                }
                if let Some(equations) = else_branch {
                    analyze_when_function_call_equations(context, equations, plans)?;
                }
            }
            flat::WhenEquation::Assign { .. }
            | flat::WhenEquation::AssignElement { .. }
            | flat::WhenEquation::Reinit { .. }
            | flat::WhenEquation::Assert { .. }
            | flat::WhenEquation::Terminate { .. } => {}
        }
    }
    Ok(())
}

fn analyze_event_function_call_statements(
    context: &ModelEventCallContext<'_>,
    statements: &[rumoca_core::Statement],
    plans: &mut HashMap<Span, ModelEventFunctionCallPlan>,
) -> Result<(), ToDaeError> {
    for statement in statements {
        match statement {
            rumoca_core::Statement::Assignment { comp, value, span } => {
                let Expression::FunctionCall {
                    name,
                    args,
                    is_constructor: false,
                    ..
                } = value
                else {
                    continue;
                };
                let target = rumoca_core::component_ref_to_base_reference(comp)
                    .var_name()
                    .clone();
                if !context.flat.record_instances.contains_key(&target) {
                    continue;
                }
                let output = Some(EventCallReceiver::Reference(comp));
                let plan = analyze_event_function_call(
                    context,
                    name,
                    args,
                    std::slice::from_ref(&output),
                    *span,
                )?;
                insert_call_plan(plans, *span, plan)?;
            }
            rumoca_core::Statement::FunctionCall {
                comp,
                args,
                outputs,
                span,
            } => {
                let plan = if outputs.iter().all(Option::is_none)
                    && let Some(action) = AlgorithmMessage::classify(context.flat, comp, args)
                {
                    ModelEventFunctionCallPlan::Message(action)
                } else {
                    let outputs = outputs
                        .iter()
                        .map(|output| output.as_ref().map(EventCallReceiver::Reference))
                        .collect::<Vec<_>>();
                    analyze_event_function_call(context, comp, args, &outputs, *span)?
                };
                insert_call_plan(plans, *span, plan)?;
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                for block in cond_blocks {
                    analyze_event_function_call_statements(context, &block.stmts, plans)?;
                }
                if let Some(fallback) = else_block {
                    analyze_event_function_call_statements(context, fallback, plans)?;
                }
            }
            rumoca_core::Statement::When { blocks, .. } => {
                for block in blocks {
                    analyze_event_function_call_statements(context, &block.stmts, plans)?;
                }
            }
            rumoca_core::Statement::For { equations, .. } => {
                analyze_event_function_call_statements(context, equations, plans)?;
            }
            _ => {}
        }
    }
    Ok(())
}

fn insert_call_plan(
    plans: &mut HashMap<Span, ModelEventFunctionCallPlan>,
    span: Span,
    plan: ModelEventFunctionCallPlan,
) -> Result<(), ToDaeError> {
    if plans.insert(span, plan).is_some() {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "event function calls require distinct source owners",
            span,
        ));
    }
    Ok(())
}

fn analyze_event_function_call(
    context: &ModelEventCallContext<'_>,
    component: &rumoca_core::Reference,
    arguments: &[Expression],
    outputs: &[Option<EventCallReceiver<'_>>],
    span: Span,
) -> Result<ModelEventFunctionCallPlan, ToDaeError> {
    let call = context.shapes.call_certificate(
        component,
        arguments,
        context.shapes.model_values(),
        span,
    )?;
    let certificate = context
        .shapes
        .certificate(&call.specialization)
        .expect("a call-shape certificate names one function certificate");
    if outputs.len() > certificate.results.len() {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            format!(
                "function-call assignment receives {} results from `{}`, which declares {}",
                outputs.len(),
                component.as_str(),
                certificate.results.len()
            ),
            span,
        ));
    }
    if outputs.iter().all(Option::is_none) {
        return Ok(ModelEventFunctionCallPlan::Invoke);
    }
    let function = &context.flat.functions[&certificate.key.function];
    let mut output_plans = Vec::with_capacity(outputs.len());
    for (ordinal, output) in outputs.iter().enumerate() {
        let Some(output) = output else {
            output_plans.push(None);
            continue;
        };
        let result = &function.outputs[ordinal];
        let result_shape = certificate.results[ordinal].fixed().ok_or_else(|| {
            ToDaeError::unsupported_algorithm(
                "model",
                format!(
                    "function result {} requires a runtime tensor receiver",
                    ordinal + 1
                ),
                span,
            )
        })?;
        let shape = call
            .prefix
            .iter()
            .copied()
            .chain(result_shape.iter().copied())
            .collect::<Vec<_>>();
        output_plans.push(Some(analyze_event_function_output(
            context, *output, result, &shape, span,
        )?));
    }
    if output_plans
        .iter()
        .flatten()
        .map(|output| output.receivers().len())
        .sum::<usize>()
        > 1
        && !super::function_impurity::call_is_repeatable(context.flat, function, arguments)
    {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            format!(
                "MLS §11.2.1.1 evaluates `{}` once, but canonical DAE result projections may be evaluated independently; an impure function cannot preserve that contract",
                function.name
            ),
            span,
        ));
    }
    Ok(ModelEventFunctionCallPlan::Assign(output_plans))
}

fn analyze_event_function_output(
    context: &ModelEventCallContext<'_>,
    output: EventCallReceiver<'_>,
    result: &rumoca_core::FunctionParam,
    result_shape: &[u32],
    span: Span,
) -> Result<ModelEventFunctionOutputPlan, ToDaeError> {
    let (target, output_span) = match output {
        EventCallReceiver::Reference(output) => {
            if output.parts().iter().any(|part| !part.subs.is_empty()) {
                return Err(ToDaeError::unsupported_algorithm(
                    "model",
                    "a function-call receiver must be one whole coordinate or record",
                    output.span(),
                ));
            }
            (output.to_var_name(), output.span())
        }
        EventCallReceiver::Name(name) => (name.clone(), span),
    };
    if let Some(variable) = context.flat.variables.get(&target) {
        validate_event_coordinate_result(
            context.flat,
            variable,
            result,
            result_shape,
            context.roles,
            span,
        )?;
        return Ok(ModelEventFunctionOutputPlan::Coordinate(target));
    }
    let record = context.flat.record_instances.get(&target).ok_or_else(|| {
        ToDaeError::unsupported_algorithm(
            "model",
            format!("function-call receiver `{target}` has no exact Flat coordinate or record"),
            output_span,
        )
    })?;
    if let EventCallReceiver::Reference(output) = output
        && !same_unsubscripted_reference(output, &record.component_ref)
    {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            format!("function-call receiver `{target}` disagrees with its resolved Flat identity"),
            output_span,
        ));
    }
    let record_shape = concrete_shape(&record.dims, output_span)?;
    if result.type_class != Some(rumoca_core::ClassType::Record)
        || result.type_def_id != Some(record.type_def_id)
        || result_shape != record_shape
    {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            format!(
                "record receiver `{target}` does not match the function result's resolved type identity and shape"
            ),
            output_span,
        ));
    }
    let fields = context.records.record_fields(record, output_span)?;
    for field in &fields {
        if !matches!(
            context.roles.get(&field.target),
            Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
        ) {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                format!(
                    "record receiver leaf `{}` is not a discrete event coordinate",
                    field.target
                ),
                output_span,
            ));
        }
    }
    Ok(ModelEventFunctionOutputPlan::Record(fields))
}

fn validate_event_coordinate_result(
    flat: &flat::Model,
    variable: &flat::Variable,
    result: &rumoca_core::FunctionParam,
    result_shape: &[u32],
    roles: &HashMap<VarName, PlannedRole>,
    span: Span,
) -> Result<(), ToDaeError> {
    let shape = concrete_shape(&variable.dims, variable.source_span)?;
    let is_discrete = matches!(
        roles.get(&variable.name),
        Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
    );
    let same_type = effective_variable_scalar_type(flat, variable)
        == effective_function_scalar_type(flat, result);
    if is_discrete && same_type && shape == result_shape {
        return Ok(());
    }
    Err(ToDaeError::unsupported_algorithm(
        "model",
        format!(
            "function-call receiver `{}` is not an exact discrete result coordinate",
            variable.name
        ),
        span,
    ))
}

fn concrete_shape(dimensions: &[i64], span: Span) -> Result<Vec<u32>, ToDaeError> {
    dimensions
        .iter()
        .map(|extent| {
            u32::try_from(*extent).map_err(|_| {
                ToDaeError::unsupported_algorithm(
                    "model",
                    "function-call receiver has a non-concrete dimension",
                    span,
                )
            })
        })
        .collect()
}

fn same_unsubscripted_reference(
    left: &rumoca_core::ComponentReference,
    right: &rumoca_core::ComponentReference,
) -> bool {
    left.local() == right.local()
        && left.parts().len() == right.parts().len()
        && left.parts().iter().zip(right.parts()).all(|(left, right)| {
            left.subs.is_empty() && right.subs.is_empty() && left.def_id == right.def_id
        })
}

struct ModelRecordIndex<'flat> {
    flat: &'flat flat::Model,
    children: HashMap<InstanceId, Vec<InstanceId>>,
    variables: HashMap<InstanceId, &'flat flat::Variable>,
    records: HashMap<InstanceId, &'flat flat::RecordInstance>,
}

impl<'flat> ModelRecordIndex<'flat> {
    fn new(flat: &'flat flat::Model) -> Self {
        let mut children: HashMap<InstanceId, Vec<InstanceId>> = HashMap::new();
        for (instance, relation) in &flat.instance_relations {
            if let Some(owner) = relation.owner {
                children.entry(owner).or_default().push(*instance);
            }
        }
        Self {
            flat,
            children,
            variables: flat
                .variables
                .values()
                .map(|variable| (variable.instance_id, variable))
                .collect(),
            records: flat
                .record_instances
                .values()
                .map(|record| (record.instance_id, record))
                .collect(),
        }
    }

    fn record_fields(
        &self,
        record: &flat::RecordInstance,
        span: Span,
    ) -> Result<Vec<ModelEventRecordFieldPlan>, ToDaeError> {
        if !record.dims.is_empty() {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                "a record-array call receiver requires a compact record-family owner",
                span,
            ));
        }
        let class = self.unique_class_child(record.instance_id, span)?;
        let mut fields = Vec::new();
        self.collect_record_fields(
            record,
            class,
            Vec::new(),
            span,
            &mut HashSet::new(),
            &mut fields,
        )?;
        Ok(fields)
    }

    fn collect_record_fields(
        &self,
        record: &flat::RecordInstance,
        class: InstanceId,
        projection: Vec<usize>,
        span: Span,
        active: &mut HashSet<rumoca_core::DefId>,
        fields: &mut Vec<ModelEventRecordFieldPlan>,
    ) -> Result<(), ToDaeError> {
        if !active.insert(record.type_def_id) {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                format!(
                    "record receiver `{}` has a recursive field layout",
                    record.type_name
                ),
                span,
            ));
        }
        let layout = self
            .flat
            .record_types
            .get(&record.type_def_id)
            .ok_or_else(|| {
                ToDaeError::unsupported_algorithm(
                    "model",
                    format!(
                        "record receiver `{}` has no retained Flat field layout",
                        record.type_name
                    ),
                    span,
                )
            })?;
        for (ordinal, field) in layout.fields.iter().enumerate() {
            let child = self.unique_declared_child(class, field.def_id, span)?;
            let mut child_projection = projection.clone();
            child_projection.push(ordinal);
            self.collect_record_field(child, field, child_projection, span, active, fields)?;
        }
        active.remove(&record.type_def_id);
        Ok(())
    }

    fn collect_record_field(
        &self,
        child: InstanceId,
        field: &flat::RecordField,
        projection: Vec<usize>,
        span: Span,
        active: &mut HashSet<rumoca_core::DefId>,
        fields: &mut Vec<ModelEventRecordFieldPlan>,
    ) -> Result<(), ToDaeError> {
        match self.flat.instance_relations[&child].kind {
            flat::InstanceKind::Materialized => {
                fields.push(self.materialized_field(child, field, projection, span)?);
                Ok(())
            }
            flat::InstanceKind::Aggregate => {
                self.collect_nested_record(child, field, projection, span, active, fields)
            }
            flat::InstanceKind::Class => Err(ToDaeError::unsupported_algorithm(
                "model",
                "a record field relation cannot be an unowned class occurrence",
                span,
            )),
        }
    }

    fn materialized_field(
        &self,
        child: InstanceId,
        field: &flat::RecordField,
        projection: Vec<usize>,
        span: Span,
    ) -> Result<ModelEventRecordFieldPlan, ToDaeError> {
        let variable = self.variables.get(&child).ok_or_else(|| {
            ToDaeError::unsupported_algorithm(
                "model",
                "a materialized record field has no exact Flat variable",
                span,
            )
        })?;
        if variable.dims != field.dims {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                format!(
                    "record field `{}` disagrees with its retained Flat dimensions",
                    field.name
                ),
                span,
            ));
        }
        Ok(ModelEventRecordFieldPlan {
            target: variable.name.clone(),
            projection: projection.into_boxed_slice(),
        })
    }

    fn collect_nested_record(
        &self,
        child: InstanceId,
        field: &flat::RecordField,
        projection: Vec<usize>,
        span: Span,
        active: &mut HashSet<rumoca_core::DefId>,
        fields: &mut Vec<ModelEventRecordFieldPlan>,
    ) -> Result<(), ToDaeError> {
        let nested = self.records.get(&child).ok_or_else(|| {
            ToDaeError::unsupported_algorithm(
                "model",
                "an aggregate record field has no exact Flat record instance",
                span,
            )
        })?;
        if !nested.dims.is_empty() || nested.dims != field.dims {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                "nested record-array receivers require a compact record-family owner",
                span,
            ));
        }
        let nested_class = self.unique_class_child(nested.instance_id, span)?;
        self.collect_record_fields(nested, nested_class, projection, span, active, fields)
    }

    fn unique_declared_child(
        &self,
        owner: InstanceId,
        declaration: rumoca_core::DefId,
        span: Span,
    ) -> Result<InstanceId, ToDaeError> {
        let matches = self
            .children
            .get(&owner)
            .into_iter()
            .flatten()
            .copied()
            .filter(|child| self.flat.instance_relations[child].declaration == Some(declaration))
            .collect::<Vec<_>>();
        let [child] = matches.as_slice() else {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                format!(
                    "record field declaration {} has {} concrete Flat occurrences",
                    declaration.index(),
                    matches.len()
                ),
                span,
            ));
        };
        Ok(*child)
    }

    fn unique_class_child(&self, owner: InstanceId, span: Span) -> Result<InstanceId, ToDaeError> {
        let matches = self
            .children
            .get(&owner)
            .into_iter()
            .flatten()
            .copied()
            .filter(|child| self.flat.instance_relations[child].kind == flat::InstanceKind::Class)
            .collect::<Vec<_>>();
        let [child] = matches.as_slice() else {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                format!(
                    "record component occurrence {} has {} exact Flat class bodies",
                    owner.index(),
                    matches.len()
                ),
                span,
            ));
        };
        Ok(*child)
    }
}
