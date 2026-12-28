use super::function_shapes::{FunctionCallShapeCertificate, FunctionValueShape};
use super::*;

/// A shared call lowered once: its entry, owner clock, and whether it is
/// lowered in an attribute scope.
pub(super) type CallResultKey<'dae> = (rumoca_core::CallResultId, Option<dae::ClockId<'dae>>, bool);

pub(super) struct FunctionRegistry<'shape, 'dae> {
    pub(super) flat: &'shape flat::Model,
    pub(super) shapes: &'shape FunctionShapeAnalysis,
    pub(super) ids: &'shape HashMap<FunctionSpecializationKey, dae::FunctionId<'dae>>,
    pub(super) comprehension_plans: &'shape ComprehensionPlans,
    pub(super) record_array_fields: &'shape RecordArrayFieldPlans,
    pub(super) constants: &'shape EvalContext,
    pub(super) delay_plans: &'shape HashMap<Span, DelayPlan>,
    pub(super) history_operators: &'shape HistoryOperatorPlans,
    pub(super) coordinate_instances: &'shape HashMap<rumoca_core::InstanceId, Coordinate<'dae>>,
    /// MLS §8.5 event owners proven for the model equation expressions this
    /// registry lowers. Function bodies never occupy those spans, so the same
    /// registry serves both without leaking model events into functions.
    pub(super) expression_events: &'shape ExpressionEventPlans,
    pub(super) sample_alias_schedules: &'shape HashMap<VarName, PeriodicClockSchedule>,
    pub(super) clocked_coordinate_owners: &'shape HashMap<InstanceId, ClockPlan>,
    pub(super) clocks: &'shape LoweredClocks<'dae>,
    /// Each shared call of the model, lowered once per owner clock and
    /// attribute scope (see
    /// [`super::expression::lower_call_result`]).
    pub(super) call_results: std::cell::RefCell<HashMap<CallResultKey<'dae>, dae::ExprId<'dae>>>,
}

impl<'dae> FunctionRegistry<'_, 'dae> {
    pub(super) fn select(
        &self,
        name: &rumoca_core::Reference,
        arguments: &[Expression],
        values: &ShapeEnvironment,
        span: Span,
    ) -> Result<dae::FunctionId<'dae>, dae::DaeConstructionError> {
        Ok(self.select_with_key(name, arguments, values, span)?.1)
    }

    pub(super) fn select_with_key(
        &self,
        name: &rumoca_core::Reference,
        arguments: &[Expression],
        values: &ShapeEnvironment,
        span: Span,
    ) -> Result<(FunctionSpecializationKey, dae::FunctionId<'dae>), dae::DaeConstructionError> {
        let key = self
            .shapes
            .call_key(name, arguments, values, span)
            .map_err(
                |_| dae::DaeConstructionError::MissingFunctionCallCertificate {
                    function: name.var_name().clone(),
                    span,
                },
            )?;
        let id = self.ids[&key];
        Ok((key, id))
    }

    pub(super) fn select_with_call_certificate(
        &self,
        name: &rumoca_core::Reference,
        arguments: &[Expression],
        values: &ShapeEnvironment,
        span: Span,
    ) -> Result<(&FunctionCallShapeCertificate, dae::FunctionId<'dae>), dae::DaeConstructionError>
    {
        let call = self
            .shapes
            .call_certificate(name, arguments, values, span)
            .map_err(
                |_| dae::DaeConstructionError::MissingFunctionCallCertificate {
                    function: name.var_name().clone(),
                    span,
                },
            )?;
        let id = self.ids[&call.specialization];
        Ok((call, id))
    }

    pub(super) fn primitive_parameter_scalar(
        &self,
        key: &FunctionSpecializationKey,
        ordinal: usize,
    ) -> dae::ScalarType {
        let parameter = &self.flat.functions[&key.function].inputs[ordinal];
        effective_function_scalar_type(self.flat, parameter)
            .expect("record lowering leaves primitive function parameters")
    }
}

pub(super) fn construct_functions<'dae>(
    flat: &flat::Model,
    shapes: &FunctionShapeAnalysis,
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    registry: FunctionRegistryInput<'_, 'dae>,
    plans: &HashMap<FunctionSpecializationKey, FunctionPlan>,
) -> Result<HashMap<FunctionSpecializationKey, dae::FunctionId<'dae>>, dae::DaeConstructionError> {
    let mut ids = HashMap::with_capacity(shapes.certificates().len());
    for component in shapes.construction_components() {
        if component.recursive {
            construct_recursive_component(
                construction,
                coordinates,
                shapes,
                &mut ids,
                registry,
                plans,
                &component.members,
            )?;
        } else {
            let specialization = component.members[0];
            let signature = function_signature(construction, flat, shapes, specialization)?;
            let (function, ()) =
                construction.function(signature, |construction, reservation| {
                    define_function(
                        construction,
                        coordinates,
                        FunctionRegistry::new(registry, shapes, &ids),
                        reservation,
                        specialization,
                        plans,
                    )
                })?;
            ids.insert(shapes.certificates()[specialization].key.clone(), function);
        }
    }
    construct_derivatives(construction, shapes, &ids)?;
    super::native_tables::link_lookup_derivatives(flat, shapes, plans, &ids, construction)?;
    Ok(ids)
}

fn construct_derivatives<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    shapes: &FunctionShapeAnalysis,
    functions: &HashMap<FunctionSpecializationKey, dae::FunctionId<'dae>>,
) -> Result<(), dae::DaeConstructionError> {
    let mut links = Vec::new();
    for derivative in shapes.derivatives() {
        let source = functions[&shapes.certificates()[derivative.source].key];
        let target = functions[&shapes.certificates()[derivative.target].key];
        let at = dae::DaeProvenance::source(derivative.span)?;
        let link = construction.functions(|functions| match derivative.previous {
            Some(previous) => functions.next_derivative(
                source,
                links[previous],
                target,
                derivative.inputs.iter().copied(),
                derivative.priority,
                at,
            ),
            None => functions.first_derivative(
                source,
                target,
                derivative.inputs.iter().copied(),
                derivative.priority,
                at,
            ),
        })?;
        links.push(link);
    }
    Ok(())
}

#[derive(Clone, Copy)]
pub(super) struct FunctionRegistryInput<'shape, 'dae> {
    pub(super) flat: &'shape flat::Model,
    pub(super) comprehension_plans: &'shape ComprehensionPlans,
    pub(super) record_array_fields: &'shape RecordArrayFieldPlans,
    pub(super) constants: &'shape EvalContext,
    pub(super) delay_plans: &'shape HashMap<Span, DelayPlan>,
    pub(super) history_operators: &'shape HistoryOperatorPlans,
    pub(super) coordinate_instances: &'shape HashMap<rumoca_core::InstanceId, Coordinate<'dae>>,
    pub(super) expression_events: &'shape ExpressionEventPlans,
    pub(super) sample_alias_schedules: &'shape HashMap<VarName, PeriodicClockSchedule>,
    pub(super) clocked_coordinate_owners: &'shape HashMap<InstanceId, ClockPlan>,
    pub(super) clocks: &'shape LoweredClocks<'dae>,
}

impl<'shape, 'dae> FunctionRegistry<'shape, 'dae> {
    fn new(
        input: FunctionRegistryInput<'shape, 'dae>,
        shapes: &'shape FunctionShapeAnalysis,
        ids: &'shape HashMap<FunctionSpecializationKey, dae::FunctionId<'dae>>,
    ) -> Self {
        Self {
            flat: input.flat,
            shapes,
            ids,
            comprehension_plans: input.comprehension_plans,
            record_array_fields: input.record_array_fields,
            constants: input.constants,
            delay_plans: input.delay_plans,
            history_operators: input.history_operators,
            coordinate_instances: input.coordinate_instances,
            expression_events: input.expression_events,
            sample_alias_schedules: input.sample_alias_schedules,
            clocked_coordinate_owners: input.clocked_coordinate_owners,
            clocks: input.clocks,
            call_results: std::cell::RefCell::default(),
        }
    }
}

fn construct_recursive_component<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    coordinates: &HashMap<VarName, Coordinate<'dae>>,
    shapes: &FunctionShapeAnalysis,
    ids: &mut HashMap<FunctionSpecializationKey, dae::FunctionId<'dae>>,
    registry: FunctionRegistryInput<'_, 'dae>,
    plans: &HashMap<FunctionSpecializationKey, FunctionPlan>,
    specializations: &[usize],
) -> Result<(), dae::DaeConstructionError> {
    let mut signatures = specializations
        .iter()
        .map(|&specialization| {
            function_signature(construction, registry.flat, shapes, specialization)
        })
        .collect::<Result<Vec<_>, _>>()?
        .into_iter();
    let first = signatures
        .next()
        .expect("recursive components are constructor-proven nonempty");
    construction.recursive_functions(first, signatures, |construction, reservations| {
        for (&specialization, reservation) in specializations.iter().zip(&reservations) {
            ids.insert(
                shapes.certificates()[specialization].key.clone(),
                reservation.function(),
            );
        }
        for (&specialization, reservation) in specializations.iter().zip(reservations) {
            define_function(
                construction,
                coordinates,
                FunctionRegistry::new(registry, shapes, ids),
                reservation,
                specialization,
                plans,
            )?;
        }
        Ok(())
    })?;
    Ok(())
}

fn function_signature<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    flat: &flat::Model,
    shapes: &FunctionShapeAnalysis,
    specialization: usize,
) -> Result<dae::FunctionSignature<'dae>, dae::DaeConstructionError> {
    let certificate = &shapes.certificates()[specialization];
    let function = &flat.functions[&certificate.key.function];
    let declaration = dae::DaeProvenance::source(function.span)?;
    let mut values = |parameters: &[rumoca_core::FunctionParam], shapes: &[FunctionValueShape]| {
        parameters
            .iter()
            .zip(shapes)
            .map(|(parameter, shape)| match shape {
                FunctionValueShape::Fixed(shape) => function_value_type(
                    construction,
                    flat,
                    parameter,
                    shape,
                    &mut HashSet::new(),
                    Some((&certificate.values, &parameter.name)),
                ),
                FunctionValueShape::Runtime(axes) => {
                    runtime_function_value_type(construction, flat, parameter, axes)
                }
            })
            .collect::<Result<Vec<_>, _>>()
    };
    let parameters = values(&function.inputs, &certificate.parameters)?;
    let results = values(&function.outputs, &certificate.results)?;
    Ok(
        dae::FunctionSignature::new(function.name.clone(), parameters, results, declaration)
            .with_inline(function.inline)
            .with_absent_parameters(shapes.absent_fields().absent_parameters(&function.name)),
    )
}

pub(super) fn function_value_type<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    flat: &flat::Model,
    value: &rumoca_core::FunctionParam,
    dimensions: &ValueShape,
    active_records: &mut HashSet<rumoca_core::DefId>,
    proven: Option<(&ShapeEnvironment, &str)>,
) -> Result<dae::ValueTypeId<'dae>, dae::DaeConstructionError> {
    let provenance = dae::DaeProvenance::source(value.span)?;
    if let Some(axes) = proven.and_then(|(values, path)| values.runtime_axes(&VarName::new(path))) {
        return runtime_function_value_type(construction, flat, value, axes);
    }
    if let Some(scalar) = effective_function_scalar_type(flat, value) {
        return construction.types(|types| {
            types.derived(
                dae::ValueType::array(scalar, dimensions.clone()),
                provenance,
            )
        });
    }
    if let Some(type_def_id) = value.type_def_id
        && super::native_tables::native_table_family(flat, type_def_id).is_some()
    {
        // MLS §12.9.7: an opaque native table handle is modeled as an integer
        // table id (never a Real, so derivative specialization seeds no tangent
        // for it, matching the derivative classification in function_shapes).
        return construction.types(|types| {
            types.derived(
                dae::ValueType::array(dae::ScalarType::Integer, dimensions.clone()),
                provenance,
            )
        });
    }
    let type_def_id = value
        .type_def_id
        .expect("function analysis requires resolved record type identity");
    assert!(
        active_records.insert(type_def_id),
        "function analysis rejects recursive value records"
    );
    let constructor = rumoca_core::resolve_record_constructor(
        flat.functions.values(),
        &value.type_name,
        type_def_id,
    )
    .expect("function analysis requires resolved record constructor metadata");
    let mut fields = Vec::with_capacity(constructor.inputs.len());
    for field in &constructor.inputs {
        // A field sized by a sibling (`Real a[nc]`) declares no extent of its
        // own; the certificate proves it at the value's joined field path.
        let path = proven.map(|(values, path)| (values, format!("{path}.{}", field.name)));
        if let Some(axes) = path
            .as_ref()
            .and_then(|(values, path)| values.runtime_axes(&VarName::new(path)))
        {
            let value_type = runtime_function_value_type(construction, flat, field, axes)?;
            fields.push((VarName::new(&field.name), value_type));
            continue;
        }
        let shape = path
            .as_ref()
            .and_then(|(values, path)| values.get(&VarName::new(path)))
            .and_then(|full| full.get(dimensions.len()..))
            .map(<[u32]>::to_vec)
            .unwrap_or_else(|| {
                field
                    .dimensions()
                    .iter()
                    .map(|extent| {
                        u32::try_from(*extent).expect("function shape analysis proves extents")
                    })
                    .collect()
            });
        let value_type = function_value_type(
            construction,
            flat,
            field,
            &shape,
            active_records,
            path.as_ref().map(|(values, path)| (*values, path.as_str())),
        )?;
        fields.push((VarName::new(&field.name), value_type));
    }
    active_records.remove(&type_def_id);
    let record_name = flat
        .record_types
        .get(&type_def_id)
        .map(|record| VarName::new(&record.name))
        .expect("Flat construction retains every reachable constructor layout");
    construction
        .types(|types| types.record_array(record_name, fields, dimensions.clone(), provenance))
}

pub(super) fn runtime_function_value_type<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    flat: &flat::Model,
    value: &rumoca_core::FunctionParam,
    axes: &[rumoca_core::ExtentConstraint],
) -> Result<dae::ValueTypeId<'dae>, dae::DaeConstructionError> {
    let provenance = dae::DaeProvenance::source(value.span)?;
    let value_type = effective_function_scalar_type(flat, value)
        .and_then(|scalar| dae::ValueType::runtime_tensor(scalar, axes))
        .ok_or(dae::DaeConstructionError::ShapeMismatch { span: value.span })?;
    construction.types(|types| types.derived(value_type, provenance))
}

fn function_local_type<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    flat: &flat::Model,
    local: &rumoca_core::FunctionParam,
    values: &ShapeEnvironment,
) -> Result<dae::ValueTypeId<'dae>, dae::DaeConstructionError> {
    let name = VarName::new(&local.name);
    if let Some(axes) = values.runtime_axes(&name) {
        return runtime_function_value_type(construction, flat, local, axes);
    }
    let shape = values
        .get(&name)
        .ok_or(dae::DaeConstructionError::ShapeMismatch { span: local.span })?;
    function_value_type(
        construction,
        flat,
        local,
        shape,
        &mut HashSet::new(),
        Some((values, &local.name)),
    )
}

fn define_function<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    global_coordinates: &HashMap<VarName, Coordinate<'dae>>,
    functions: FunctionRegistry<'_, 'dae>,
    reservation: dae::FunctionReservation<'_, 'dae>,
    specialization: usize,
    plans: &HashMap<FunctionSpecializationKey, FunctionPlan>,
) -> Result<(), dae::DaeConstructionError> {
    let certificate = &functions.shapes.certificates()[specialization];
    let function = &functions.flat.functions[&certificate.key.function];
    let plan = &plans[&certificate.key];
    let mut coordinates =
        register_function_inputs(construction, global_coordinates, &reservation, function)?;
    let mut mutable_values = Vec::with_capacity(function.outputs.len() + function.locals.len());
    for (ordinal, output) in function.outputs.iter().enumerate() {
        let provenance = dae::DaeProvenance::source(output.span)?;
        let value = construction.functions(|functions| {
            functions.output(
                &reservation,
                VarName::new(&output.name),
                ordinal,
                provenance,
            )
        })?;
        coordinates.insert(VarName::new(&output.name), Coordinate::FunctionValue(value));
        mutable_values.push((value, output));
    }
    for local in &function.locals {
        let provenance = dae::DaeProvenance::source(local.span)?;
        let value_type =
            function_local_type(construction, functions.flat, local, &certificate.values)?;
        let value = construction.functions(|functions| {
            functions.local(
                &reservation,
                VarName::new(&local.name),
                value_type,
                provenance,
            )
        })?;
        coordinates.insert(VarName::new(&local.name), Coordinate::FunctionValue(value));
        mutable_values.push((value, local));
    }
    register_generated_boolean_values(construction, &reservation, plan, &mut coordinates)?;
    register_record_staging_fields(
        construction,
        &functions,
        &reservation,
        function,
        plan,
        &mut coordinates,
    )?;
    if let FunctionPlan::External(external) = plan {
        return define_external_function(
            construction,
            &coordinates,
            &functions,
            &certificate.values,
            reservation,
            function,
            external,
        );
    }
    let provenance = dae::DaeProvenance::source(function.span)?;
    let mut body = construction.functions(|functions| functions.begin(reservation, provenance))?;
    assign_declaration_defaults(
        construction,
        (&coordinates, &functions, &certificate.values),
        &mut body,
        mutable_values,
        (function, &certificate.runtime_formal_extents),
    )?;
    if let FunctionPlan::NativeLapack(native) = plan {
        lower_native_lapack(construction, &coordinates, &mut body, native, provenance)?;
        construction.functions(|owner| owner.define(body, provenance))?;
        return Ok(());
    }
    let mut plan_shapes = Arc::clone(&certificate.values);
    for (name, _) in generated_boolean_values(plan) {
        Arc::make_mut(&mut plan_shapes).insert(name.clone(), Vec::new());
    }
    let binders = HashMap::new();
    let symbols = FunctionSymbols {
        coordinates: &coordinates,
        functions: &functions,
        shapes: &plan_shapes,
        binders: &binders,
        domain: None,
    };
    body = lower_function_plan(construction, symbols, body, function, plan)?;
    construction.functions(|owner| owner.define(body, provenance))?;
    Ok(())
}

fn register_function_inputs<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    globals: &HashMap<VarName, Coordinate<'dae>>,
    reservation: &dae::FunctionReservation<'_, 'dae>,
    function: &rumoca_core::Function,
) -> Result<HashMap<VarName, Coordinate<'dae>>, dae::DaeConstructionError> {
    let mut coordinates = globals.clone();
    for (ordinal, parameter) in function.inputs.iter().enumerate() {
        let provenance = dae::DaeProvenance::source(parameter.span)?;
        let parameter_id = construction.functions(|owner| {
            owner.parameter(
                reservation,
                VarName::new(&parameter.name),
                ordinal,
                provenance,
            )
        })?;
        coordinates.insert(
            VarName::new(&parameter.name),
            Coordinate::FunctionParameter(parameter_id),
        );
    }
    Ok(coordinates)
}

fn register_generated_boolean_values<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    reservation: &dae::FunctionReservation<'_, 'dae>,
    plan: &FunctionPlan,
    coordinates: &mut HashMap<VarName, Coordinate<'dae>>,
) -> Result<(), dae::DaeConstructionError> {
    let mut registered = HashSet::new();
    for (name, span) in generated_boolean_values(plan) {
        if !registered.insert(name.clone()) {
            continue;
        }
        let provenance = dae::DaeProvenance::source(*span)?;
        let value_type = construction.types(|types| {
            types.derived(dae::ValueType::scalar(dae::ScalarType::Boolean), provenance)
        })?;
        let value = construction.functions(|functions| {
            functions.local(reservation, name.clone(), value_type, provenance)
        })?;
        coordinates.insert(name.clone(), Coordinate::FunctionValue(value));
    }
    Ok(())
}

fn generated_boolean_values(plan: &FunctionPlan) -> &[(VarName, Span)] {
    match plan {
        FunctionPlan::Statements {
            generated_booleans, ..
        } => generated_booleans,
        _ => &[],
    }
}

fn register_record_staging_fields<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    functions: &FunctionRegistry<'_, 'dae>,
    reservation: &dae::FunctionReservation<'_, 'dae>,
    function: &rumoca_core::Function,
    plan: &FunctionPlan,
    coordinates: &mut HashMap<VarName, Coordinate<'dae>>,
) -> Result<(), dae::DaeConstructionError> {
    for (target, field) in record_staging_fields(plan) {
        let declaration = function
            .outputs
            .iter()
            .chain(&function.locals)
            .find(|value| value.name == target.as_str())
            .expect("record staging target resolves its declaration");
        let constructor = rumoca_core::resolve_record_constructor(
            functions.flat.functions.values(),
            &declaration.type_name,
            declaration
                .type_def_id
                .expect("record staging target has exact type identity"),
        )
        .expect("record staging target has a constructor layout");
        let field_declaration = constructor
            .inputs
            .iter()
            .find(|candidate| candidate.name == field.as_str())
            .expect("record staging field belongs to the constructor");
        let shape = field_declaration
            .dimensions()
            .iter()
            .map(|extent| u32::try_from(*extent).expect("analysis proves field extents"))
            .collect::<Vec<_>>();
        let value_type = function_value_type(
            construction,
            functions.flat,
            field_declaration,
            &shape,
            &mut HashSet::new(),
            None,
        )?;
        let staging_name = function_record_field_name(&target, &field);
        let provenance = dae::DaeProvenance::source(field_declaration.span)?;
        let value = construction.functions(|owner| {
            owner.local(reservation, staging_name.clone(), value_type, provenance)
        })?;
        coordinates.insert(staging_name, Coordinate::FunctionValue(value));
    }
    Ok(())
}

fn record_staging_fields(plan: &FunctionPlan) -> Vec<(VarName, VarName)> {
    let mut fields = Vec::new();
    match plan {
        FunctionPlan::Statements { statements, .. } => {
            collect_record_staging_fields(statements, &mut fields)
        }
        FunctionPlan::GuardedReturn { branches, tail, .. } => {
            for branch in branches {
                collect_record_staging_fields(branch, &mut fields);
            }
            collect_record_staging_fields(tail, &mut fields);
        }
        FunctionPlan::IntegerReduction { initial, .. } => {
            collect_record_staging_fields(initial, &mut fields)
        }
        FunctionPlan::External(_) | FunctionPlan::NativeLapack(_) => {}
    }
    fields.sort();
    fields.dedup();
    fields
}

fn collect_record_staging_fields(
    plans: &[FunctionStatementPlan],
    fields: &mut Vec<(VarName, VarName)>,
) {
    for plan in plans {
        match plan {
            FunctionStatementPlan::RecordFieldAssembly(assembly) => {
                fields.push((assembly.target.clone(), assembly.field.name.clone()));
            }
            FunctionStatementPlan::For { statements, .. }
            | FunctionStatementPlan::ProvenBranch { statements, .. } => {
                collect_record_staging_fields(statements, fields)
            }
            FunctionStatementPlan::If {
                branches, fallback, ..
            } => {
                for branch in branches {
                    collect_record_staging_fields(branch, fields);
                }
                if let Some(fallback) = fallback {
                    collect_record_staging_fields(fallback, fields);
                }
            }
            _ => {}
        }
    }
}

fn lower_function_plan<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    symbols: FunctionSymbols<'_, 'dae>,
    body: dae::FunctionBody<'dae>,
    function: &rumoca_core::Function,
    plan: &FunctionPlan,
) -> Result<dae::FunctionBody<'dae>, dae::DaeConstructionError> {
    match plan {
        FunctionPlan::External(_) => unreachable!("external bodies define through their interface"),
        FunctionPlan::NativeLapack(_) => {
            unreachable!("a native LAPACK driver defines its body directly")
        }
        FunctionPlan::Statements {
            source,
            statements,
            entry_seeds,
            definedness,
            ..
        } => {
            let body = lower_named_function_seeds(
                construction,
                symbols,
                body,
                entry_seeds,
                function.span,
            )?;
            let body = lower_function_sequence_seeds(
                construction,
                symbols,
                body,
                statements,
                function.span,
            )?;
            let mut top_level = TopLevelDefinedness {
                plan: definedness,
                span: function.span,
            };
            let mut body = lower_function_statements(
                construction,
                symbols,
                body,
                source,
                statements,
                Some(&mut top_level),
            )?;
            require_function_values(
                construction,
                symbols,
                &mut body,
                &definedness.returned,
                function.span,
            )?;
            Ok(body)
        }
        FunctionPlan::GuardedReturn {
            branches,
            tail,
            targets,
        } => lower_guarded_function_return(
            construction,
            symbols,
            body,
            function,
            branches,
            tail,
            targets,
        ),
        FunctionPlan::IntegerReduction {
            initial,
            result,
            reduction,
        } => lower_integer_reduction(
            construction,
            symbols,
            body,
            function,
            initial,
            result,
            reduction,
        ),
    }
}

/// MLS §12.4.4: the declaration equations of outputs and protected locals
/// define their values before the algorithm runs.
fn assign_declaration_defaults<'dae>(
    construction: &mut dae::DaeConstruction<'dae>,
    (coordinates, functions, shapes): (
        &HashMap<VarName, Coordinate<'dae>>,
        &FunctionRegistry<'_, 'dae>,
        &ShapeEnvironment,
    ),
    body: &mut dae::FunctionBody<'dae>,
    mutable_values: Vec<(dae::FunctionValueId<'dae>, &rumoca_core::FunctionParam)>,
    (function, checks): (
        &rumoca_core::Function,
        &[super::function_shapes::RuntimeFormalExtent],
    ),
) -> Result<(), dae::DaeConstructionError> {
    super::function_formal_extents::lower_runtime_formal_extents(
        construction,
        (coordinates, functions, shapes),
        body,
        function,
        checks,
    )?;
    for (value, declaration) in mutable_values {
        let Some(default) = &declaration.default else {
            continue;
        };
        let expression =
            lower_function_expression(construction, coordinates, functions, shapes, body, default)?;
        let assignment = dae::DaeProvenance::source(declaration.span)?;
        construction
            .functions(|functions| functions.assign(body, value, expression, assignment))?;
    }
    Ok(())
}
