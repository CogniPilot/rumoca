//! Construct one owner graph before exposing any projection: acyclic except
//! for SOLVE-C62 recursive owner groups.

mod matrix;

use super::*;

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(super) struct CallBodyKey<'dae> {
    function: dae::FunctionId<'dae>,
    arithmetic: solve::SolveArithmeticProfile,
}

pub(super) fn register_call<'dae>(
    table: &mut solve::SolvePureCallTableBuilder,
    view: dae::DaeView<'dae>,
    call: dae::ExprId<'dae>,
    identity: Option<solve::SolvePureCallIdentity>,
    arithmetic: solve::SolveArithmeticProfile,
    identities: &mut CallRegistration<'dae>,
    active: &mut Vec<dae::FunctionId<'dae>>,
) -> Result<RegisteredCall<'dae>, CallLoweringError> {
    let node = view
        .expression(call)
        .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
    let dae::ExpressionOperation::Call {
        function, owner, ..
    } = node.operation()
    else {
        return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
            provenance: node.provenance().span(),
        }
        .into());
    };
    if let Some(registered) = identities.calls.get(&owner) {
        return Ok(registered.clone());
    }
    // SOLVE-C51 admits finite owners, independently of runtime arguments: an
    // owner under construction is re-entered only through a SOLVE-C62 group,
    // whose members are issued before this point.
    if active.contains(&function) {
        return Err(solve::SolveProgramConstructionError::RecursiveCall {
            provenance: node.provenance().span(),
        }
        .into());
    }
    recursive_groups::register_group_of(table, view, function, arithmetic, identities, active)?;
    if let Some(registered) = identities.calls.get(&owner) {
        return Ok(registered.clone());
    }
    let identity = match identity {
        Some(identity) => identity,
        None => identities.issue(node.provenance().span())?,
    };
    let owner_node = view
        .expression(owner)
        .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
    let dae::ExpressionOperation::Call { function, .. } = owner_node.operation() else {
        return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
            provenance: owner_node.provenance().span(),
        }
        .into());
    };
    let key = CallBodyKey {
        function,
        arithmetic,
    };
    let provenance = owner_node.provenance().span();
    let registered =
        register_checked_body(table, view, key, identity, provenance, identities, active)?;
    identities.calls.insert(owner, registered.clone());
    Ok(registered)
}

fn register_checked_body<'dae>(
    table: &mut solve::SolvePureCallTableBuilder,
    view: dae::DaeView<'dae>,
    key: CallBodyKey<'dae>,
    identity: solve::SolvePureCallIdentity,
    provenance: rumoca_core::Span,
    identities: &mut CallRegistration<'dae>,
    active: &mut Vec<dae::FunctionId<'dae>>,
) -> Result<RegisteredCall<'dae>, CallLoweringError> {
    // One checked DAE specialization determines the interface, nested calls
    // and typed body in this arithmetic profile.
    if let Some(first) = identities.checked_bodies.get(&key) {
        let site = table.add_invocation_of(&first.site, identity, provenance)?;
        let mut callee = first.callee.clone();
        callee.owner = site.owner();
        return Ok(RegisteredCall { callee, site });
    }
    let function = key.function;
    active.push(function);
    let result = register_call_body(table, view, key, identity, provenance, identities, active);
    active.pop();
    if let Ok(registered) = &result {
        identities.checked_bodies.insert(key, registered.clone());
    }
    result
}

fn register_call_body<'dae>(
    table: &mut solve::SolvePureCallTableBuilder,
    view: dae::DaeView<'dae>,
    key: CallBodyKey<'dae>,
    identity: solve::SolvePureCallIdentity,
    provenance: rumoca_core::Span,
    identities: &mut CallRegistration<'dae>,
    active: &mut Vec<dae::FunctionId<'dae>>,
) -> Result<RegisteredCall<'dae>, CallLoweringError> {
    let CallBodyKey {
        function: function_id,
        arithmetic,
    } = key;
    let function = view
        .function(function_id)
        .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
    if let Some(external) = function.external() {
        // SPEC_0040 DAE-C30: only a proven native body gives a foreign body
        // an executable meaning; every other external interface is refused.
        let binding = external.native_body().ok_or_else(|| {
            CallLoweringError::unsupported_external(function.name(), external, provenance)
        })?;
        return native::register_native_call(
            table, view, function, binding, identity, arithmetic, provenance,
        )
        .map_err(CallLoweringError::from);
    }
    let facts = FunctionFacts::of(view, function_id, arithmetic, identities)?;
    let (assertions, nested_call_ids) = (&facts.assertions.assertions, &facts.nested_calls);
    let mut callees = HashMap::new();
    for nested_call in nested_call_ids.iter().copied() {
        let registered = register_call(
            table,
            view,
            nested_call,
            None,
            arithmetic,
            identities,
            active,
        )?;
        callees.insert(nested_call, registered.callee);
    }
    let interface = &facts.interface;
    let carried = std::sync::Arc::new(carried_states::CarriedStates::lower(
        view, function, interface, arithmetic,
    )?);
    let refused = assertions::refused_message_values(view, assertions, &callees);
    let kept_calls = if refused.is_empty() {
        nested_call_ids.clone()
    } else {
        assertions::nested_calls_outside(view, function, assertions, &refused)
    };
    let layout = assertion_layout(
        view,
        (assertions, &refused),
        &kept_calls,
        &callees,
        carried.value_leaf_count(),
        arithmetic,
    )?;
    let scalar_storable =
        facts.body_scalar_storable && callees.values().all(|callee| callee.scalar_storable);
    let selected_calls = zero_products::register_selections(
        table,
        view,
        assertions::statement_roots(function.statements(), &|_, _| false),
        identities,
    )?;
    let body = OwnerBody {
        function,
        interface,
        selected_calls,
        callees: callees.into(),
        inventory: &facts.assertions,
        layout,
        carried,
    };
    let owner = body.register(view, table, identity, provenance)?;
    let site = table
        .call_site(owner)
        .ok_or(solve::SolveProgramConstructionError::UnknownCallOwner { provenance })?;
    Ok(RegisteredCall {
        callee: body.callee(view, owner, scalar_storable),
        site,
    })
}

/// What a Modelica function body fixes for every owner issued from it: its
/// assertions, the owners its body calls, and its typed interface. A function
/// called from many sites is read once, not once per owner.
pub(super) struct FunctionFacts<'dae> {
    pub(super) assertions: assertions::FunctionAssertionInventory<'dae>,
    pub(super) nested_calls: Vec<dae::ExprId<'dae>>,
    /// The function each nested call names, in the order of `nested_calls`.
    pub(super) callees: std::rc::Rc<[dae::FunctionId<'dae>]>,
    pub(super) interface: FunctionInterface<'dae>,
    /// Whether this body alone is scalar storable, without its callees.
    pub(super) body_scalar_storable: bool,
}

impl<'dae> FunctionFacts<'dae> {
    pub(super) fn of(
        view: dae::DaeView<'dae>,
        key: dae::FunctionId<'dae>,
        arithmetic: solve::SolveArithmeticProfile,
        identities: &mut CallRegistration<'dae>,
    ) -> Result<std::rc::Rc<Self>, CallLoweringError> {
        if let Some(facts) = identities.function_facts.get(&key) {
            return Ok(facts.clone());
        }
        let function = view
            .function(key)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let assertions = assertions::FunctionAssertionInventory::discover(view, function)?;
        let nested_calls = nested_calls(view, function, &assertions.assertions);
        let callees = nested_calls
            .iter()
            .map(|&call| super::recursive_groups::callee(view, call))
            .collect::<Result<std::rc::Rc<[_]>, _>>()?;
        let interface = FunctionInterface::lower(view, function, arithmetic)?;
        let body_scalar_storable =
            interface.runtime_inputs.is_empty() && assertions.scalar_storable;
        let facts = std::rc::Rc::new(Self {
            assertions,
            nested_calls,
            callees,
            interface,
            body_scalar_storable,
        });
        identities.function_facts.insert(key, facts.clone());
        Ok(facts)
    }
}

/// The typed leaf interface of one Modelica function.
pub(super) struct FunctionInterface<'dae> {
    pub(super) result_layout: std::sync::Arc<FunctionResultsLayout<'dae>>,
    parameter_types: Vec<dae::ValueTypeId<'dae>>,
    pub(super) inputs: Vec<solve::SolveValueType>,
    parameter_ranges: Vec<Range<usize>>,
    runtime_inputs: Vec<solve::SolveRuntimeTensorType>,
    runtime_parameter_ranges: Vec<Range<usize>>,
}

impl<'dae> FunctionInterface<'dae> {
    /// The input leaves of parameter `ordinal`.
    pub(super) fn parameter_range(&self, ordinal: usize) -> Option<Range<usize>> {
        self.parameter_ranges.get(ordinal).cloned()
    }

    pub(super) fn lower(
        view: dae::DaeView<'dae>,
        function: dae::FunctionView<'dae>,
        arithmetic: solve::SolveArithmeticProfile,
    ) -> Result<Self, solve::SolveProgramConstructionError> {
        let parameter_types = function.parameter_types().iter().collect::<Vec<_>>();
        let mut inputs = Vec::new();
        let mut parameter_ranges = Vec::with_capacity(parameter_types.len());
        let mut runtime_inputs = Vec::new();
        let mut runtime_parameter_ranges = Vec::with_capacity(parameter_types.len());
        for &id in &parameter_types {
            let layout = value_types::lower_value_type_layout(view, id, arithmetic, false)?;
            let start = inputs.len();
            inputs.extend(layout.leaves);
            parameter_ranges.push(start..inputs.len());
            let start = runtime_inputs.len();
            runtime_inputs.extend(layout.runtime_tensors);
            runtime_parameter_ranges.push(start..runtime_inputs.len());
        }
        let result_layout =
            std::sync::Arc::new(FunctionResultsLayout::lower(view, function, arithmetic)?);
        Ok(Self {
            result_layout,
            parameter_types,
            inputs,
            parameter_ranges,
            runtime_inputs,
            runtime_parameter_ranges,
        })
    }

    pub(super) fn result_leaf_count(&self) -> usize {
        self.result_layout.leaves.len()
    }
}

/// Everything one owner body lowers from: the function, its typed interface,
/// the owners its nested calls name, and its assertion output layout.
pub(super) struct OwnerBody<'a, 'dae> {
    pub(super) function: dae::FunctionView<'dae>,
    pub(super) selected_calls: zero_products::SelectedCalls<'dae>,
    pub(super) interface: &'a FunctionInterface<'dae>,
    pub(super) callees: std::sync::Arc<HashMap<dae::ExprId<'dae>, CalleeInterface<'dae>>>,
    /// The statement inventory of the function body: its assertions and the
    /// loop and conditional statement maps every region lowers from.
    pub(super) inventory: &'a assertions::FunctionAssertionInventory<'dae>,
    pub(super) layout: AssertionLayout<'dae>,
    /// The owner's assigned-state interface (#686); empty for almost every
    /// function.
    pub(super) carried: std::sync::Arc<carried_states::CarriedStates<'dae>>,
}

impl<'dae> OwnerBody<'_, 'dae> {
    /// Result leaves that are not carried, then every assertion slot, in owner
    /// output order. A carried leaf is a state output only (#686).
    pub(super) fn outputs(&self) -> Vec<solve::SolvePureCallOutput> {
        self.interface
            .result_layout
            .leaves
            .iter()
            .zip(&self.carried.leaves)
            .filter(|(_, leaf)| matches!(leaf, carried_states::ResultLeaf::Value(_)))
            .map(|(leaf, _)| leaf.clone())
            .map(solve::SolvePureCallOutput::result)
            .chain(self.layout.slots.iter().map(AssertionSlot::output))
            .collect()
    }

    /// The value output of result leaf `leaf`; a carried leaf has none.
    fn value_slot(
        &self,
        leaf: usize,
        provenance: rumoca_core::Span,
    ) -> Result<usize, solve::SolveProgramConstructionError> {
        match self.carried.leaf(leaf) {
            Some(carried_states::ResultLeaf::Value(slot)) => Ok(slot),
            _ => Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance }),
        }
    }

    /// A result record that assembles a carried field (#686): each field the
    /// body did not carry is lowered and stored into its value outputs; a
    /// carried field left through its `CarryAssigned` state outputs.
    fn store_deferred_result<'program>(
        &self,
        view: dae::DaeView<'dae>,
        lowerer: &mut ExpressionLowerer<'_, 'program, 'dae>,
        definition: dae::FunctionDefinitionView<'dae>,
        range: Range<usize>,
        outputs: &[solve::ProgramSlot<'program>],
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let provenance = definition.provenance().span();
        let record = view
            .expression(definition.rhs())
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let dae::ExpressionOperation::Record(fields) = record.operation() else {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        };
        let carried = self
            .carried
            .values
            .iter()
            .map(|(value, _)| *value)
            .collect::<Vec<_>>();
        for (field, operand) in fields.iter().enumerate() {
            if carried_states::carried_operand(view, operand, &carried).is_some() {
                continue;
            }
            let leaves =
                record_field_leaf_range(view, record.value_type_id(), field, arithmetic_profile())?;
            let value = lowerer.expression(operand)?;
            if value.leaves.len() != leaves.len() {
                return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
            }
            for (leaf, source) in leaves.zip(value.leaves) {
                let slot = self.value_slot(range.start + leaf, provenance)?;
                lowerer.builder.store(outputs[slot], source, provenance)?;
            }
        }
        Ok(())
    }

    pub(super) fn callee(
        &self,
        view: dae::DaeView<'dae>,
        owner: solve::SolvePureCallOwnerId,
        scalar_storable: bool,
    ) -> CalleeInterface<'dae> {
        CalleeInterface {
            index_checks: if self.interface.runtime_inputs.is_empty() {
                assertion_statements::parameter_checks(view, self.function, &self.callees)
            } else {
                None
            },
            owner,
            result_layout: self.interface.result_layout.clone(),
            result_leaf_count: self.carried.value_leaf_count(),
            carried: self.carried.clone(),
            assertion_slots: std::sync::Arc::from(self.layout.slots.clone()),
            assertions: self.layout.registered.clone().into(),
            recursive: self.callees.values().any(|callee| callee.recursive),
            scalar_storable,
        }
    }

    fn enter<'builder, 'program>(
        &self,
        view: dae::DaeView<'dae>,
        builder: &'builder mut solve::TypedProgramBuilder<'program>,
        (inputs, input_states): (
            &[solve::ProgramSlot<'program>],
            &[solve::ProgramAssignedState<'program>],
        ),
        provenance: rumoca_core::Span,
    ) -> Result<ExpressionLowerer<'builder, 'program, 'dae>, solve::SolveProgramConstructionError>
    {
        let function = self.function;
        let interface = self.interface;
        let mut parameters = HashMap::new();
        // A parameter that may arrive absent (#686) is a state input only.
        let mut parameter_states = HashMap::new();
        let mut value_input = 0usize;
        for (ordinal, (((parameter, value_type), range), runtime_range)) in function
            .parameters()
            .zip(interface.parameter_types.iter().copied())
            .zip(&interface.parameter_ranges)
            .zip(&interface.runtime_parameter_ranges)
            .enumerate()
        {
            if let Some(states) = self.carried.parameter_states(ordinal as u32) {
                let states = input_states.get(states).ok_or(
                    solve::SolveProgramConstructionError::InvalidCallInterface { provenance },
                )?;
                parameter_states.insert(parameter.id(), states.to_vec());
                continue;
            }
            let start = value_input;
            value_input += range.len();
            let leaves = inputs
                .get(start..value_input)
                .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance })?
                .iter()
                .map(|input| builder.load(*input, provenance))
                .collect::<Result<Vec<_>, _>>()?;
            let runtime_tensors = runtime_range
                .clone()
                .map(|input| builder.runtime_tensor_input(input, provenance))
                .collect::<Result<Vec<_>, _>>()?;
            parameters.insert(
                parameter.id(),
                LoweredValue {
                    value_type,
                    leaves,
                    runtime_tensors,
                },
            );
        }
        let assertion_slots = std::sync::Arc::<[AssertionSlot]>::from(self.layout.slots.clone());
        Ok(ExpressionLowerer {
            parameters,
            callees: self.callees.clone(),
            predicate_ranges: self.layout.predicate_ranges.clone(),
            predicate_values: vec![None; assertion_slots.len()],
            assertion_slots,
            direct_assertion_count: self.inventory.assertions.len(),
            direct_assertions: std::sync::Arc::from(
                self.layout.registered[..self.inventory.assertions.len()].to_vec(),
            ),
            assertion_output_base: self.carried.value_leaf_count(),
            loop_statements: self.inventory.loops.clone(),
            conditional_statements: self.inventory.conditionals.clone(),
            carried_results: self.carried.clone(),
            parameter_states,
            checked_reads: self.inventory.checked_reads.clone(),
            deferred_results: self
                .carried
                .deferred_outputs
                .iter()
                .filter_map(|&output| function.result_values().get(output))
                .map(|definition| definition.id())
                .collect(),
            selected_calls: self.selected_calls.clone(),
            ..ExpressionLowerer::for_model_coordinates(view, builder, HashMap::new())
        })
    }

    pub(super) fn lower<'program>(
        &self,
        view: dae::DaeView<'dae>,
        builder: &mut solve::TypedProgramBuilder<'program>,
        (inputs, input_states): (
            &[solve::ProgramSlot<'program>],
            &[solve::ProgramAssignedState<'program>],
        ),
        outputs: &[solve::ProgramSlot<'program>],
        provenance: rumoca_core::Span,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let function = self.function;
        let mut lowerer = self.enter(view, builder, (inputs, input_states), provenance)?;
        lowerer.statements(function.statements())?;
        self.store_value_results(&mut lowerer, outputs)?;
        for slot in 0..lowerer.predicate_values.len() {
            lowerer.predicate_values[slot] = Some(lowerer.published_slot(slot, provenance)?);
        }
        let result_leaf_count = self.carried.value_leaf_count();
        for (predicate, output) in lowerer
            .predicate_values
            .into_iter()
            .map(Option::unwrap)
            .zip(&outputs[result_leaf_count..])
        {
            lowerer.builder.store(*output, predicate, provenance)?;
        }
        Ok(())
    }
    fn register(
        &self,
        view: dae::DaeView<'dae>,
        table: &mut solve::SolvePureCallTableBuilder,
        identity: solve::SolvePureCallIdentity,
        provenance: rumoca_core::Span,
    ) -> Result<solve::SolvePureCallOwnerId, solve::SolveProgramConstructionError> {
        let declaration = self.function.declaration().span();
        let source = solve::SolvePureCallProvenance::declared(provenance, declaration);
        let inputs = self.carried.value_inputs.clone();
        let outputs = self.outputs();
        let runtime_inputs = &self.interface.runtime_inputs;
        let runtime_results = &self.interface.result_layout.runtime_results;
        if runtime_inputs.is_empty() && runtime_results.is_empty() {
            return table.add_owner_with_states(
                identity,
                inputs,
                outputs,
                (self.carried.inputs.clone(), self.carried.outputs.clone()),
                source,
                |builder, inputs, outputs, states| {
                    self.lower(view, builder, (inputs, states), outputs, declaration)
                },
            );
        }
        if !self.carried.inputs.is_empty() || !self.carried.outputs.is_empty() {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        table.add_owner_with_runtime_tensors(
            identity,
            inputs,
            outputs,
            (runtime_inputs, runtime_results),
            source,
            |builder, inputs, outputs| {
                self.lower(view, builder, (inputs, &[]), outputs, declaration)
            },
        )
    }

    fn store_value_results<'program>(
        &self,
        lowerer: &mut ExpressionLowerer<'_, 'program, 'dae>,
        outputs: &[solve::ProgramSlot<'program>],
    ) -> Result<(), solve::SolveProgramConstructionError> {
        for (output, (((definition, value_type), range), runtime_range)) in self
            .function
            .result_values()
            .iter()
            .zip(self.interface.result_layout.signature.iter().copied())
            .zip(&self.interface.result_layout.ranges)
            .zip(&self.interface.result_layout.runtime_ranges)
            .enumerate()
        {
            let at = definition.provenance().span();
            let deferred = self.carried.deferred_outputs.contains(&output);
            if deferred && !runtime_range.is_empty() {
                return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: at,
                });
            }
            if deferred {
                self.store_deferred_result(
                    lowerer.view,
                    lowerer,
                    definition,
                    range.clone(),
                    outputs,
                )?;
                continue;
            }
            let value = lowerer
                .function_values
                .get(&definition.id())
                .cloned()
                .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput {
                    provenance: at,
                })?;
            if value.value_type != value_type
                || value.leaves.len() != range.len()
                || value.runtime_tensors.len() != runtime_range.len()
            {
                return Err(solve::SolveProgramConstructionError::InvalidCallOutput {
                    provenance: at,
                });
            }
            for (leaf, source) in range.clone().zip(value.leaves) {
                let slot = self.value_slot(leaf, at)?;
                lowerer.builder.store(outputs[slot], source, at)?;
            }
            for (ordinal, tensor) in runtime_range.clone().zip(value.runtime_tensors) {
                let output = lowerer.builder.publish_runtime_tensor(tensor, at)?;
                (output == ordinal).then_some(()).ok_or(
                    solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at },
                )?;
            }
        }
        Ok(())
    }
}

/// Assertion outputs of one owner after its result leaves.
#[derive(Default)]
pub(super) struct AssertionLayout<'dae> {
    slots: Vec<AssertionSlot>,
    predicate_ranges: std::sync::Arc<HashMap<dae::ExprId<'dae>, Range<usize>>>,
    registered: Vec<RegisteredAssertion<'dae>>,
}

/// Lay out the owner's own predicates, then its own message values, then each
/// nested call's complete slot tuple, so every nested assertion keeps the
/// predicate and message values its callee's frame produced.
pub(super) fn assertion_layout<'dae>(
    view: dae::DaeView<'dae>,
    (assertions, refused): (
        &[assertions::FunctionAssertion<'dae>],
        &std::collections::HashSet<dae::ExprId<'dae>>,
    ),
    nested_call_ids: &[dae::ExprId<'dae>],
    callees: &HashMap<dae::ExprId<'dae>, CalleeInterface<'dae>>,
    result_leaf_count: usize,
    arithmetic: solve::SolveArithmeticProfile,
) -> Result<AssertionLayout<'dae>, solve::SolveProgramConstructionError> {
    let mut slots = assertions
        .iter()
        .map(|assertion| AssertionSlot::Predicate {
            level: assertion.level,
        })
        .collect::<Vec<_>>();
    let mut registered = Vec::with_capacity(assertions.len());
    for (index, assertion) in assertions.iter().enumerate() {
        let mut message_values = Vec::new();
        let operands = assertions::message_operands(view, assertion);
        for value in operands
            .converted
            .into_iter()
            .filter(|value| !refused.contains(value))
        {
            let Some(value_type) = message_value_type(view, value, arithmetic)? else {
                continue;
            };
            message_values.push((value, result_leaf_count + slots.len()));
            let predicate = slots.len() - index;
            slots.push(AssertionSlot::MessageValue {
                value_type,
                predicate,
            });
        }
        registered.push(RegisteredAssertion {
            predicate_output: result_leaf_count + index,
            message: assertion.message,
            text_calls: operands.reads_text_input.then(Default::default),
            message_values: message_values.into(),
            level: assertion.level,
            provenance: assertion.provenance,
        });
    }
    let mut predicate_ranges = HashMap::new();
    for nested_call in nested_call_ids {
        let nested = callees
            .get(nested_call)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let start = slots.len();
        slots.extend(nested.assertion_slots.iter().cloned());
        predicate_ranges.insert(*nested_call, start..slots.len());
        let target_start = result_leaf_count
            .checked_add(start)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        for assertion in nested.assertions.iter() {
            registered.push(
                assertion
                    .project_outputs(nested.result_leaf_count, target_start)?
                    .at_call(*nested_call),
            );
        }
    }
    Ok(AssertionLayout {
        slots,
        predicate_ranges: predicate_ranges.into(),
        registered,
    })
}

impl<'dae> RegisteredAssertion<'dae> {
    /// Retain the exact call site through which this message is exposed.
    pub(super) fn at_call(mut self, call: dae::ExprId<'dae>) -> Self {
        if let Some(frames) = &self.text_calls {
            self.text_calls = Some(frames.iter().copied().chain([call]).collect());
        }
        self
    }

    /// Project the same predicate/message tuple into its enclosing owner.
    pub(super) fn project_outputs(
        &self,
        source_result_count: usize,
        target_slot_start: usize,
    ) -> Result<Self, solve::SolveProgramConstructionError> {
        let shift = |output: usize| {
            output
                .checked_sub(source_result_count)
                .and_then(|slot| target_slot_start.checked_add(slot))
                .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput {
                    provenance: self.provenance.span(),
                })
        };
        Ok(Self {
            predicate_output: shift(self.predicate_output)?,
            message: self.message,
            text_calls: self.text_calls.clone(),
            message_values: self
                .message_values
                .iter()
                .map(|&(value, output)| shift(output).map(|output| (value, output)))
                .collect::<Result<_, _>>()?,
            level: self.level,
            provenance: self.provenance,
        })
    }
}

/// The scalar output type of one converted message value, or `None` for a
/// value no String conversion renders (MLS §3.7.2 converts Real, Integer and
/// Boolean scalars here).
fn message_value_type<'dae>(
    view: dae::DaeView<'dae>,
    value: dae::ExprId<'dae>,
    arithmetic: solve::SolveArithmeticProfile,
) -> Result<Option<solve::SolveValueType>, solve::SolveProgramConstructionError> {
    let node = view
        .expression(value)
        .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
    if !matches!(
        node.value_type().scalar_type(),
        dae::ScalarType::Real | dae::ScalarType::Integer | dae::ScalarType::Boolean
    ) {
        return Ok(None);
    }
    let leaves = lower_value_type_leaves(view, node.value_type_id(), arithmetic)?;
    Ok(match leaves.as_slice() {
        [leaf] if leaf.dimensions().is_empty() => Some(leaf.clone()),
        _ => None,
    })
}
