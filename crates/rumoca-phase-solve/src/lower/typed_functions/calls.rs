//! Calls inside owner bodies: one issue per scope, value results mapped
//! through the callee's result-leaf layout, and the assigned states a call
//! hands across or receives (#686).

use super::*;

struct CallArguments<'program> {
    values: Vec<solve::ProgramRegister<'program>>,
    states: Vec<solve::ProgramAssignedState<'program>>,
    tensors: Vec<solve::ProgramRuntimeTensor<'program>>,
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    pub(super) fn call(
        &mut self,
        owner: dae::ExprId<'dae>,
        expression: dae::ExprId<'dae>,
        output: u32,
        arguments: dae::ExpressionOperands<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let call = self
            .callees
            .get(&owner)
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::UnknownCallOwner { provenance: at })?;
        let Some(range) = call.result_layout.ranges.get(output as usize).cloned() else {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at });
        };
        let runtime_range = call
            .result_layout
            .runtime_ranges
            .get(output as usize)
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at })?;
        let values = self.issue_call(owner, expression, arguments, &call, at)?;
        // A carried leaf has no value result: the DAE admits it only where a
        // call argument forwards it (`PassAssigned`), so a plain read of one
        // here is a construction contract violation, never a value.
        let leaves = range
            .map(|leaf| match call.carried.leaf(leaf) {
                Some(carried_states::ResultLeaf::Value(index)) => values.get(index).copied(),
                Some(carried_states::ResultLeaf::State(_)) | None => None,
            })
            .collect::<Option<Vec<_>>>()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at })?;
        let value_type = self
            .view
            .expression(expression)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .value_type_id();
        let runtime_tensors = self
            .call_runtime_tensors
            .get(&owner)
            .and_then(|tensors| tensors.get(runtime_range))
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at })?
            .to_vec();
        Ok(LoweredValue {
            value_type,
            leaves,
            runtime_tensors,
        })
    }

    /// Issue the call `owner` once per scope: its value results, then its
    /// assertion slots. The assigned states it returns are kept in
    /// `call_states`.
    pub(super) fn issue_call(
        &mut self,
        owner: dae::ExprId<'dae>,
        expression: dae::ExprId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        call: &CalleeInterface<'dae>,
        at: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramRegister<'program>>, solve::SolveProgramConstructionError> {
        if let Some(values) = self.call_values.get(&owner) {
            return Ok(values.clone());
        }
        // `result_leaf_count` counts the owner's value results: for an owner
        // that carries record fields, the result leaves that are not carried.
        let value_count = call.result_leaf_count;
        let arguments = self.call_arguments(expression, arguments, &call.carried, at)?;
        let issued = self.builder.emit_call_with_arguments(
            call.owner,
            &arguments.values,
            (&arguments.states, &arguments.tensors),
            at,
        )?;
        if issued.registers().len() != value_count + call.assertion_slots.len()
            || issued.states().len() != call.carried.outputs.len()
            || issued.runtime_tensors().len() != call.result_layout.runtime_count()
        {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at });
        }
        let predicate_range =
            self.predicate_ranges.get(&owner).cloned().ok_or(
                solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at },
            )?;
        if predicate_range.len() != call.assertion_slots.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at });
        }
        for (offset, kind) in call.assertion_slots.iter().enumerate() {
            if matches!(kind, AssertionSlot::Predicate { .. }) {
                let parent = self.builder.assertion_output(
                    self.assertion_output_base + predicate_range.start + offset,
                    at,
                )?;
                self.builder
                    .forward_assertion(&issued, value_count + offset, parent, at)?;
            }
        }
        let states = issued.states().to_vec();
        let runtime_tensors = issued.runtime_tensors().to_vec();
        let values = issued.into_registers();
        for (slot, predicate) in predicate_range.zip(values[value_count..].iter().copied()) {
            let destination = self.predicate_values.get_mut(slot).ok_or(
                solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at },
            )?;
            // A slot already holds a value only when a conditional
            // region of this lowerer evaluated the same call owner
            // and published its predicate (a region's call values
            // stay inside the region). This evaluation is the same
            // pure call in the same environment, unconditional here,
            // so its predicate is exact on every path and the
            // region's selected-or-vacuous value is subsumed by it.
            *destination = Some(predicate);
        }
        self.call_values.insert(owner, values.clone());
        self.call_runtime_tensors.insert(owner, runtime_tensors);
        self.call_states.insert(owner, states);
        Ok(values)
    }

    /// The value arguments of a call, and the assigned states it hands to the
    /// parameters its owner declares may arrive absent (#686). Such a
    /// parameter takes no value leaf, only states.
    fn call_arguments(
        &mut self,
        expression: dae::ExprId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        carried: &carried_states::CarriedStates<'dae>,
        at: rumoca_core::Span,
    ) -> Result<CallArguments<'program>, solve::SolveProgramConstructionError> {
        let node = self
            .view
            .expression(expression)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let dae::ExpressionOperation::Call { function, .. } = node.operation() else {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        };
        let function = self
            .view
            .function(function)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let parameter_types = function.parameter_types();
        if parameter_types.len() != arguments.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        let mut lowered = Vec::new();
        let mut states = Vec::new();
        let mut runtime_tensors = Vec::new();
        for (ordinal, (argument, target)) in
            arguments.iter().zip(parameter_types.iter()).enumerate()
        {
            if let Some(range) = u32::try_from(ordinal)
                .ok()
                .and_then(|ordinal| carried.parameter_states(ordinal))
            {
                let passed = self.argument_states(argument, target, at)?;
                let fits = passed.len() == range.len() && states.len() == range.start;
                fits.then_some(()).ok_or(
                    solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
                )?;
                states.extend(passed);
                continue;
            }
            if is_text_value(
                self.view
                    .value_type(target)
                    .ok_or(solve::SolveProgramConstructionError::WireMismatch)?,
            ) {
                // A text input occupies no leaf (a decomposed record's `name`
                // field, for example), so its argument is not lowered.
                continue;
            }
            let value = self.expression(argument)?;
            let value = self.coerce_value(value, target, at)?;
            lowered.extend(value.leaves);
            runtime_tensors.extend(value.runtime_tensors);
        }
        if states.len() != carried.inputs.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        Ok(CallArguments {
            values: lowered,
            states,
            tensors: runtime_tensors,
        })
    }

    /// The assigned states one argument hands to a parameter that may arrive
    /// absent: a forwarded call-result field's own states, a forwarded
    /// parameter's states, or a plain value's leaves, each present.
    pub(super) fn argument_states(
        &mut self,
        argument: dae::ExprId<'dae>,
        target: dae::ValueTypeId<'dae>,
        at: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramAssignedState<'program>>, solve::SolveProgramConstructionError>
    {
        let node = self
            .view
            .expression(argument)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        match node.operation() {
            dae::ExpressionOperation::PassAssigned { operand } => {
                self.forwarded_field_states(operand, at)
            }
            dae::ExpressionOperation::AssignedParameter {
                parameter,
                checked: false,
            } => {
                self.parameter_states.get(&parameter).cloned().ok_or(
                    solve::SolveProgramConstructionError::InvalidProjection { provenance: at },
                )
            }
            _ => {
                let value = self.expression(argument)?;
                self.coerce_value(value, target, at)?
                    .leaves
                    .into_iter()
                    .map(|leaf| self.builder.present_assigned_state(leaf, at))
                    .collect()
            }
        }
    }

    /// The states of `field(call, k)` forwarded unchecked: a carried leaf's
    /// returned state, and a value leaf wrapped as present.
    pub(super) fn forwarded_field_states(
        &mut self,
        operand: dae::ExprId<'dae>,
        at: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramAssignedState<'program>>, solve::SolveProgramConstructionError>
    {
        let field_node = self
            .view
            .expression(operand)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let dae::ExpressionOperation::Field { base, field } = field_node.operation() else {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        };
        let base_node = self
            .view
            .expression(base)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let dae::ExpressionOperation::Call {
            owner,
            output,
            arguments,
            ..
        } = base_node.operation()
        else {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        };
        let call = self
            .callees
            .get(&owner)
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::UnknownCallOwner { provenance: at })?;
        let values = self.issue_call(owner, base, arguments, &call, at)?;
        let returned =
            self.call_states.get(&owner).cloned().ok_or(
                solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at },
            )?;
        let record = call
            .result_layout
            .ranges
            .get(output as usize)
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at })?;
        let fields = record_field_leaf_range(
            self.view,
            base_node.value_type_id(),
            field as usize,
            arithmetic_profile(),
        )?;
        (record.start + fields.start..record.start + fields.end)
            .map(|leaf| match call.carried.leaf(leaf) {
                Some(carried_states::ResultLeaf::Value(index)) => {
                    let value = values.get(index).copied().ok_or(
                        solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at },
                    )?;
                    self.builder.present_assigned_state(value, at)
                }
                Some(carried_states::ResultLeaf::State(index)) => {
                    returned.get(index).copied().ok_or(
                        solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at },
                    )
                }
                None => {
                    Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at })
                }
            })
            .collect()
    }

    /// `field(call, k)` of an owner that carries some record fields (#686):
    /// only this field's leaves are read, so the carried fields it does not
    /// read never need a value. Reading a carried leaf here is refused: the
    /// DAE forwards a carried field only through `PassAssigned`.
    pub(super) fn carried_call_field(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        base: dae::ExprId<'dae>,
        field: u32,
        at: rumoca_core::Span,
    ) -> Result<Option<LoweredValue<'program, 'dae>>, solve::SolveProgramConstructionError> {
        let base_node = self
            .view
            .expression(base)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let dae::ExpressionOperation::Call {
            owner,
            output,
            arguments,
            ..
        } = base_node.operation()
        else {
            return Ok(None);
        };
        let Some(call) = self.callees.get(&owner).cloned() else {
            return Ok(None);
        };
        if call.carried.outputs.is_empty() {
            return Ok(None);
        }
        let values = self.issue_call(owner, base, arguments, &call, at)?;
        let record = call
            .result_layout
            .ranges
            .get(output as usize)
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at })?;
        let fields = record_field_leaf_range(
            self.view,
            base_node.value_type_id(),
            field as usize,
            arithmetic_profile(),
        )?;
        let leaves = (record.start + fields.start..record.start + fields.end)
            .map(|leaf| match call.carried.leaf(leaf) {
                Some(carried_states::ResultLeaf::Value(index)) => values.get(index).copied(),
                Some(carried_states::ResultLeaf::State(_)) | None => None,
            })
            .collect::<Option<Vec<_>>>()
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance: at })?;
        Ok(Some(LoweredValue::fixed(value_type, leaves)))
    }
}

/// One arm of a conditional region: its builder, value inputs, the assigned
/// states it captured, and its outputs.
pub(super) trait StatefulArm:
    for<'region> FnOnce(
    &mut solve::TypedProgramBuilder<'region>,
    &[solve::ProgramSlot<'region>],
    &[solve::ProgramAssignedState<'region>],
    &[solve::ProgramSlot<'region>],
) -> Result<(), solve::SolveProgramConstructionError>
{
}

impl<F> StatefulArm for F where
    F: for<'region> FnOnce(
        &mut solve::TypedProgramBuilder<'region>,
        &[solve::ProgramSlot<'region>],
        &[solve::ProgramAssignedState<'region>],
        &[solve::ProgramSlot<'region>],
    ) -> Result<(), solve::SolveProgramConstructionError>
{
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    /// A conditional whose arms may read a parameter that may arrive absent
    /// (#686): its captured assigned states cross into both arms. With no
    /// state captured it is the plain conditional every other chain builds.
    pub(super) fn conditional_with_states(
        &mut self,
        condition: solve::ProgramRegister<'program>,
        (captures, states): (
            &[solve::ProgramRegister<'program>],
            &[solve::ProgramAssignedState<'program>],
        ),
        output_types: Vec<solve::SolveValueType>,
        provenance: rumoca_core::Span,
        (build_true, build_false): (impl StatefulArm, impl StatefulArm),
    ) -> Result<Vec<solve::ProgramRegister<'program>>, solve::SolveProgramConstructionError> {
        if states.is_empty() {
            return self.builder.conditional(
                condition,
                captures,
                output_types,
                provenance,
                move |builder, inputs, outputs| build_true(builder, inputs, &[], outputs),
                move |builder, inputs, outputs| build_false(builder, inputs, &[], outputs),
            );
        }
        self.builder
            .conditional_assigned(
                condition,
                (captures, states),
                (output_types, Vec::new()),
                provenance,
                build_true,
                build_false,
            )
            .map(|(values, _)| values)
    }
}
