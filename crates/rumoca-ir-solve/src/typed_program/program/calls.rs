//! One canonical call emitter and branded source assertion forwarding.

use super::*;
use crate::typed_program::call::assertion_message_outputs;

/// An exact call operation emitted in this construction context.
#[derive(Debug)]
pub struct ProgramCall<'program> {
    operation: usize,
    owner: SolvePureCallOwnerId,
    registers: Vec<ProgramRegister<'program>>,
    /// The assigned states the owner returned (#686), in its state-output order.
    states: Vec<ProgramAssignedState<'program>>,
    runtime_tensors: Vec<ProgramRuntimeTensor<'program>>,
    marker: PhantomData<&'program mut &'program ()>,
}

impl<'program> ProgramCall<'program> {
    #[must_use]
    pub fn registers(&self) -> &[ProgramRegister<'program>] {
        &self.registers
    }

    #[must_use]
    pub fn into_registers(self) -> Vec<ProgramRegister<'program>> {
        self.registers
    }

    #[must_use]
    pub fn states(&self) -> &[ProgramAssignedState<'program>] {
        &self.states
    }

    #[must_use]
    pub fn runtime_tensors(&self) -> &[ProgramRuntimeTensor<'program>] {
        &self.runtime_tensors
    }
}

/// Source-issued child predicate to enclosing-owner predicate association.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
pub struct SolveAssertionForwarding {
    child_predicate: usize,
    parent_predicate: usize,
}

impl SolveAssertionForwarding {
    #[must_use]
    pub const fn child_predicate(&self) -> usize {
        self.child_predicate
    }
    #[must_use]
    pub const fn parent_predicate(&self) -> usize {
        self.parent_predicate
    }
}

impl<'program> TypedProgramBuilder<'program> {
    /// Legacy value-only facade; all call emission delegates to `emit_call`.
    pub fn call(
        &mut self,
        owner: SolvePureCallOwnerId,
        arguments: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let interface = self
            .available_calls
            .get(owner.index() as usize)
            .filter(|interface| interface.id == owner)
            .ok_or(SolveProgramConstructionError::UnknownCallOwner { provenance })?;
        if !interface.runtime_tensor_results.is_empty() {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        Ok(self
            .emit_call(owner, arguments, provenance)?
            .into_registers())
    }

    pub fn emit_call(
        &mut self,
        owner: SolvePureCallOwnerId,
        arguments: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<ProgramCall<'program>, SolveProgramConstructionError> {
        self.emit_call_with_states(owner, arguments, &[], provenance)
    }

    /// A call that also hands the owner assigned states and receives the
    /// states it returns, each list in the owner's state-interface order.
    pub fn emit_call_with_states(
        &mut self,
        owner: SolvePureCallOwnerId,
        arguments: &[ProgramRegister<'program>],
        state_arguments: &[ProgramAssignedState<'program>],
        provenance: Span,
    ) -> Result<ProgramCall<'program>, SolveProgramConstructionError> {
        self.emit_call_with_arguments(owner, arguments, (state_arguments, &[]), provenance)
    }

    pub fn emit_call_with_arguments(
        &mut self,
        owner: SolvePureCallOwnerId,
        arguments: &[ProgramRegister<'program>],
        (state_arguments, runtime_arguments): (
            &[ProgramAssignedState<'program>],
            &[ProgramRuntimeTensor<'program>],
        ),
        provenance: Span,
    ) -> Result<ProgramCall<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let interface = self
            .available_calls
            .get(owner.index() as usize)
            .filter(|interface| interface.id == owner)
            .ok_or(SolveProgramConstructionError::UnknownCallOwner { provenance })?;
        if interface.inputs.len() != arguments.len()
            || interface
                .inputs
                .iter()
                .zip(arguments)
                .any(|(expected, argument)| {
                    self.register_type(*argument, provenance) != Ok(expected)
                })
        {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        let state_input_types = state_arguments
            .iter()
            .map(|state| self.assigned_state_type(*state, provenance).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        if state_input_types != interface.state_inputs {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        if runtime_arguments.len() != interface.runtime_tensor_inputs.len()
            || runtime_arguments
                .iter()
                .zip(interface.runtime_tensor_inputs)
                .any(|(argument, expected)| {
                    self.runtime_tensor_type(*argument, provenance) != Ok(expected)
                })
        {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        let state_output_types = interface.state_outputs.to_vec();
        let runtime_result_types = interface.runtime_tensor_results.to_vec();
        let output_types = interface
            .outputs
            .iter()
            .map(|output| output.value_type().clone())
            .collect::<Vec<_>>();
        let final_count = self
            .register_types
            .len()
            .checked_add(output_types.len())
            .ok_or(SolveProgramConstructionError::IdentityOverflow { provenance })?;
        if final_count > u32::MAX as usize {
            return Err(SolveProgramConstructionError::IdentityOverflow { provenance });
        }
        let destinations = output_types
            .into_iter()
            .map(|value_type| self.issue_register(value_type, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let state_destinations = state_output_types
            .into_iter()
            .map(|value_type| self.issue_assigned_state(value_type, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let runtime_tensors = runtime_result_types
            .into_iter()
            .map(|value_type| self.issue_runtime_tensor(value_type, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let operation = self.operations.len();
        self.push(
            SolveOperation::Call {
                assertion_forwarding: Box::new([]),
                owner,
                arguments: arguments
                    .iter()
                    .map(|argument| argument.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                destinations: destinations
                    .iter()
                    .map(|destination| destination.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                state_arguments: state_arguments.iter().map(|state| state.id).collect(),
                state_destinations: state_destinations.iter().map(|state| state.id).collect(),
                runtime_arguments: runtime_arguments.iter().map(|tensor| tensor.id).collect(),
                runtime_destinations: runtime_tensors.iter().map(|tensor| tensor.id).collect(),
            },
            provenance,
        );
        Ok(ProgramCall {
            operation,
            owner,
            registers: destinations,
            states: state_destinations,
            runtime_tensors,
            marker: PhantomData,
        })
    }

    pub fn forward_assertion(
        &mut self,
        call: &ProgramCall<'program>,
        child_predicate: usize,
        parent: ProgramAssertion<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let child = self
            .available_calls
            .get(call.owner.index() as usize)
            .filter(|interface| interface.id == call.owner)
            .ok_or(SolveProgramConstructionError::UnknownCallOwner { provenance })?;
        let parent_predicate = parent.output;
        let level = child
            .outputs
            .get(child_predicate)
            .and_then(SolvePureCallOutput::assertion_level);
        if level.is_none()
            || self
                .assertion_outputs
                .get(parent_predicate)
                .and_then(SolvePureCallOutput::assertion_level)
                != level
        {
            return Err(SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let child_messages = assertion_message_outputs(child.outputs, child_predicate);
        let parent_messages = assertion_message_outputs(self.assertion_outputs, parent_predicate);
        if child_messages.len() != parent_messages.len()
            || child_messages
                .iter()
                .zip(&parent_messages)
                .any(|(child_output, parent_output)| {
                    child.outputs[*child_output].value_type()
                        != self.assertion_outputs[*parent_output].value_type()
                })
        {
            return Err(SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let Some(operation) = self.operations.get_mut(call.operation) else {
            return Err(SolveProgramConstructionError::InvalidCallOutput { provenance });
        };
        let SolveOperation::Call {
            owner,
            destinations,
            assertion_forwarding,
            ..
        } = &mut operation.operation
        else {
            return Err(SolveProgramConstructionError::InvalidCallOutput { provenance });
        };
        if *owner != call.owner
            || destinations.len() != call.registers.len()
            || !destinations
                .iter()
                .zip(&call.registers)
                .all(|(destination, register)| *destination == register.id)
            || assertion_forwarding.iter().any(|forwarding| {
                forwarding.child_predicate == child_predicate
                    || forwarding.parent_predicate == parent_predicate
            })
        {
            return Err(SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let mut forwarding = assertion_forwarding.to_vec();
        forwarding.push(SolveAssertionForwarding {
            child_predicate,
            parent_predicate,
        });
        *assertion_forwarding = forwarding.into_boxed_slice();
        Ok(())
    }
}

#[cfg(test)]
mod tests;
