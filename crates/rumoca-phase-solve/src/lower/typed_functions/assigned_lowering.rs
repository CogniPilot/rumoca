//! Lower only the canonical source action that admits a partial value.

use super::*;

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    pub(super) fn require_assigned_statement(
        &mut self,
        conditional: dae::FunctionConditionalBodyView<'dae>,
        value: dae::FunctionValueId<'dae>,
        definition: dae::FunctionDefinitionView<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let declaration = self
            .direct_assertions
            .get(self.next_direct_assertion)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        if !matches!(declaration.message, FunctionAssertionMessage::UnassignedValue(source) if source == value)
            || declaration.provenance.span() != provenance
        {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let states = self
            .assigned_values
            .get(&(conditional.id(), value))
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidProjection { provenance })?;
        let capability = self
            .builder
            .assertion_output(declaration.predicate_output, provenance)?;
        let (condition, leaves) = self
            .builder
            .require_assigned_states(capability, &states, provenance)?;
        let slot = declaration.predicate_output - self.assertion_output_base;
        if self.predicate_values[slot].replace(condition).is_some() {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let value_type = function_value_type(self.view, value, provenance)?;
        self.function_values
            .insert(definition.id(), LoweredValue::fixed(value_type, leaves));
        self.next_direct_assertion += 1;
        Ok(())
    }

    pub(super) fn assigned_branch_value(
        &mut self,
        branch: dae::FunctionBranchView<'dae>,
        value: dae::FunctionValueId<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramAssignedState<'program>>, solve::SolveProgramConstructionError>
    {
        match branch
            .outgoing(value)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
        {
            dae::FunctionAssignedState::Unassigned => {
                let value_type = function_value_type(self.view, value, provenance)?;
                lower_value_type_leaves(self.view, value_type, self.builder.arithmetic())?
                    .into_iter()
                    .map(|value_type| self.builder.absent_assigned_state(value_type, provenance))
                    .collect()
            }
            dae::FunctionAssignedState::Assigned(id) => {
                let definition = self
                    .view
                    .function_definition(id)
                    .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
                let value = self.function_definition_value(definition)?;
                value
                    .leaves
                    .into_iter()
                    .map(|source| self.builder.present_assigned_state(source, provenance))
                    .collect()
            }
            dae::FunctionAssignedState::Conditional { owner, value } => self
                .assigned_values
                .get(&(owner, value))
                .cloned()
                .ok_or(solve::SolveProgramConstructionError::InvalidProjection { provenance }),
        }
    }
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    /// A result field whose state the body carries (#686): its value or
    /// absence leaves the owner as state outputs, unchecked; the caller checks
    /// it where the field is read.
    pub(super) fn carry_assigned_statement(
        &mut self,
        conditional: dae::FunctionConditionalId<'dae>,
        value: dae::FunctionValueId<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let states = self
            .assigned_values
            .get(&(conditional, value))
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidProjection { provenance })?;
        let outputs = self
            .carried_results
            .values
            .iter()
            .find(|(carried, _)| *carried == (conditional, value))
            .map(|(_, outputs)| outputs.clone())
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        if outputs.len() != states.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        for (output, state) in outputs.zip(states) {
            self.builder
                .store_assigned_state(output, state, provenance)?;
        }
        Ok(())
    }
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    /// The checked read of a parameter that may arrive absent (#686): its
    /// value when every state is present, and otherwise the failure of the
    /// read's own assertion, on the path that executes the read.
    pub(super) fn checked_parameter_read(
        &mut self,
        read: dae::ExprId<'dae>,
        parameter: dae::FunctionParameterId<'dae>,
        value_type: dae::ValueTypeId<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let index = *self
            .checked_reads
            .get(&read)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        let declaration = self
            .direct_assertions
            .get(index)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        if !matches!(declaration.message, FunctionAssertionMessage::UnassignedParameter(source) if source == parameter)
        {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let predicate_output = declaration.predicate_output;
        let states = self
            .parameter_states
            .get(&parameter)
            .cloned()
            .ok_or(solve::SolveProgramConstructionError::InvalidProjection { provenance })?;
        let capability = self
            .builder
            .assertion_output(predicate_output, provenance)?;
        let (condition, leaves) = self
            .builder
            .require_assigned_states(capability, &states, provenance)?;
        let slot = predicate_output
            .checked_sub(self.assertion_output_base)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        let settled = self
            .predicate_values
            .get_mut(slot)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        if settled.replace(condition).is_some() {
            return Err(solve::SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        Ok(LoweredValue::fixed(value_type, leaves))
    }
}
