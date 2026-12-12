//! Internal optional payload transport, separate from normal function results.

use super::super::status;
use super::{
    CompileError, ProgramLayout, ProgramLowerer, StorageBase, ValueLocation, checked_cells,
    create_tape,
};
use cranelift_codegen::ir::condcodes::IntCC;
use cranelift_codegen::ir::{InstBuilder, Value, types};
use rumoca_ir_solve as solve;

#[derive(Clone)]
pub(super) struct AssignedLocation {
    presence: ValueLocation,
    payload: ValueLocation,
}

pub(super) fn layout(
    value_types: &[solve::SolveValueType],
    base: StorageBase,
    cursor: &mut u32,
) -> Result<Box<[AssignedLocation]>, CompileError> {
    let mut states = Vec::with_capacity(value_types.len());
    for value_type in value_types {
        let presence = ValueLocation {
            base,
            cell: *cursor,
            value_type: solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
        };
        *cursor = checked_cells(*cursor, 1, "assigned-state presence")?;
        let payload = ValueLocation {
            base,
            cell: *cursor,
            value_type: value_type.clone(),
        };
        *cursor = checked_cells(*cursor, value_type.scalar_count(), "assigned-state payload")?;
        states.push(AssignedLocation { presence, payload });
    }
    Ok(states.into_boxed_slice())
}

impl ProgramLayout {
    /// Place certified producers in this branch's private output frame.
    fn private_assigned_region(region: &solve::SolveProgramRegion) -> Result<Self, CompileError> {
        let mut layout = Self::region(region)?;
        for (register, output) in region.body().storage_plan().private_assigned_publications() {
            layout.registers[register] = layout.assigned_outputs[output].payload.clone();
            layout.assigned_payloads_built_in_place[output] = true;
        }
        Ok(layout)
    }
}

impl ProgramLowerer<'_, '_> {
    pub(super) fn lower_assigned_state(
        &mut self,
        operation: &solve::SolveAssignedStateOperation,
    ) -> Result<(), CompileError> {
        use solve::SolveAssignedStateOperation as O;
        let zero = self.builder.ins().iconst(types::I64, 0);
        match operation {
            O::Absent { destination, .. } => {
                let state = self.layout.assigned_states[destination.index()].clone();
                self.store_scalar(&state.presence, zero, zero)
            }
            O::Present {
                destination,
                source,
            } => {
                let state = self.layout.assigned_states[destination.index()].clone();
                let source = self.register(*source)?.clone();
                self.copy(&source, &state.payload)?;
                let one = self.builder.ins().iconst(types::I64, 1);
                self.store_scalar(&state.presence, zero, one)
            }
            O::Input { destination, input } => {
                let source = self.layout.assigned_inputs[*input].clone();
                let destination = self.layout.assigned_states[destination.index()].clone();
                self.copy_assigned(&source, &destination)
            }
            O::Output { output, source } => {
                let source = self.layout.assigned_states[source.index()].clone();
                let destination = self.layout.assigned_outputs[*output].clone();
                if self.layout.assigned_payloads_built_in_place[*output] {
                    self.copy(&source.presence, &destination.presence)
                } else {
                    self.copy_assigned(&source, &destination)
                }
            }
            O::IsPresent {
                destination,
                source,
            } => {
                let source = self.layout.assigned_states[source.index()].presence.clone();
                let destination = self.register(*destination)?.clone();
                self.copy(&source, &destination)
            }
            O::AllPresent {
                destination,
                sources,
            } => {
                let mut present = self.builder.ins().iconst(types::I64, 1);
                for source in sources {
                    let source = self.layout.assigned_states[source.index()].presence.clone();
                    let value = self.load_scalar(&source, zero)?;
                    present = self.builder.ins().band(present, value);
                }
                let destination = self.register(*destination)?.clone();
                self.store_scalar(&destination, zero, present)
            }
            O::ProjectChecked {
                destination,
                source,
                ..
            } => {
                let state = self.layout.assigned_states[source.index()].clone();
                let destination = self.register(*destination)?.clone();
                if self.observation.is_some() {
                    // The observation form stopped at the failed presence check.
                    return self.copy(&state.payload, &destination);
                }
                // A value form publishes the neutral value of a read its presence
                // check proved absent, never the cells' earlier contents; the
                // scheduled assertion owner raises the authored failure.
                let zero = self.builder.ins().iconst(types::I64, 0);
                let present = self.load_scalar(&state.presence, zero)?;
                let neutral = self.scalar_constant(&solve::SolveValue::inactive_assertion_message(
                    destination.value_type.element_type(),
                ));
                self.for_each_element(destination.value_type.scalar_count(), |this, index| {
                    let payload = this.load_scalar(&state.payload, index)?;
                    let value = this.builder.ins().select(present, payload, neutral);
                    this.store_scalar(&destination, index, value)
                })
            }
        }
    }

    fn copy_assigned(
        &mut self,
        source: &AssignedLocation,
        destination: &AssignedLocation,
    ) -> Result<(), CompileError> {
        self.copy_assigned_between(
            source,
            destination,
            self.base(&source.presence)?,
            self.base(&destination.presence)?,
        )
    }

    pub(super) fn lower_assigned_conditional(
        &mut self,
        conditional: &solve::SolveAssignedConditional,
    ) -> Result<(), CompileError> {
        let normal_inputs =
            self.register_cell_count(conditional.captures(), "assigned captures")?;
        let normal_outputs =
            self.register_cell_count(conditional.destinations(), "assigned results")?;
        let mut input_cells = normal_inputs;
        let input_states = layout(
            conditional.if_true().body().assigned_state_inputs(),
            StorageBase::Input,
            &mut input_cells,
        )?;
        let mut output_cells = normal_outputs;
        let output_states = layout(
            conditional.if_true().body().assigned_state_outputs(),
            StorageBase::Output,
            &mut output_cells,
        )?;
        let input = create_tape(self.builder, self.pointer_type, input_cells)?;
        let output = create_tape(self.builder, self.pointer_type, output_cells)?;
        self.pack_registers(conditional.captures(), input)?;
        for (source, destination) in conditional.state_captures().iter().zip(&input_states) {
            let source = self.layout.assigned_states[source.index()].clone();
            self.copy_assigned_to(&source, destination, input)?;
        }
        let condition = self.register(conditional.condition())?.clone();
        let zero = self.builder.ins().iconst(types::I64, 0);
        let condition = self.load_scalar(&condition, zero)?;
        let selected = self.builder.ins().icmp_imm(IntCC::NotEqual, condition, 0);
        let yes = self.builder.create_block();
        let no = self.builder.create_block();
        let join = self.builder.create_block();
        self.builder.ins().brif(selected, yes, &[], no, &[]);
        self.builder.switch_to_block(yes);
        self.builder.seal_block(yes);
        self.lower_private_assigned_arm(conditional.if_true(), input, output)?;
        self.builder.ins().jump(join, &[]);
        self.builder.switch_to_block(no);
        self.builder.seal_block(no);
        self.lower_private_assigned_arm(conditional.if_false(), input, output)?;
        self.builder.ins().jump(join, &[]);
        self.builder.switch_to_block(join);
        self.builder.seal_block(join);
        self.unpack_registers(output, conditional.destinations())?;
        for (source, destination) in output_states.iter().zip(conditional.state_destinations()) {
            let destination = self.layout.assigned_states[destination.index()].clone();
            self.copy_assigned_between(
                source,
                &destination,
                output,
                self.base(&destination.presence)?,
            )?;
        }
        Ok(())
    }

    fn lower_private_assigned_arm(
        &mut self,
        region: &solve::SolveProgramRegion,
        input: Value,
        output: Value,
    ) -> Result<(), CompileError> {
        let layout = ProgramLayout::private_assigned_region(region)?;
        self.lower_placed_region(region, &layout, (input, output), (None, None))
    }

    pub(super) fn pack_assigned_inputs(
        &mut self,
        captures: &[solve::SolveAssignedStateId],
        input_types: &[solve::SolveValueType],
        pointer: Value,
        start: u32,
    ) -> Result<(), CompileError> {
        let mut cursor = start;
        let locations = layout(input_types, StorageBase::Input, &mut cursor)?;
        for (source, destination) in captures.iter().zip(&locations) {
            let source = self.layout.assigned_states[source.index()].clone();
            self.copy_assigned_to(&source, destination, pointer)?;
        }
        Ok(())
    }

    pub(super) fn copy_frame_cells(
        &mut self,
        source: Value,
        destination: Value,
        count: u32,
    ) -> Result<(), CompileError> {
        crate::expansion::moved(
            u64::from(count),
            "assigned-frame-copy",
            std::ptr::from_ref(&*self.builder.func) as usize,
        );
        self.for_each_element(count, |this, index| {
            let from = this.cell_address(source, 0, index);
            let to = this.cell_address(destination, 0, index);
            let value = this.builder.ins().load(types::I64, this.flags, from, 0);
            this.builder.ins().store(this.flags, value, to, 0);
            Ok(())
        })
    }

    pub(super) fn assigned_input_cells(
        &self,
        types: &[solve::SolveValueType],
        start: u32,
    ) -> Result<u32, CompileError> {
        types.iter().try_fold(start, |cursor, value_type| {
            let cursor = checked_cells(cursor, 1, "assigned capture presence")?;
            checked_cells(
                cursor,
                value_type.scalar_count(),
                "assigned capture payload",
            )
        })
    }

    fn copy_assigned_to(
        &mut self,
        source: &AssignedLocation,
        destination: &AssignedLocation,
        pointer: Value,
    ) -> Result<(), CompileError> {
        self.copy_assigned_between(source, destination, self.base(&source.presence)?, pointer)
    }

    fn copy_assigned_between(
        &mut self,
        source: &AssignedLocation,
        destination: &AssignedLocation,
        source_base: Value,
        destination_base: Value,
    ) -> Result<(), CompileError> {
        let zero = self.builder.ins().iconst(types::I64, 0);
        let flag = self.load_scalar_from(&source.presence, source_base, zero)?;
        self.store_scalar_to(&destination.presence, destination_base, zero, flag)?;
        let present = self.builder.ins().icmp_imm(IntCC::NotEqual, flag, 0);
        let copy = self.builder.create_block();
        let done = self.builder.create_block();
        self.builder.ins().brif(present, copy, &[], done, &[]);
        self.builder.switch_to_block(copy);
        self.builder.seal_block(copy);
        self.copy_between_bases(
            &source.payload,
            &destination.payload,
            source_base,
            destination_base,
        )?;
        self.builder.ins().jump(done, &[]);
        self.builder.switch_to_block(done);
        self.builder.seal_block(done);
        Ok(())
    }
}

impl ProgramLowerer<'_, '_> {
    /// A call that hands its owner assigned states and receives the states it
    /// returns (#686). The callee lays its assigned inputs out after its value
    /// inputs and its assigned outputs after its value outputs, each a presence
    /// cell then the payload, so the caller packs and unpacks state cells in
    /// its own input and output tapes: they cross by pointer into this frame,
    /// never through a widened return.
    pub(super) fn lower_call_with_states(
        &mut self,
        owner: solve::SolvePureCallOwnerId,
        (arguments, state_arguments): (&[solve::SolveRegisterId], &[solve::SolveAssignedStateId]),
        (destinations, state_destinations): (
            &[solve::SolveRegisterId],
            &[solve::SolveAssignedStateId],
        ),
        forwarding: &[solve::SolveAssertionForwarding],
    ) -> Result<(), CompileError> {
        let sources = state_arguments
            .iter()
            .map(|state| self.state_location(*state))
            .collect::<Result<Vec<_>, _>>()?;
        let targets = state_destinations
            .iter()
            .map(|state| self.state_location(*state))
            .collect::<Result<Vec<_>, _>>()?;
        let value_inputs = self.register_cell_count(arguments, "nested typed input")?;
        let (input_states, input_cells) =
            tape_states(&sources, value_inputs, "nested assigned-state input")?;
        let value_outputs = self.register_cell_count(destinations, "nested typed output")?;
        let (output_states, output_cells) =
            tape_states(&targets, value_outputs, "nested assigned-state output")?;
        let input = create_tape(self.builder, self.pointer_type, input_cells)?;
        self.pack_registers(arguments, input)?;
        for (source, packed) in sources.iter().zip(&input_states) {
            let source_base = self.base(&source.presence)?;
            self.copy_assigned_between(source, packed, source_base, input)?;
        }
        let output = create_tape(self.builder, self.pointer_type, output_cells)?;
        // The same far helper call every owner call emits (a colocated call
        // can overflow the 32-bit displacement in a large module, #683).
        let status = self.emit_owner_call_on(owner, input, value_inputs, output)?;
        if self.observation.is_some() {
            self.observe_status(status, destinations, forwarding, output)?;
        } else {
            status::propagate(self.builder, status);
        }
        self.unpack_registers(output, destinations)?;
        for (returned, target) in output_states.iter().zip(&targets) {
            let target_base = self.base(&target.presence)?;
            self.copy_assigned_between(returned, target, output, target_base)?;
        }
        Ok(())
    }

    fn state_location(
        &self,
        state: solve::SolveAssignedStateId,
    ) -> Result<AssignedLocation, CompileError> {
        self.layout
            .assigned_states
            .get(state.index())
            .cloned()
            .ok_or_else(|| CompileError::Backend("assigned state has no issued home".into()))
    }
}

/// Where `states` sit in a call tape after `start` value cells, and the tape's
/// total width.
fn tape_states(
    states: &[AssignedLocation],
    start: u32,
    context: &str,
) -> Result<(Vec<AssignedLocation>, u32), CompileError> {
    let mut cursor = start;
    let mut placed = Vec::with_capacity(states.len());
    for state in states {
        let presence = ValueLocation {
            base: StorageBase::Tape,
            cell: cursor,
            value_type: state.presence.value_type.clone(),
        };
        cursor = checked_cells(cursor, 1, context)?;
        let payload = ValueLocation {
            base: StorageBase::Tape,
            cell: cursor,
            value_type: state.payload.value_type.clone(),
        };
        cursor = checked_cells(cursor, state.payload.value_type.scalar_count(), context)?;
        placed.push(AssignedLocation { presence, payload });
    }
    Ok((placed, cursor))
}

/// The cells an assigned-state interface occupies in a call tape: a presence
/// cell and the payload for each state.
pub(super) fn interface_cells(value_types: &[solve::SolveValueType]) -> Result<u32, CompileError> {
    value_types.iter().try_fold(0u32, |cells, value_type| {
        let cells = checked_cells(cells, 1, "assigned-state interface")?;
        checked_cells(cells, value_type.scalar_count(), "assigned-state interface")
    })
}
