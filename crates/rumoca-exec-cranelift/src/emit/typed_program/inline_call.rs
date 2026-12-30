//! Calls lowered in place of the call: the callee's body runs on the
//! caller's argument and destination cells (see [`super::placement`]).

use super::*;

impl ProgramLowerer<'_, '_> {
    /// Lower `callee`'s body here with its inputs placed on the arguments and
    /// its outputs on the destinations when that placement is sound; otherwise
    /// it writes a private tape unpacked afterwards, as a call does.
    pub(super) fn lower_inline_call(
        &mut self,
        callee: &solve::SolvePureCallOwner,
        arguments: &[solve::SolveRegisterId],
        destinations: &[solve::SolveRegisterId],
        bindings: &[solve::SolveBooleanInput],
    ) -> Result<(), CompileError> {
        let bound = self.bound_body(callee, bindings);
        let program = bound.as_deref().unwrap_or_else(|| callee.body());
        let shape = placement::Shape {
            body: program,
            inputs: arguments.len(),
            outputs: destinations.len(),
        };
        let inputs = self.placed_slots(arguments)?;
        let outputs = self.placed_slots(destinations)?;
        let input_cells = placement::slot_cells(&inputs);
        let output_cells = placement::slot_cells(&outputs);
        let mut layout = ProgramLayout::new(
            program,
            (shape.inputs, shape.outputs),
            IssuedHomes::of(program),
        )?;
        placement::relocate_updates_onto_placed(shape, &mut layout, &input_cells, &output_cells);
        let mut direct = placement::placement_is_safe(shape, &layout, &input_cells, &output_cells)?;
        if !direct {
            layout = ProgramLayout::new(
                program,
                (shape.inputs, shape.outputs),
                IssuedHomes::of(program),
            )?;
            direct = placement::placement_is_safe(shape, &layout, &input_cells, &output_cells)?;
        }
        let output_tape = if direct {
            None
        } else {
            let cells = self.register_cell_count(destinations, "inline call results")?;
            Some(create_tape(self.builder, self.pointer_type, cells)?)
        };
        let tape = create_tape(self.builder, self.pointer_type, layout.tape_cells)?;
        let table = self.table;
        let callee_faults = table
            .map(|table| table.trial_fault_codes(callee))
            .unwrap_or_default();
        let mut nested = ProgramLowerer {
            scalar_values: vec![None; layout.registers.len()],
            scalar_forwarding: None,
            emission: self.emission,
            builder: self.builder,
            module: self.module,
            math: self.math,
            pointer_type: self.pointer_type,
            input: self.tape,
            output: output_tape.unwrap_or(self.tape),
            tape,
            layout: &layout,
            outputs: callee.outputs(),
            functions: self.functions,
            recursive_calls: None,
            flags: self.flags,
            observation: None,
            intervals: program.integer_intervals(),
            ordinal: 0,
            input_placement: Some(inputs),
            output_placement: if direct { Some(outputs) } else { None },
            issued_fold_carry: Vec::new(),
            table,
            trial_faults: &callee_faults,
            trial_fault_owner: None,
            observation_records: self.observation_records,
            inline_depth: self.inline_depth + 1,
            bound_bodies: self.bound_bodies,
        };
        nested.lower()?;
        if let Some(output_tape) = output_tape {
            self.unpack_registers(output_tape, destinations)?;
        }
        Ok(())
    }

    fn bound_body(
        &mut self,
        callee: &solve::SolvePureCallOwner,
        bindings: &[solve::SolveBooleanInput],
    ) -> Option<Arc<solve::TypedProgram>> {
        if bindings.is_empty() {
            return None;
        }
        let key = (callee.id().index(), bindings.to_vec());
        match self.bound_bodies.entry(key) {
            std::collections::btree_map::Entry::Occupied(entry) => Some(Arc::clone(entry.get())),
            std::collections::btree_map::Entry::Vacant(entry) => {
                let body = Arc::new(callee.body().bind_boolean_inputs(bindings)?);
                entry.insert(Arc::clone(&body));
                Some(body)
            }
        }
    }
}

/// Count both sides of a branch against one code size limit. A map or fold
/// can do unbounded work relative to its instruction count. Keep it at the
/// shared entry where equal inputs can reuse the complete checked result.
struct InlineBudget(usize);

impl solve::SolveVisitor for InlineBudget {
    type Error = ();

    fn visit_typed_operation(
        &mut self,
        _program: &solve::TypedProgram,
        _index: usize,
        issued: &solve::SolveSpannedOperation,
    ) -> Result<(), Self::Error> {
        use solve::SolveOperation as Op;
        match issued.operation() {
            Op::Map { .. }
            | Op::Fold { .. }
            | Op::CheckAssertion { .. }
            | Op::AssignedState { .. }
            | Op::AssignedConditional { .. } => Err(()),
            _ => {
                self.0 = self.0.checked_sub(1).ok_or(())?;
                Ok(())
            }
        }
    }
}

pub(super) fn fits_inline_budget(program: &solve::TypedProgram, limit: usize) -> bool {
    solve::walk_typed_program(&mut InlineBudget(limit), program).is_ok()
}

/// The callee of a call that is lowered in place of the call: a
/// non-recursive owner that publishes no predicates and asserts nothing,
/// below a size that keeps the caller's code bounded.
pub(super) fn inline_callee<'t>(
    table: &'t solve::SolvePureCallTable,
    owner: solve::SolvePureCallOwnerId,
    arguments: &[solve::SolveRegisterId],
    destinations: &[solve::SolveRegisterId],
) -> Option<&'t solve::SolvePureCallOwner> {
    if table.recursive_group(owner).is_some() {
        return None;
    }
    let callee = table.owner(owner)?;
    let body = callee.body();
    (!publishes_predicates(callee)
        && fits_inline_budget(body, 4000)
        && body.assigned_state_inputs().is_empty()
        && body.assigned_state_outputs().is_empty()
        && callee.inputs().len() == arguments.len()
        && callee.outputs().len() == destinations.len())
    .then_some(callee)
}
