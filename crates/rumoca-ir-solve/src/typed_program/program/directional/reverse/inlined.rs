//! Calls in a reverse body: the callee's body is inlined.
//!
//! A reverse body needs a callee's primal in the forward sweep and its
//! adjoint in the backward sweep. Instead of a second call form, the callee's
//! body is replayed in place as a nested sweep whose registers are kept, and
//! the backward sweep resumes that nested sweep from the call's cotangents.
//! Nothing is recomputed, and no new operation is issued, so every printer
//! that prints the primal operations prints the reverse form.
//!
//! A callee precedes its callers in the table, so inlining terminates;
//! [`MAX_INLINED_CALL_DEPTH`] bounds the code it adds.

use super::*;
use crate::typed_program::program::register_uses::RegisterUses;

/// The deepest chain of calls a reverse form inlines.
pub(super) const MAX_INLINED_CALL_DEPTH: usize = 8;

/// An owner or region exposes slots at its ABI. A call replayed inside the
/// same SSA body has no such boundary. Track the register bound by the last
/// store instead of materializing each tensor argument and result twice.
/// Later assignments only replace the binding. Previously read registers
/// remain live until their last use, including uses by the reverse sweep.
pub(super) enum ReplaySlots<'program> {
    Region(Vec<ProgramSlot<'program>>),
    Inline(Vec<Option<ProgramRegister<'program>>>),
}

impl<'program> ReplaySlots<'program> {
    pub(super) fn read(
        &self,
        builder: &mut TypedProgramBuilder<'program>,
        slot: usize,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        match self {
            Self::Region(slots) => builder.load(slots[slot], provenance),
            Self::Inline(bindings) => bindings[slot]
                .ok_or(SolveProgramConstructionError::UninitializedSlot { provenance }),
        }
    }

    pub(super) fn write(
        &mut self,
        builder: &mut TypedProgramBuilder<'program>,
        primal: &TypedProgram,
        slot: usize,
        value: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        match self {
            Self::Region(slots) => builder.store(slots[slot], value, provenance),
            Self::Inline(bindings) => {
                if builder.register_type(value, provenance)? != primal.slots()[slot].value_type() {
                    return Err(SolveProgramConstructionError::TypeMismatch { provenance });
                }
                bindings[slot] = Some(value);
                Ok(())
            }
        }
    }
}

/// A nested sweep's state between the forward and backward sweeps.
pub(super) struct CallFrame<'program> {
    slots: ReplaySlots<'program>,
    values: Vec<Option<ProgramRegister<'program>>>,
    unavailable: Vec<bool>,
    slot_unavailable: Vec<bool>,
    frames: HashMap<usize, CallFrame<'program>>,
}

impl<'program> ReverseBuilder<'_, 'program> {
    /// The forward sweep of a call: the callee's body, replayed in place.
    pub(super) fn replay_call(
        &mut self,
        owner: SolvePureCallOwnerId,
        arguments: &[SolveRegisterId],
        destinations: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let scope = self.scope;
        let callee = scope
            .callees
            .get(owner.index() as usize)
            .ok_or(SolveProgramConstructionError::UnknownCallOwner { provenance })?;
        let body = callee.body();
        let input_count = callee.inputs().len();
        let first = destinations
            .first()
            .ok_or(SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        if arguments.len() != input_count || body.slots().len() < input_count + destinations.len() {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        let mut bindings = self.present_values(arguments, provenance)?;
        bindings.resize(body.slots().len(), None);
        let mut nested = ReverseBuilder::new(
            body,
            &mut *self.builder,
            ReplaySlots::Inline(bindings),
            scope,
        );
        for (index, arg) in arguments.iter().enumerate() {
            nested.slot_unavailable[index] = self.unavailable[arg.index()];
        }
        nested.forward()?;
        let frame = CallFrame {
            slots: nested.slots,
            values: nested.values,
            unavailable: nested.unavailable,
            slot_unavailable: nested.slot_unavailable,
            frames: nested.frames,
        };
        for (index, destination) in destinations.iter().enumerate() {
            if frame.slot_unavailable[input_count + index] {
                self.unavailable[destination.index()] = true;
                continue;
            }
            let value = frame
                .slots
                .read(self.builder, input_count + index, provenance)?;
            self.set(*destination, value, provenance)?;
        }
        self.frames.insert(first.index(), frame);
        Ok(())
    }

    /// The backward sweep of a call: the nested sweep, resumed from the
    /// destinations' adjoints, gives the arguments' adjoints.
    pub(super) fn pull_back_call(
        &mut self,
        owner: SolvePureCallOwnerId,
        arguments: &[SolveRegisterId],
        destinations: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let first = destinations
            .first()
            .ok_or(SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        let frame = self
            .frames
            .remove(&first.index())
            .ok_or(SolveProgramConstructionError::InvalidRegion { provenance })?;
        let seeds: Vec<_> = destinations
            .iter()
            .map(|destination| self.adjoints[destination.index()])
            .collect();
        if seeds.iter().all(Option::is_none) {
            return Ok(());
        }
        let guard = destinations
            .iter()
            .any(|destination| self.guarded[destination.index()]);
        let scope = self.scope;
        let callee = scope
            .callees
            .get(owner.index() as usize)
            .ok_or(SolveProgramConstructionError::UnknownCallOwner { provenance })?;
        let input_count = callee.inputs().len();
        let mut nested = ReverseBuilder::new(callee.body(), &mut *self.builder, frame.slots, scope);
        nested.values = frame.values;
        nested.unavailable = frame.unavailable;
        nested.slot_unavailable = frame.slot_unavailable;
        nested.frames = frame.frames;
        for (index, seed) in seeds.into_iter().enumerate() {
            nested.slot_adjoints[input_count + index] = seed;
            nested.slot_guarded[input_count + index] = guard;
        }
        if !self.zero_carries.is_empty() {
            nested.seed_projections(arguments, &mut self.adjoints, &self.zero_carries);
        }
        nested.backward()?;
        let adjoints = nested.slot_adjoints[..input_count].to_vec();
        self.current_guard = guard || tensor::contains_select(callee.body(), scope.callees);
        for (argument, adjoint) in arguments.iter().zip(adjoints) {
            if let Some(adjoint) = adjoint
                && is_real(&self.type_of(*argument))
            {
                self.accumulate(*argument, adjoint, provenance)?;
            }
        }
        Ok(())
    }

    /// Hand the caller's running adjoint to a callee that only gathers one
    /// slice. The projection pullback then updates the existing slice, so a
    /// reverse map can return a sparse fold edit across a call boundary.
    /// Multiple reads must finish their local sum before the caller adds it.
    fn seed_projections(
        &mut self,
        arguments: &[SolveRegisterId],
        adjoints: &mut [Option<ProgramRegister<'program>>],
        carries: &[ProgramRegister<'program>],
    ) {
        let mut uses = None;
        for (input, &argument) in arguments.iter().enumerate() {
            let index = argument.index();
            if !adjoints[index].is_some_and(|adjoint| carries.contains(&adjoint))
                || arguments[..input].contains(&argument)
            {
                continue;
            }
            let uses = uses.get_or_insert_with(|| RegisterUses::for_program(self.primal));
            if only_projection(self.primal, input, uses) {
                self.slot_adjoints[input] = adjoints[index].take();
            }
        }
    }
}

/// A single immutable load with exactly one projecting consumer.
fn only_projection(program: &TypedProgram, input: usize, uses: &RegisterUses) -> bool {
    let mut loaded = None;
    for op in program.operations() {
        match op.operation() {
            SolveOperation::Load { slot, destination } if slot.index() == input => {
                if loaded.replace(*destination).is_some() {
                    return false;
                }
            }
            SolveOperation::Store { slot, .. } if slot.index() == input => return false,
            _ => {}
        }
    }
    let Some(register) = loaded else { return false };
    let &[reader] = uses.readers(register) else {
        return false;
    };
    matches!(program.operations()[reader].operation(),
        SolveOperation::ProjectView { aggregate, .. }
        | SolveOperation::ProjectSlice { aggregate, .. }
        | SolveOperation::ProjectElement { aggregate, .. }
        | SolveOperation::ProjectElementDynamic { aggregate, .. }
        if *aggregate == register
    )
}
