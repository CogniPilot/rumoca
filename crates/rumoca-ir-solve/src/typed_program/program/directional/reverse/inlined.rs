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

/// The deepest chain of calls a reverse form inlines.
pub(super) const MAX_INLINED_CALL_DEPTH: usize = 8;

/// A nested sweep's state between the forward and backward sweeps.
pub(super) struct CallFrame<'program> {
    slots: Vec<ProgramSlot<'program>>,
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
        let available: Vec<_> = arguments
            .iter()
            .map(|argument| !self.unavailable[argument.index()])
            .collect();
        let mut slots = Vec::with_capacity(body.slots().len());
        for slot in body.slots() {
            slots.push(self.builder.declare_slot(
                slot.value_type().clone(),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                slot.provenance(),
            )?);
        }
        if arguments.len() != input_count || slots.len() < input_count + destinations.len() {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        for ((slot, argument), &present) in slots.iter().zip(arguments).zip(&available) {
            if present {
                let value = self.value(*argument, provenance)?;
                self.builder.store(*slot, value, provenance)?;
            }
        }
        let mut nested = ReverseBuilder::new(body, &mut *self.builder, slots.clone(), scope);
        // An argument this sweep has no value for is one the callee has none
        // for either.
        for (index, &present) in available.iter().enumerate() {
            nested.slot_unavailable[index] = !present;
        }
        nested.forward()?;
        let frame = CallFrame {
            slots,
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
            let value = self
                .builder
                .load(frame.slots[input_count + index], provenance)?;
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
}
