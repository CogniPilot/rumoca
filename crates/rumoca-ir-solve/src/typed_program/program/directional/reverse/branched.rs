//! Conditionals in a reverse body: the taken arm pulls back, recomputed.
//!
//! An arm's intermediate values live inside its region, so the backward
//! sweep is a second conditional on the same condition. Each of its arms
//! recomputes the primal arm from the captures, seeds the arm's outputs with
//! the destinations' adjoints, pulls the arm back, and returns the Real
//! captures' adjoints. At the branch point this is the taken arm's partial,
//! never a blend, as in the directional form.
//!
//! A capture this sweep has no value for (a fold's carry) has none in the
//! arms either; the condition itself must have one.

use super::*;

/// One two-armed conditional, as the operation states it.
pub(super) struct Branch<'a> {
    pub(super) condition: SolveRegisterId,
    pub(super) captures: &'a [SolveRegisterId],
    pub(super) destinations: &'a [SolveRegisterId],
    pub(super) arms: [&'a SolveProgramRegion; 2],
}

impl<'a> Branch<'a> {
    /// The conditional `operation` states, if it has no `elseif` arm.
    pub(super) fn of(operation: &'a SolveOperation) -> Option<Self> {
        let SolveOperation::Conditional {
            condition,
            captures,
            destinations,
            if_true,
            else_ifs,
            otherwise,
        } = operation
        else {
            return None;
        };
        else_ifs.is_empty().then_some(Self {
            condition: *condition,
            captures,
            destinations,
            arms: [if_true, otherwise],
        })
    }
}

impl<'program> ReverseBuilder<'_, 'program> {
    /// The forward sweep of a conditional: the conditional again, its arms
    /// replayed.
    pub(super) fn replay_branch(
        &mut self,
        branch: &Branch<'_>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let condition = self.value(branch.condition, provenance)?;
        let captures = self.values_of(branch.captures, provenance)?;
        let output_types = branch.arms[0].outputs().to_vec();
        let scope = self.scope;
        let [if_true, otherwise] = branch.arms;
        let values = self.builder.conditional(
            condition,
            &captures,
            output_types,
            provenance,
            |builder, inputs, outputs| {
                let inputs: Vec<_> = inputs.iter().copied().map(Some).collect();
                ReverseBuilder::region(if_true, builder, &inputs, outputs, scope)?.forward()
            },
            |builder, inputs, outputs| {
                let inputs: Vec<_> = inputs.iter().copied().map(Some).collect();
                ReverseBuilder::region(otherwise, builder, &inputs, outputs, scope)?.forward()
            },
        )?;
        for (destination, value) in branch.destinations.iter().zip(values) {
            self.set(*destination, value, provenance)?;
        }
        Ok(())
    }

    /// The backward sweep of a conditional (see the module documentation).
    pub(super) fn pull_back_branch(
        &mut self,
        branch: &Branch<'_>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let real_destinations: Vec<usize> = (0..branch.destinations.len())
            .filter(|&index| self.adjoints[branch.destinations[index].index()].is_some())
            .collect();
        let real_captures: Vec<usize> = (0..branch.captures.len())
            .filter(|&index| {
                let capture = branch.captures[index];
                is_real(&self.type_of(capture)) && self.active[capture.index()]
            })
            .collect();
        if real_destinations.is_empty() || real_captures.is_empty() {
            return Ok(());
        }
        let condition = self.value(branch.condition, provenance)?;
        let guard = self.current_guard
            || real_destinations
                .iter()
                .any(|&index| self.guarded[branch.destinations[index].index()]);
        let present = self.present_values(branch.captures, provenance)?;
        let mut captures: Vec<_> = present.iter().flatten().copied().collect();
        let capture_count = captures.len();
        for &index in &real_destinations {
            let destination = branch.destinations[index];
            captures.extend(self.adjoints[destination.index()].take());
        }
        let output_types: Vec<_> = real_captures
            .iter()
            .map(|&index| self.type_of(branch.captures[index]))
            .collect();
        let scope = self.scope;
        let pass = ArmPullback {
            present: &present,
            destinations: &real_destinations,
            captures: &real_captures,
            capture_count,
            guard,
            scope,
        };
        let [if_true, otherwise] = branch.arms;
        let totals = self.builder.conditional(
            condition,
            &captures,
            output_types,
            provenance,
            |builder, inputs, outputs| pass.build(if_true, builder, inputs, outputs, provenance),
            |builder, inputs, outputs| pass.build(otherwise, builder, inputs, outputs, provenance),
        )?;
        self.current_guard = guard
            || branch
                .arms
                .iter()
                .any(|arm| tensor::contains_select(arm.body(), scope.callees));
        for (&index, total) in real_captures.iter().zip(totals) {
            self.accumulate(branch.captures[index], total, provenance)?;
        }
        Ok(())
    }
}

/// The pullback of one arm, inside the backward conditional.
struct ArmPullback<'a, 'program> {
    present: &'a [Option<ProgramRegister<'program>>],
    /// The destinations with an adjoint, captured after the present values.
    destinations: &'a [usize],
    /// The Real captures, whose adjoints are the outputs.
    captures: &'a [usize],
    capture_count: usize,
    guard: bool,
    scope: Scope<'a>,
}

impl ArmPullback<'_, '_> {
    fn build<'region>(
        &self,
        arm: &SolveProgramRegion,
        builder: &mut TypedProgramBuilder<'region>,
        inputs: &[ProgramSlot<'region>],
        outputs: &[ProgramSlot<'region>],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let arm_inputs = present_inputs(self.present, &inputs[..self.capture_count]);
        let mut arm_outputs = Vec::with_capacity(arm.outputs().len());
        for output in arm.outputs() {
            arm_outputs.push(builder.declare_slot(
                output.clone(),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                provenance,
            )?);
        }
        let mut sweep =
            ReverseBuilder::region(arm, builder, &arm_inputs, &arm_outputs, self.scope)?;
        sweep.forward()?;
        let first_output = arm.inputs().len();
        for (position, &index) in self.destinations.iter().enumerate() {
            let adjoint = sweep
                .builder
                .load(inputs[self.capture_count + position], provenance)?;
            sweep.slot_adjoints[first_output + index] = Some(adjoint);
            sweep.slot_guarded[first_output + index] = self.guard;
        }
        sweep.backward()?;
        for (position, &index) in self.captures.iter().enumerate() {
            let adjoint = match sweep.slot_adjoints[index] {
                Some(adjoint) => adjoint,
                None => sweep.zero(&arm.inputs()[index], provenance)?,
            };
            sweep
                .builder
                .store(outputs[position], adjoint, provenance)?;
        }
        Ok(())
    }
}
