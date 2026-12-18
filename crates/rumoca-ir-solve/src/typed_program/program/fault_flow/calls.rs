//! Enter integer helpers with the calling region's proven input intervals.
//! Only their successful returns refine downstream uses. A call itself
//! retains its effects and faults, and no fact is stored on the callee.
use super::{
    Analysis, FaultFlow, SolveIntegerIntervals, SolveOperation as Op, SolveStorageClass,
    slot_intervals, transfer_integer_intervals,
};
use crate::typed_program::integer_interval::scalar_integer_domain;
use crate::{SolvePureCallOwnerId, SolvePureCallTable, TypedProgram};

impl SolvePureCallTable {
    /// Read the intervals of this primal owner with its exact callees linked.
    /// The facts are scoped to this table and never change generic liveness.
    pub fn with_primal_intervals<T>(
        &self,
        owner: SolvePureCallOwnerId,
        read: impl FnOnce(SolveIntegerIntervals<'_>) -> T,
    ) -> Option<T> {
        self.with_primal_intervals_for_inputs(owner, &[], read)
    }

    /// Read a primal owner's interval facts conditional on its supplied scalar
    /// Integer input bounds. The caller must establish those bounds for the
    /// exact invocation before applying any of the resulting facts.
    pub fn with_primal_intervals_for_inputs<T>(
        &self,
        owner: SolvePureCallOwnerId,
        inputs: &[Option<super::SolveIntegerInterval>],
        read: impl FnOnce(SolveIntegerIntervals<'_>) -> T,
    ) -> Option<T> {
        let body = self.owner(owner)?.body();
        if inputs.is_empty() && !has_integer_call(body) {
            return Some(read(body.integer_intervals()));
        }
        let flow = FaultFlow::linked(
            body.operations(),
            body.register_types(),
            body.slots(),
            inputs,
            Some(self),
        );
        Some(read(SolveIntegerIntervals { body, flow: &flow }))
    }
}

fn has_integer_call(body: &TypedProgram) -> bool {
    body.operations().iter().any(|op| match op.operation() {
        Op::Call { destinations, .. } => destinations
            .iter()
            .any(|d| scalar_integer_domain(&body.register_types()[d.index()]).is_some()),
        other => crate::typed_program::target_admission::regions(other)
            .into_iter()
            .any(has_integer_call),
    })
}

impl Analysis<'_> {
    pub(super) fn transfer_call(&mut self, op: &Op) {
        let Op::Call {
            owner,
            arguments,
            destinations,
            ..
        } = op
        else {
            return;
        };
        let Some(callee) = self.calls.and_then(|table| table.owner(*owner)) else {
            return;
        };
        if !destinations
            .iter()
            .any(|&d| self.is_integer(d) && self.is_scalar(d))
        {
            return;
        }
        let body = callee.body();
        // One straight-line transfer, with no expansion of the call graph.
        // Unknown producers (including nested calls) yield no interval.
        let inputs = arguments
            .iter()
            .map(|id| self.intervals[id.index()])
            .collect::<Vec<_>>();
        let mut slots = slot_intervals(body.slots(), &inputs);
        let types = body.register_types();
        let mut registers = vec![None; types.len()];
        for issued in body.operations() {
            transfer_integer_intervals(issued.operation(), types, &mut registers, &mut slots);
        }
        let outputs = body
            .slots()
            .iter()
            .filter(|s| s.storage() == SolveStorageClass::Output);
        for (slot, dst) in outputs.zip(destinations) {
            self.intervals[dst.index()] = slots[slot.id().index()];
        }
    }
}
