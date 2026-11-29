//! A transition can keep an updated value in the calling fold's private
//! carry. Trace the value from its sole output store to the matching input.
//! Only single-use versions and a single view of the input may participate.
//! A nested fold consumes that same version through exactly one entry.

use super::{RegisterUses, SolveOperation, SolveRegisterId, TypedProgram, input};
use crate::SolveSlotId;

pub(super) fn registers(
    program: &TypedProgram,
    uses: &RegisterUses,
    mut result: SolveRegisterId,
    mut consumer: usize,
    inputs: &[usize],
) -> Option<Vec<usize>> {
    let mut registers = Vec::new();
    let mut has_nested_fold = false;
    loop {
        if !uses.only_used_at(result, consumer) {
            return None;
        }
        let producer = uses.producer(result, consumer)?;
        let operation = program.operations()[producer].operation();
        let previous = match operation {
            SolveOperation::UpdateElement { aggregate, .. }
            | SolveOperation::UpdateSlice { aggregate, .. }
            | SolveOperation::UpdateView { aggregate, .. } => *aggregate,
            SolveOperation::Fold {
                initial,
                destinations,
                ..
            } => {
                has_nested_fold = true;
                let carry = destinations
                    .iter()
                    .position(|candidate| *candidate == result)?;
                initial[carry]
            }
            SolveOperation::Load { slot, .. } => {
                let matching_input =
                    input(program, result).is_some_and(|arg| inputs.contains(&arg));
                return (has_nested_fold && matching_input && sole_view(program, *slot, result))
                    .then_some(registers);
            }
            _ => return None,
        };
        registers.push(result.index());
        result = previous;
        consumer = producer;
    }
}

fn sole_view(program: &TypedProgram, slot: SolveSlotId, register: SolveRegisterId) -> bool {
    !program.operations().iter().any(|issued| {
        matches!(issued.operation(), SolveOperation::Load {
            slot: other_slot, destination,
        } if *other_slot == slot && *destination != register)
    })
}
