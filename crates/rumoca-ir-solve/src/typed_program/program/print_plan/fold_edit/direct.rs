//! A transition can keep an updated value in the calling fold's private
//! carry. Trace the value from its sole output store to the matching input.
//! The chain may consume only the last read of a version. Earlier reads may
//! finish before the write, and a nested fold consumes that same version
//! through exactly one entry. A conditional can forward that storage when
//! both lazy arms trace their result to the same caller register.

use super::{
    Change, FoldEdit, OutputWrite, RegisterUses, SolveOperation, SolveRegisterId,
    SolveSlotPlacement, TypedProgram, input,
};
use crate::SolveSlotId;
use serde::Serialize;

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct Trace {
    registers: Vec<usize>,
    conditionals: Vec<Conditional>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct Conditional {
    operation: usize,
    yes: FoldEdit,
    no: FoldEdit,
}

pub(super) fn trace(
    program: &TypedProgram,
    uses: &RegisterUses,
    mut result: SolveRegisterId,
    mut consumer: usize,
) -> Option<(usize, Trace)> {
    let mut trace = Trace {
        registers: Vec::new(),
        conditionals: Vec::new(),
    };
    let mut repeated_capture = false;
    loop {
        if program.storage_plan().fusion().last_reads()[result.index()] != Some(consumer)
            || (!repeated_capture && !uses.consumed_at(result, consumer))
        {
            return None;
        }
        let producer = uses.producer(result, consumer)?;
        let operation = program.operations()[producer].operation();
        repeated_capture = false;
        let previous = match operation {
            SolveOperation::UpdateElement { aggregate, .. }
            | SolveOperation::UpdateSlice { aggregate, .. }
            | SolveOperation::UpdateView { aggregate, .. } => *aggregate,
            SolveOperation::Fold {
                initial,
                destinations,
                ..
            } => {
                let carry = destinations
                    .iter()
                    .position(|candidate| *candidate == result)?;
                initial[carry]
            }
            SolveOperation::Conditional {
                destinations,
                captures,
                if_true,
                if_false,
                ..
            } => {
                let output = destinations
                    .iter()
                    .position(|&candidate| candidate == result)?;
                let (yes_input, yes) = arm(if_true.body(), output, captures)?;
                let (no_input, no) = arm(if_false.body(), output, captures)?;
                if yes_input != no_input {
                    return None;
                }
                trace.conditionals.push(Conditional {
                    operation: producer,
                    yes,
                    no,
                });
                repeated_capture = true;
                yes_input
            }
            SolveOperation::Load { slot, .. } => {
                let argument = input(program, result)?;
                return (!trace.registers.is_empty() && sole_view(program, *slot, result))
                    .then_some((argument, trace));
            }
            _ => return None,
        };
        trace.registers.push(result.index());
        result = previous;
        consumer = producer;
    }
}

fn arm(
    program: &TypedProgram,
    output: usize,
    captures: &[SolveRegisterId],
) -> Option<(SolveRegisterId, FoldEdit)> {
    let uses = RegisterUses::for_program(program);
    let write = OutputWrite::find(program, &uses, output)?;
    // Forwarding an input does not write it, so it is safe even when the
    // branch reads it again for another output after this store.
    if let Some(argument) = input(program, write.result) {
        return Some((*captures.get(argument)?, write.edit(Change::Unchanged)));
    }
    let (argument, trace) = trace(program, &uses, write.result, write.store)?;
    let source = *captures.get(argument)?;
    // Source lowering may give separate capture slots to a branch's reads
    // and carry forwarding. Unread duplicates do not observe private writes.
    let other_capture_is_read = program.operations().iter().any(|issued| {
        let SolveOperation::Load { slot, destination } = issued.operation() else {
            return false;
        };
        matches!(program.storage_plan().slots()[slot.index()],
            SolveSlotPlacement::Argument { argument: other }
                if other != argument && captures.get(other) == Some(&source)
                    && !uses.readers(*destination).is_empty())
    });
    (!other_capture_is_read).then(|| (source, write.edit(Change::Direct(trace))))
}

fn sole_view(program: &TypedProgram, slot: SolveSlotId, register: SolveRegisterId) -> bool {
    !program.operations().iter().any(|issued| {
        matches!(issued.operation(), SolveOperation::Load {
            slot: other_slot, destination,
        } if *other_slot == slot && *destination != register)
    })
}
