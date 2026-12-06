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
use crate::{SolveRegisterPlacement, SolveSlotId};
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
            SolveOperation::Load { slot, .. } => {
                let argument = input(program, result)?;
                return (!trace.registers.is_empty()
                    && slot_reads_finished(program, *slot, result, consumer))
                .then_some((argument, trace));
            }
            _ => {
                let (source, branch) = conditional(operation, producer, result)?;
                trace.conditionals.push(branch);
                repeated_capture = true;
                source
            }
        };
        trace.registers.push(result.index());
        result = previous;
        consumer = producer;
    }
}

fn conditional(
    op: &SolveOperation,
    operation: usize,
    result: SolveRegisterId,
) -> Option<(SolveRegisterId, Conditional)> {
    let (destinations, captures, yes, no) = match op {
        SolveOperation::Conditional {
            destinations,
            captures,
            if_true,
            if_false,
            ..
        } => (
            destinations.as_ref(),
            captures.as_ref(),
            if_true.as_ref(),
            if_false.as_ref(),
        ),
        SolveOperation::AssignedConditional { program } => (
            program.destinations(),
            program.captures(),
            program.if_true(),
            program.if_false(),
        ),
        _ => return None,
    };
    // Assigned states have a separate interface. Only the ordinary result
    // traces to private carry storage; state checks and publications still run.
    let output = destinations
        .iter()
        .position(|&candidate| candidate == result)?;
    let (source, yes) = arm(yes.body(), output, captures)?;
    let (other, no) = arm(no.body(), output, captures)?;
    (source == other).then_some((source, Conditional { operation, yes, no }))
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

fn slot_reads_finished(
    program: &TypedProgram,
    slot: SolveSlotId,
    register: SolveRegisterId,
    first_write: usize,
) -> bool {
    let storage = program.storage_plan();
    let last_reads = storage.fusion().last_reads();
    !storage
        .registers()
        .iter()
        .enumerate()
        .any(|(index, placement)| {
            matches!(placement, SolveRegisterPlacement::View { slot: other }
            if *other == slot.index()
                && index != register.index()
                && last_reads[index].is_some_and(|read| read >= first_write))
        })
}
