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

impl Trace {
    pub(super) fn arms(&self, operation: usize) -> Option<[&FoldEdit; 2]> {
        let conditional = self
            .conditionals
            .iter()
            .find(|c| c.operation == operation)?;
        Some([&conditional.yes, &conditional.no])
    }

    /// The traced registers, from the output store's source back to the
    /// last one before the carried input: each keeps the carry's storage.
    pub(super) fn registers(&self) -> &[usize] {
        &self.registers
    }

    /// Each conditional the trace passes through, with its arms' edits.
    pub(super) fn conditionals(&self) -> impl Iterator<Item = (usize, [&FoldEdit; 2])> {
        self.conditionals
            .iter()
            .map(|conditional| (conditional.operation, [&conditional.yes, &conditional.no]))
    }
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
    let branch = Branches::of(op)?;
    // Assigned states have a separate interface. Only the ordinary result
    // traces to private carry storage; state checks and publications still run.
    let output = branch
        .destinations
        .iter()
        .position(|&candidate| candidate == result)?;
    let [yes, no] = branch.arms;
    let (source, yes) = arm(yes, output, branch.captures)?;
    let (other, no) = arm(no, output, branch.captures)?;
    (source == other).then_some((source, Conditional { operation, yes, no }))
}

struct Branches<'program> {
    condition: SolveRegisterId,
    destinations: &'program [SolveRegisterId],
    captures: &'program [SolveRegisterId],
    arms: [&'program TypedProgram; 2],
}

impl<'program> Branches<'program> {
    fn of(op: &'program SolveOperation) -> Option<Self> {
        Some(match op {
            // An `elseif` arm reads the tuple its guard returned, so only a
            // two-way conditional forwards storage through its arms.
            SolveOperation::Conditional {
                condition,
                destinations,
                captures,
                if_true,
                else_ifs,
                otherwise: if_false,
            } if else_ifs.is_empty() => Self {
                condition: *condition,
                destinations,
                captures,
                arms: [if_true.body(), if_false.body()],
            },
            SolveOperation::AssignedConditional { program } => Self {
                condition: program.condition(),
                destinations: program.destinations(),
                captures: program.captures(),
                arms: [program.if_true().body(), program.if_false().body()],
            },
            _ => return None,
        })
    }

    fn observes(&self, destination: SolveRegisterId) -> bool {
        self.condition == destination
            || self
                .captures
                .iter()
                .enumerate()
                .any(|(capture, &register)| {
                    register == destination
                        && self.arms.iter().any(|arm| {
                            observes_argument(arm, &RegisterUses::for_program(arm), capture)
                        })
                })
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
    let other_capture_is_read = captures.iter().enumerate().any(|(other, &capture)| {
        other != argument && capture == source && observes_argument(program, &uses, other)
    });
    (!other_capture_is_read).then(|| (source, write.edit(Change::Direct(trace))))
}

/// Passing a read-only capture to a lazy arm does not observe its elements.
/// Follow forwarded captures, requiring both arms to leave them unread.
/// All other uses, including passing a value to a call, may observe it.
fn observes_argument(program: &TypedProgram, uses: &RegisterUses, argument: usize) -> bool {
    program.operations().iter().any(|issued| {
        let SolveOperation::Load { slot, destination } = issued.operation() else {
            return false;
        };
        matches!(
            program.storage_plan().slots()[slot.index()],
            SolveSlotPlacement::Argument { argument: input } if input == argument
        ) && uses.readers(*destination).iter().any(|&reader| {
            let op = program.operations()[reader].operation();
            Branches::of(op).is_none_or(|branch| branch.observes(*destination))
        })
    })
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
