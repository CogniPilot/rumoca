//! A transition can keep an updated value in the calling fold's private
//! carry. Trace the value from its sole output store to the matching input.
//! The chain may consume only the last read of a version. Earlier reads may
//! finish before the write, and a nested fold consumes that same version
//! through exactly one entry. A conditional can forward that storage when
//! every lazy arm traces its result to the same caller register. An `elseif`
//! arm reads the capture tuple its earlier guards left, so that register
//! must reach every arm unchanged: no guard rebinds or reads it.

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
    /// The edit of each `elseif` arm's body, in order.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    else_ifs: Vec<FoldEdit>,
    no: FoldEdit,
}

impl Trace {
    /// The edits of the arms of the conditional at `operation`, in region
    /// order: the true arm, each `elseif` body, then `otherwise`.
    pub(super) fn arms(&self, operation: usize) -> Option<Vec<&FoldEdit>> {
        let conditional = self
            .conditionals
            .iter()
            .find(|c| c.operation == operation)?;
        Some(
            std::iter::once(&conditional.yes)
                .chain(&conditional.else_ifs)
                .chain(std::iter::once(&conditional.no))
                .collect(),
        )
    }

    /// The traced registers, from the output store's source back to the
    /// last one before the carried input: each keeps the carry's storage.
    pub(super) fn registers(&self) -> &[usize] {
        &self.registers
    }

    /// Each two-way conditional the trace passes through, with its arms'
    /// edits. A pass through an `elseif` chain is not split into cells.
    pub(super) fn conditionals(&self) -> impl Iterator<Item = (usize, [&FoldEdit; 2])> {
        self.conditionals
            .iter()
            .filter(|conditional| conditional.else_ifs.is_empty())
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
    let mut edits = Vec::with_capacity(branch.arms.len());
    let mut source = None;
    for program in &branch.arms {
        let (traced, edit) = arm(program, output, branch.captures)?;
        if *source.get_or_insert(traced) != traced {
            return None;
        }
        edits.push(edit);
    }
    let source = source?;
    if branch.guards_touch(source) {
        return None;
    }
    let no = edits.pop()?;
    let mut arms = edits.into_iter();
    let yes = arms.next()?;
    Some((
        source,
        Conditional {
            operation,
            yes,
            else_ifs: arms.collect(),
            no,
        },
    ))
}

struct Branches<'program> {
    condition: SolveRegisterId,
    destinations: &'program [SolveRegisterId],
    captures: &'program [SolveRegisterId],
    /// The lazy arms in region order: the true arm, each `elseif` body, then
    /// `otherwise`.
    arms: Vec<&'program TypedProgram>,
    /// Each `elseif` guard, with the capture positions it rebinds.
    guards: Vec<(&'program TypedProgram, &'program [usize])>,
}

impl<'program> Branches<'program> {
    fn of(op: &'program SolveOperation) -> Option<Self> {
        Some(match op {
            SolveOperation::Conditional {
                condition,
                destinations,
                captures,
                if_true,
                else_ifs,
                otherwise: if_false,
            } => Self {
                condition: *condition,
                destinations,
                captures,
                arms: std::iter::once(if_true.body())
                    .chain(else_ifs.iter().map(|arm| arm.body().body()))
                    .chain(std::iter::once(if_false.body()))
                    .collect(),
                guards: else_ifs
                    .iter()
                    .map(|arm| (arm.guard().body(), arm.rebinds()))
                    .collect(),
            },
            SolveOperation::AssignedConditional { program } => Self {
                condition: program.condition(),
                destinations: program.destinations(),
                captures: program.captures(),
                arms: vec![program.if_true().body(), program.if_false().body()],
                guards: Vec::new(),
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
                        && self
                            .arms
                            .iter()
                            .chain(self.guards.iter().map(|(guard, _)| guard))
                            .any(|arm| {
                                observes_argument(arm, &RegisterUses::for_program(arm), capture)
                            })
                })
    }

    /// Whether an `elseif` guard rebinds or observes a capture position that
    /// holds `source`: either would let an arm see other than the carry. A
    /// guard is given every capture; one it loads but never reads does not
    /// observe it.
    fn guards_touch(&self, source: SolveRegisterId) -> bool {
        self.captures
            .iter()
            .enumerate()
            .filter(|&(_, &register)| register == source)
            .any(|(position, _)| {
                self.guards.iter().any(|(guard, rebinds)| {
                    rebinds.contains(&position)
                        || observes_argument(guard, &RegisterUses::for_program(guard), position)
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
