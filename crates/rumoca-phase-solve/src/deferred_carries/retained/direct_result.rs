//! Place a retained branch result in its fold's private publication buffer.

mod rank_result;

use std::collections::BTreeSet;

use rumoca_ir_solve::{
    SolveOperation as Op, SolveRegisterHome as Home, SolveRegisterId, SolveRegisterPlacement,
    TypedProgram,
};

use super::{
    CarryHome, CarrySource, Region, ResultSlot, argument, branches, private_root,
    publication::Publication, result_slot,
};
use crate::packed_substitution::PackedCallPaths;

pub(super) fn prepare(
    parent: &TypedProgram,
    operation: &Op,
    region: &Region,
    output: usize,
    packed: Option<&PackedCallPaths>,
) -> Option<Publication> {
    let Op::Fold {
        destinations,
        captures,
        transition,
        ..
    } = operation
    else {
        return None;
    };
    let storage = parent.storage_plan();
    let homes = storage.aliases().registers();
    let &destination = destinations.get(output)?;
    let root = private_root(homes, destination.index())?;
    if !matches!(root, CarryHome::Register(_))
        || !matches!(
            storage.registers()[destination.index()],
            SolveRegisterPlacement::Frame { .. }
        )
        || destinations
            .iter()
            .enumerate()
            .any(|(index, reg)| index != output && private_root(homes, reg.index()) == Some(root))
        || captures
            .iter()
            .any(|reg| private_root(homes, reg.index()) == Some(root))
    {
        return None;
    }
    let result = *region.results.get(*region.outputs.get(&output)?)?;
    let writer = region.branch.as_ref()?.operation;
    let mut publication = isolated_write(
        transition.body(),
        result,
        writer,
        &BTreeSet::from([output]),
        Some(region),
        packed,
        false,
    )?;
    publication.bind(result);
    Some(publication)
}

/// The consumed fold has already put the captured value in this output cell.
pub(super) fn forward_consumed(
    body: &TypedProgram,
    result: ResultSlot,
    writer: usize,
    argument: usize,
) -> Option<Publication> {
    let arms = branches(body.operations()[writer].operation())?;
    let output = arms
        .destinations
        .iter()
        .position(|reg| reg.index() == result.source)?;
    let aliases = BTreeSet::from([argument]);
    let arm = |body| {
        let (result, writer) = result_slot(body, output)?;
        isolated_write(body, result, writer, &aliases, None, None, true)
    };
    let mut publication = Publication::default();
    publication.select(result, writer, arm(arms.yes)?, arm(arms.no)?);
    publication.bind(result);
    Some(publication)
}

/// The only overlapping input to a fold transition is its own incoming
/// carry. Follow every use of that address, including duplicate captures,
/// until a selected arm either reports exact retention or publishes a new
/// value with no further reads of the old address.
fn isolated_write(
    body: &TypedProgram,
    result: ResultSlot,
    writer: usize,
    aliases: &BTreeSet<usize>,
    retention: Option<&Region>,
    packed: Option<&PackedCallPaths>,
    seed_is_output: bool,
) -> Option<Publication> {
    if body.runtime_tensor_count() != 0 {
        return None;
    }
    let operation = body.operations()[writer].operation();
    let reader = IncomingAddress { body, aliases };
    if let Op::Load { slot, .. } = operation
        && reader.slot(slot.index())
    {
        if seed_is_output {
            let mut publication = Publication::default();
            publication.already_published(result);
            return Some(publication);
        }
        let region = retention?;
        let source = *region.sources.get(*region.outputs.get(&result.output)?)?;
        return matches!(source, CarrySource::Same).then(Publication::default);
    }
    if !reader.other_reads_finish_before(writer) {
        return None;
    }
    let Some(arms) = branches(operation) else {
        return (!reader.reads(operation)).then(Publication::default);
    };
    let child_output = arms
        .destinations
        .iter()
        .position(|reg| reg.index() == result.source)?;
    let child_aliases: BTreeSet<_> = arms
        .captures
        .iter()
        .enumerate()
        .filter_map(|(index, &reg)| reader.register(reg).then_some(index))
        .collect();
    let branch = retention
        .and_then(|region| region.branch.as_ref())
        .filter(|branch| branch.operation == writer);
    if child_aliases.is_empty() {
        let publication = packed.and_then(|packed| {
            rank_result::prepare(&reader, result, writer, &arms, child_output, packed)
        });
        return Some(publication.unwrap_or_default());
    }
    let (yes, yes_writer) = result_slot(arms.yes, child_output)?;
    let (no, no_writer) = result_slot(arms.no, child_output)?;
    let yes = isolated_write(
        arms.yes,
        yes,
        yes_writer,
        &child_aliases,
        branch.and_then(|branch| branch.if_true.as_deref()),
        packed,
        seed_is_output,
    )?;
    let no = isolated_write(
        arms.no,
        no,
        no_writer,
        &child_aliases,
        branch.and_then(|branch| branch.if_false.as_deref()),
        packed,
        seed_is_output,
    )?;
    let mut publication = Publication::default();
    publication.select(result, writer, yes, no);
    Some(publication)
}

struct IncomingAddress<'a> {
    body: &'a TypedProgram,
    aliases: &'a BTreeSet<usize>,
}

impl IncomingAddress<'_> {
    fn slot(&self, slot: usize) -> bool {
        argument(self.body, slot).is_some_and(|arg| self.aliases.contains(&arg))
    }

    fn register(&self, reg: SolveRegisterId) -> bool {
        matches!(
            self.body.storage_plan().aliases().registers()[reg.index()],
            Home::InputSlot { slot } if self.slot(slot)
        )
    }

    fn reads(&self, operation: &Op) -> bool {
        if let Op::Load { slot, .. } = operation {
            return self.slot(slot.index());
        }
        let mut reads = false;
        operation.visit_input_registers(|reg| reads |= self.register(reg));
        reads
    }

    fn other_reads_finish_before(&self, writer: usize) -> bool {
        self.body
            .operations()
            .iter()
            .enumerate()
            .all(|(index, entry)| {
                let operation = entry.operation();
                !self.reads(operation)
                    || index == writer
                    || (index < writer && can_read_without_borrowing(operation))
            })
    }
}

/// A load is the tracked whole-argument view. A pure value call finishes its
/// reads before the next operation and returns values in distinct registers.
fn can_read_without_borrowing(operation: &Op) -> bool {
    match operation {
        Op::Load { .. } | Op::CheckFinite { .. } => true,
        Op::Call {
            state_arguments,
            state_destinations,
            runtime_arguments,
            runtime_destinations,
            ..
        } => {
            state_arguments.is_empty()
                && state_destinations.is_empty()
                && runtime_arguments.is_empty()
                && runtime_destinations.is_empty()
        }
        _ => false,
    }
}
