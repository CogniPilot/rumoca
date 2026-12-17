//! Route a proved rank update through the private matrix it consumes.

use std::collections::BTreeSet;

use rumoca_ir_solve::{
    SolveOperation as Op, SolveRegisterHome as Home, SolveRegisterId, SolveRegisterPlacement,
    TypedProgram,
};

use super::super::{Branches, result_slot, writer};
use super::{IncomingAddress, PackedCallPaths, Publication, ResultSlot};
use crate::packed_substitution::PackedHostLeaf;

pub(super) fn prepare(
    incoming: &IncomingAddress<'_>,
    result: ResultSlot,
    selection: usize,
    arms: &Branches<'_>,
    child_output: usize,
    packed: &PackedCallPaths,
) -> Option<Publication> {
    for (argument, &candidate) in arms.captures.iter().enumerate() {
        let Some((call, private_work)) =
            consumed_rank_call(incoming, candidate, result, selection, packed)
        else {
            continue;
        };
        let Some((yes, forwarded_yes)) = child(arms.yes, child_output, argument) else {
            continue;
        };
        let Some((no, forwarded_no)) = child(arms.no, child_output, argument) else {
            continue;
        };
        if !forwarded_yes && !forwarded_no {
            continue;
        }
        let mut publication = Publication::default();
        publication.rank_call(result, candidate.index(), call, private_work);
        publication.select(result, selection, yes, no);
        return Some(publication);
    }
    None
}

fn consumed_rank_call(
    incoming: &IncomingAddress<'_>,
    candidate: SolveRegisterId,
    result: ResultSlot,
    selection: usize,
    packed: &PackedCallPaths,
) -> Option<(usize, Option<usize>)> {
    let body = incoming.body;
    let register = candidate.index();
    let homes = body.storage_plan().aliases().registers();
    if homes[register] != Home::Own
        || homes.contains(&Home::Register { register })
        || body.register_types()[register] != body.register_types()[result.source]
    {
        return None;
    }
    let call = writer(body, register)?;
    let Op::Call {
        owner,
        arguments,
        destinations,
        ..
    } = body.operations()[call].operation()
    else {
        return None;
    };
    if destinations.first() != Some(&candidate)
        || call >= selection
        || !matches!(
            packed.owner_leaf(owner.index() as usize),
            Some(PackedHostLeaf::RankOneUpdate(_))
        )
    {
        return None;
    }
    let [seed, work, sign] = arguments.as_ref() else {
        return None;
    };
    if !incoming.register(*seed)
        || incoming.register(*work)
        || incoming.register(*sign)
        || !incoming.other_reads_finish_before(call)
        || !only_read_at(body, candidate, selection)
    {
        return None;
    }
    Some((
        call,
        private_work(body, *work, call).then_some(work.index()),
    ))
}

fn private_work(body: &TypedProgram, work: SolveRegisterId, call: usize) -> bool {
    let register = work.index();
    let storage = body.storage_plan();
    let homes = storage.aliases().registers();
    homes[register] == Home::Own
        && matches!(
            storage.registers()[register],
            SolveRegisterPlacement::Frame { .. }
        )
        && !homes.contains(&Home::Register { register })
        && only_read_at(body, work, call)
        && writer(body, register).is_some_and(|producer| {
            producer < call
                && matches!(
                    body.operations()[producer].operation(),
                    Op::Scale { .. } | Op::Fill { .. } | Op::ConstructAggregate { .. }
                )
        })
}

fn only_read_at(body: &TypedProgram, candidate: SolveRegisterId, selection: usize) -> bool {
    body.operations()
        .iter()
        .enumerate()
        .all(|(ordinal, entry)| {
            let mut reads = 0;
            entry
                .operation()
                .visit_input_registers(|reg| reads += usize::from(reg == candidate));
            reads == usize::from(ordinal == selection)
        })
}

/// A forwarded candidate is already in the exact caller output. A replacement
/// arm can use the normal staged ABI when it never reads that candidate.
fn child(body: &TypedProgram, output: usize, argument: usize) -> Option<(Publication, bool)> {
    let (result, producer) = result_slot(body, output)?;
    let aliases = BTreeSet::from([argument]);
    let reader = IncomingAddress {
        body,
        aliases: &aliases,
    };
    if let Op::Load { slot, .. } = body.operations()[producer].operation()
        && reader.slot(slot.index())
    {
        let mut publication = Publication::default();
        publication.already_published(result);
        return Some((publication, true));
    }
    // A checked read-only load only names the incoming address. It can be
    // present in an unpruned arm even when nothing reads through that view.
    body.operations()
        .iter()
        .all(|entry| {
            let operation = entry.operation();
            matches!(operation, Op::Load { destination, .. } if reader.register(*destination))
                || !reader.reads(operation)
        })
        .then(|| (Publication::default(), false))
}
