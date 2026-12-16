//! Whether a fold transition can write one scalar carry in place.
//!
//! The transition then names the carried register for that output, so the C
//! writes the carry's own storage where it would have written a staged copy.
//! That is safe when nothing the C prints after that write still reads the
//! old value. Everything is counted where the C prints it, from the
//! transition's own issued storage decisions:
//!
//! - The write is the output's one store, or, when its value is computed
//!   straight into the output (`forward_to`), the operation that computes it.
//!   That operation is pointwise: it reads its operands before it assigns.
//! - The old value is read by a load the C copies at that load, and by every
//!   use of a load the C serves by naming the carry (`alias_of`), of an
//!   update in such a load's storage (`same_as`), or of a conditional output
//!   that captures any of those (its arms may pass the capture through, so
//!   the C may name the carry for it).
//! - An operation the C prints at its one use (`inline_of`) reads where that
//!   use prints. A region reads at the operation that owns it.
//!
//! The carry qualifies when every such read prints before the write, or in
//! the writing operation itself, which reads before it assigns.

use super::super::super::{
    SolveOperation, SolveRegisterId, SolveSlot, SolveSlotPlacement, SolveStorageClass,
    TypedProgram, register_uses::RegisterUses,
};
use super::Reads;

/// Whether the C can write output `output` of `transition`, a scalar carry,
/// straight into the carried register it reads as input `output`.
pub(super) fn in_place(transition: &TypedProgram, output: usize) -> bool {
    let Ok(layout) = transition.print_layout() else {
        return false;
    };
    let storage = &layout.storage_layout;
    let Some(slot) = output_slot(transition, output).map(|slot| slot.id().index()) else {
        return false;
    };
    let Some((store, source)) = single_store(transition, slot) else {
        return false;
    };
    let plan = transition.storage_plan();
    let uses = RegisterUses::printed(
        transition.register_types().len(),
        transition.operations(),
        plan.element_offsets(),
    );
    let readers = uses.all_readers();
    let at = |operation| printed_at(transition, &storage.inline_of, readers, operation);
    let write = if storage.forward_to.get(source.index()) == Some(&Some(slot)) {
        let Some(producer) = RegisterUses::for_program(transition).producer(source, store) else {
            return false;
        };
        at(producer)
    } else {
        store
    };
    old_value_reads(transition, layout, &uses, output, at)
        .into_iter()
        .all(|read| read <= write)
}

/// The store of output `output`, written in place, that only writes the
/// carry back: the output's one store, of a load of carried input `output`
/// that the C serves by naming the carry (`alias_of`), with the carry, the
/// loaded register and the output all of one type. In place, the C would
/// print that store as the carry assigned to itself, and the conversion it
/// prints is to the type the carry already has.
pub(super) fn unchanged_store(transition: &TypedProgram, output: usize) -> Option<usize> {
    let layout = transition.print_layout().ok()?;
    let slot = output_slot(transition, output)?;
    let (store, source) = single_store(transition, slot.id().index())?;
    let producer = RegisterUses::for_program(transition).producer(source, store)?;
    let SolveOperation::Load {
        slot: read,
        destination,
    } = transition.operations()[producer].operation()
    else {
        return None;
    };
    let carried = transition.storage_plan().slots().get(read.index())
        == Some(&SolveSlotPlacement::Argument { argument: output });
    let named = layout
        .alias_of
        .get(destination.index())
        .is_some_and(Option::is_some);
    let same_type = transition
        .slots()
        .get(read.index())
        .is_some_and(|read| read.value_type() == slot.value_type())
        && transition.register_types().get(source.index()) == Some(slot.value_type());
    (carried && named && same_type).then_some(store)
}

/// Output slot `output` of `transition`, by declaration order.
pub(in crate::typed_program::program) fn output_slot(
    transition: &TypedProgram,
    output: usize,
) -> Option<&SolveSlot> {
    transition
        .slots()
        .iter()
        .filter(|slot| slot.storage() == SolveStorageClass::Output)
        .nth(output)
}

/// The one store into output `slot`, as (operation, source register), when
/// nothing else stores or loads that slot.
pub(in crate::typed_program::program) fn single_store(
    transition: &TypedProgram,
    slot: usize,
) -> Option<(usize, SolveRegisterId)> {
    let mut stores = transition
        .operations()
        .iter()
        .enumerate()
        .filter_map(|(index, issued)| match issued.operation() {
            SolveOperation::Store {
                slot: target,
                source,
            } if target.index() == slot => Some((index, *source)),
            _ => None,
        });
    let first = stores.next()?;
    let loaded = transition.operations().iter().any(|issued| {
        matches!(issued.operation(), SolveOperation::Load { slot: read, .. } if read.index() == slot)
    });
    (stores.next().is_none() && !loaded).then_some(first)
}

/// Where the C prints `operation`: when its one result is inlined
/// (`inline_of` names the defining operation), at that result's one printed
/// reader, followed on through further inlining. Readers come after their
/// definitions, so the chain ends.
pub(in crate::typed_program::program) fn printed_at(
    transition: &TypedProgram,
    inline_of: &[Option<usize>],
    readers: &[Vec<usize>],
    operation: usize,
) -> usize {
    let mut at = operation;
    loop {
        let mut outputs = Vec::new();
        transition.operations()[at]
            .operation()
            .visit_output_registers(|register| outputs.push(register.index()));
        let [only] = outputs.as_slice() else {
            return at;
        };
        if inline_of.get(*only).copied().flatten() != Some(at) {
            return at;
        }
        match readers.get(*only).map(Vec::as_slice) {
            Some(&[reader]) if reader > at => at = reader,
            _ => return at,
        }
    }
}

/// Every printed position where the C reads the old value of carry `input`.
fn old_value_reads(
    transition: &TypedProgram,
    layout: &super::super::PrintLayout,
    uses: &RegisterUses,
    input: usize,
    at: impl Fn(usize) -> usize,
) -> Vec<usize> {
    let storage = &layout.storage_layout;
    let plan = transition.storage_plan();
    let reads = Reads::of(uses, transition.operations().len());
    let mut names_carry = vec![false; transition.register_types().len()];
    let mut positions = Vec::new();
    for (index, issued) in transition.operations().iter().enumerate() {
        let operation = issued.operation();
        let reads_old = reads.operands[index]
            .iter()
            .any(|register| names_carry[*register]);
        if reads_old {
            positions.push(at(index));
        }
        match operation {
            SolveOperation::Load { slot, destination }
                if plan.slots().get(slot.index())
                    == Some(&SolveSlotPlacement::Argument { argument: input }) =>
            {
                if layout.alias_of[destination.index()].is_some() {
                    names_carry[destination.index()] = true;
                } else {
                    positions.push(at(index));
                }
            }
            SolveOperation::Conditional { .. } | SolveOperation::AssignedConditional { .. }
                if reads_old =>
            {
                operation.visit_output_registers(|register| names_carry[register.index()] = true);
            }
            SolveOperation::UpdateElement { .. } => {
                let mut outputs = Vec::new();
                operation.visit_output_registers(|register| outputs.push(register.index()));
                for register in outputs {
                    names_carry[register] |=
                        storage.same_as[register].is_some_and(|root| names_carry[root]);
                }
            }
            _ => {}
        }
    }
    positions
}
