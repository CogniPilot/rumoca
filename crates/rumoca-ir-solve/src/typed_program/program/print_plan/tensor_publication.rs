//! A final, unread output slot can publish directly from its stable source.
//! Publication remains after the body's operations, including fault checks.

use serde::Serialize;

use super::super::{
    SolveOperation, SolveRegisterHome, SolveRegisterId, SolveRegisterPlacement, SolveSlot,
    SolveSpannedOperation, SolveStorageClass, SolveStoragePlan,
};
use super::register_uses::RegisterUses;

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct TensorPublication {
    slot: usize,
    output: usize,
    store: usize,
    source: usize,
    private_outputs_only: bool,
}

#[derive(Debug, Clone, Copy)]
enum SlotWrites {
    Empty,
    Once {
        store: usize,
        source: SolveRegisterId,
    },
    Observed,
}

pub(super) fn plan(
    slots: &[SolveSlot],
    operations: &[SolveSpannedOperation],
    storage: &SolveStoragePlan,
) -> Vec<TensorPublication> {
    let mut slots_written = vec![SlotWrites::Empty; slots.len()];
    for (store, issued) in operations.iter().enumerate() {
        match *issued.operation() {
            SolveOperation::Store { slot, source } => {
                let writes = &mut slots_written[slot.index()];
                *writes = if matches!(writes, SlotWrites::Empty) {
                    SlotWrites::Once { store, source }
                } else {
                    SlotWrites::Observed
                };
            }
            SolveOperation::Load { slot, .. } => {
                slots_written[slot.index()] = SlotWrites::Observed;
            }
            _ => {}
        }
    }
    let uses = RegisterUses::new(storage.registers().len(), operations);
    slots
        .iter()
        .enumerate()
        .filter(|(_, slot)| slot.storage() == SolveStorageClass::Output)
        .enumerate()
        .filter_map(|(output, (slot, declaration))| {
            let SlotWrites::Once { store, source } = slots_written[slot] else {
                return None;
            };
            if declaration.value_type().scalar_count() <= 1
                || storage.aliases().registers()[source.index()]
                    != (SolveRegisterHome::OutputSlot { slot })
            {
                return None;
            }
            let producer = uses.producer(source, store)?;
            let private_outputs_only = match (
                operations[producer].operation(),
                &storage.registers()[source.index()],
            ) {
                // These producers issue an owned result. The checked
                // output home prevents a later ordinary write to it.
                (
                    SolveOperation::Call { .. }
                    | SolveOperation::Conditional { .. }
                    | SolveOperation::AssignedConditional { .. }
                    | SolveOperation::Fold { .. },
                    SolveRegisterPlacement::Frame { .. },
                ) => false,
                // Returning an argument without staging requires private
                // caller destinations, disjoint from all incoming values.
                (SolveOperation::Load { .. }, SolveRegisterPlacement::View { .. }) => true,
                _ => return None,
            };
            Some(TensorPublication {
                slot,
                output,
                store,
                source: source.index(),
                private_outputs_only,
            })
        })
        .collect()
}
