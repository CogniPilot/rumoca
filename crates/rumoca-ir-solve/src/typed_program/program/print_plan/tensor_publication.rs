//! A final, unread output slot can publish directly from its stable source.
//! Publication remains after the body's operations, including fault checks.

use serde::Serialize;

use super::super::register_uses::RegisterUses;
use super::super::{
    SolveOperation, SolveRegisterHome, SolveRegisterId, SolveRegisterPlacement, SolveSlot,
    SolveSpannedOperation, SolveStorageClass, SolveStoragePlan,
};

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct TensorPublication {
    slot: usize,
    output: usize,
    store: usize,
    source: usize,
    private_outputs_only: bool,
    bind_private: bool,
}

impl TensorPublication {
    pub(super) fn staged_store(&self, output: usize) -> Option<usize> {
        (self.output == output && !self.private_outputs_only).then_some(self.store)
    }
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
    let homes = storage.aliases().registers();
    let mut last_write = vec![None; homes.len()];
    for (index, issued) in operations.iter().enumerate() {
        issued.operation().visit_output_registers(|register| {
            let root = match homes[register.index()] {
                SolveRegisterHome::Own => register.index(),
                SolveRegisterHome::Register { register } => register,
                _ => return,
            };
            last_write[root] = Some(index);
        });
    }
    slots
        .iter()
        .enumerate()
        .filter(|(_, slot)| slot.storage() == SolveStorageClass::Output)
        .enumerate()
        .filter_map(|(output, (slot, declaration))| {
            let SlotWrites::Once { store, source } = slots_written[slot] else {
                return None;
            };
            if declaration.value_type().scalar_count() <= 1 {
                return None;
            }
            let producer = uses.producer(source, store)?;
            let producer_op = operations[producer].operation();
            let stable = match homes[source.index()] {
                SolveRegisterHome::OutputSlot { slot: owned } => owned == slot,
                SolveRegisterHome::Register { register } => {
                    matches!(producer_op, SolveOperation::Fold { .. })
                        && last_write[register] == Some(producer)
                }
                _ => false,
            };
            if !stable {
                return None;
            }
            let private_outputs_only = match (producer_op, &storage.registers()[source.index()]) {
                // These producers issue an owned result which stays stable
                // until publication, including a consumed fold carry.
                (
                    SolveOperation::Call { .. }
                    | SolveOperation::Conditional { .. }
                    | SolveOperation::AssignedConditional { .. }
                    | SolveOperation::Fold { .. }
                    | SolveOperation::UpdateElement { .. }
                    | SolveOperation::UpdateSlice { .. }
                    | SolveOperation::UpdateView { .. },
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
                // A private destination can back the producer itself. Keep
                // borrowed inputs and consumed registers in their own homes.
                bind_private: !private_outputs_only
                    && matches!(homes[source.index()], SolveRegisterHome::OutputSlot { .. }),
            })
        })
        .collect()
}
