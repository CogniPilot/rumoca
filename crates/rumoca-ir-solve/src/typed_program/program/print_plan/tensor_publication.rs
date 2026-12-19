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
    /// SOLVE-C149. The source is a read-only input view. A caller may place
    /// this output on that very input (a conditional's carried capture), so
    /// the publication is a copy only when the two locations differ.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    input_view: bool,
    /// The register a private destination backs: the source itself when it
    /// is homed in the output slot, or the root whose cells a fold result
    /// took when the slot is untouched over the root's whole life.
    register: usize,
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
    let first_definition = root_definitions(operations, homes);
    let mut publications: Vec<TensorPublication> = slots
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
            // SOLVE-C146. A private destination can back the producer itself. Keep
            // borrowed inputs in their own homes. A fold result that took a
            // consumed carry's cells can bind that carry's root instead,
            // when the slot is neither loaded nor stored while the root lives.
            let (bind_private, register) = match homes[source.index()] {
                SolveRegisterHome::OutputSlot { .. } => (!private_outputs_only, source.index()),
                SolveRegisterHome::Register { register } => (
                    !private_outputs_only
                        && first_definition[register]
                            .is_some_and(|first| !slot_touched(operations, slot, first..store)),
                    register,
                ),
                _ => (false, source.index()),
            };
            Some(TensorPublication {
                slot,
                output,
                store,
                source: source.index(),
                private_outputs_only,
                bind_private,
                input_view: matches!(producer_op, SolveOperation::Load { .. }),
                register,
            })
        })
        .collect();
    unshared_bindings(&mut publications);
    publications
}

/// The first operation that writes each own root's cells.
fn root_definitions(
    operations: &[SolveSpannedOperation],
    homes: &[SolveRegisterHome],
) -> Vec<Option<usize>> {
    let mut first_definition = vec![None; homes.len()];
    for (index, issued) in operations.iter().enumerate() {
        issued.operation().visit_output_registers(|register| {
            let root = match homes[register.index()] {
                SolveRegisterHome::Own => register.index(),
                SolveRegisterHome::Register { register } => register,
                _ => return,
            };
            first_definition[root].get_or_insert(index);
        });
    }
    first_definition
}

/// Whether output slot `slot` is loaded or stored within `range`.
fn slot_touched(
    operations: &[SolveSpannedOperation],
    slot: usize,
    range: std::ops::Range<usize>,
) -> bool {
    operations[range].iter().any(|issued| {
        matches!(
            *issued.operation(),
            SolveOperation::Load { slot: touched, .. }
                | SolveOperation::Store { slot: touched, .. } if touched.index() == slot
        )
    })
}

/// Two outputs can never share one destination.
fn unshared_bindings(publications: &mut [TensorPublication]) {
    let mut bound = std::collections::BTreeMap::<usize, usize>::new();
    for publication in publications
        .iter()
        .filter(|publication| publication.bind_private)
    {
        *bound.entry(publication.register).or_default() += 1;
    }
    for publication in publications {
        publication.bind_private &= bound.get(&publication.register) == Some(&1);
    }
}
