//! Ordered deferred stores for a checked scalar assignment program.
//!
//! A device thread waits for every load that follows a store, so a program
//! that stores each output where it computes it pays one round trip per
//! output. An executor can hold each output value in a local of its own
//! (captured where the store stood, since a later operation may reuse
//! the register) and stores the held values together, in their original
//! order: before an operation that may return early or have a side effect
//! (a barrier), before a read of the flush target that may read a held slot,
//! when the chosen group is full, and at the end of the program.

use std::num::NonZeroUsize;

use crate::{LinearOp, Reg, ScalarProgramBlock, TensorInputKind};

#[cfg(test)]
mod tests;

/// One held store: the target slot and the local holding its value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize)]
pub struct HeldStore {
    pub slot: usize,
    pub local: usize,
}

/// One step of a deferred store operation, in order.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum HeldItem {
    /// Keep the current register value in a separate local.
    Hold { local: usize, src: Reg },
    /// Store the listed held values.
    Flush(Vec<HeldStore>),
}

/// The deferral of one operation.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
struct OpDeferral {
    /// Held values stored before the operation runs.
    flush: Vec<HeldStore>,
    /// For a deferred store operation, what replaces it; `None` renders the
    /// operation as it is.
    held: Option<Vec<HeldItem>>,
}

/// The deferral of one program.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeferredStores {
    ops: Vec<OpDeferral>,
    /// Held values stored at the end of the program.
    end: Vec<HeldStore>,
}

impl DeferredStores {
    pub fn flush_before(&self, index: usize) -> Option<&[HeldStore]> {
        self.ops.get(index).map(|op| op.flush.as_slice())
    }

    pub fn held_at(&self, index: usize) -> Option<&[HeldItem]> {
        self.ops.get(index)?.held.as_deref()
    }

    pub fn end(&self) -> &[HeldStore] {
        &self.end
    }
}

impl ScalarProgramBlock {
    /// Group stores over this program's checked coordinate targets. Flush
    /// before a read of a pending coordinate or an operation whose effects
    /// need the original store order. The executor reports a failing store
    /// in its original position and commits no later store from that group.
    ///
    /// A nonempty load map names rebased scalar reads. Flush before those
    /// reads because their targets are supplied at execution time.
    ///
    /// `ops` is the program at `index` as the executor numbers its registers:
    /// the same operations in the same order, whose held values name those
    /// registers.
    pub fn deferred_assignment_stores(
        &self,
        index: usize,
        ops: &[LinearOp],
        load_slots: &[Option<usize>],
        group_width: NonZeroUsize,
        max_range: usize,
    ) -> Option<DeferredStores> {
        let issued = self.program(index)?;
        if ops.len() != issued.len()
            || ops
                .iter()
                .zip(issued)
                .any(|(op, issued)| op.kind_name() != issued.kind_name())
            || (!load_slots.is_empty() && load_slots.len() != ops.len())
        {
            return None;
        }
        let mut remaining = self
            .output_indices()
            .get(self.program_output_ordinals(index)?)?;
        let mut slots = Vec::with_capacity(ops.len());
        for op in ops {
            let count = Self::checked_program_output_count(std::slice::from_ref(op))?;
            let (targets, rest) = remaining.split_at_checked(count)?;
            slots.push(targets);
            remaining = rest;
        }
        remaining
            .is_empty()
            .then(|| defer_stores(ops, &slots, load_slots, group_width, max_range))
    }
}

/// How one operation meets the held stores.
enum Access {
    /// Stores registers `sources` to `slots`, pairwise.
    Store(Vec<Reg>),
    /// Cannot return early and has no side effect; reads the listed slots of
    /// the flush target (none for an operation that reads registers,
    /// parameters, time or seeds only).
    Pure(Vec<usize>),
    /// Anything else.
    Barrier,
}

fn access(op: &LinearOp, rebased: bool, max_range: usize) -> Access {
    match op {
        LinearOp::StoreOutput { src } => Access::Store(vec![*src]),
        LinearOp::StoreOutputRange {
            start,
            count,
            stride,
        } if *count <= max_range => {
            Access::Store((0..*count).map(|k| start + (k * stride) as Reg).collect())
        }
        // A load whose index a shared function reads from its arguments may
        // read any slot.
        LinearOp::LoadY { .. } if rebased => Access::Barrier,
        LinearOp::LoadY { index, .. } => Access::Pure(vec![*index]),
        LinearOp::TensorLoad {
            input: TensorInputKind::Y,
            input_start,
            count,
            ..
        } => Access::Pure((*input_start..input_start + count).collect()),
        LinearOp::TensorLoad { .. }
        | LinearOp::Const { .. }
        | LinearOp::LoadTime { .. }
        | LinearOp::LoadP { .. }
        | LinearOp::LoadSeed { .. }
        | LinearOp::LoadIndexedP { .. }
        | LinearOp::Move { .. }
        | LinearOp::Unary { .. }
        | LinearOp::Binary { .. }
        | LinearOp::Compare { .. }
        | LinearOp::Select { .. }
        | LinearOp::TensorBinary { .. }
        | LinearOp::TensorFill { .. }
        | LinearOp::TensorIdentity { .. }
        | LinearOp::TensorCross { .. }
        | LinearOp::TensorIntegerPower { .. } => Access::Pure(Vec::new()),
        _ => Access::Barrier,
    }
}

/// The holds of one store operation writing `sources` to `slots`, each
/// value taking the next local; the store that fills the hold flushes it.
fn hold_stores(
    sources: &[Reg],
    slots: &[usize],
    held: &mut Vec<HeldStore>,
    next_local: &mut usize,
    group_width: NonZeroUsize,
) -> Vec<HeldItem> {
    let mut items = Vec::with_capacity(sources.len());
    for (&src, &slot) in sources.iter().zip(slots) {
        let local = *next_local;
        *next_local += 1;
        items.push(HeldItem::Hold { local, src });
        held.push(HeldStore { slot, local });
        if held.len() == group_width.get() {
            items.push(HeldItem::Flush(std::mem::take(held)));
        }
    }
    items
}

/// The deferral of `program`, whose operation `i` stores to `slots[i]` (one
/// slot per stored register, empty for an operation that stores nothing)
/// and whose loads read their index from argument `load_slots[i]` when one
/// is given. Coordinate loads and assignment stores use the same array.
fn defer_stores(
    program: &[LinearOp],
    slots: &[&[usize]],
    load_slots: &[Option<usize>],
    group_width: NonZeroUsize,
    max_range: usize,
) -> DeferredStores {
    let mut held: Vec<HeldStore> = Vec::new();
    let mut next_local = 0usize;
    let mut ops = Vec::with_capacity(program.len());
    for (index, (op, &op_slots)) in program.iter().zip(slots).enumerate() {
        let mut deferral = OpDeferral::default();
        match access(
            op,
            load_slots.get(index).is_some_and(Option::is_some),
            max_range,
        ) {
            Access::Store(sources) if sources.len() == op_slots.len() => {
                deferral.held = Some(hold_stores(
                    &sources,
                    op_slots,
                    &mut held,
                    &mut next_local,
                    group_width,
                ));
            }
            Access::Pure(reads) => {
                let reads_held = reads
                    .iter()
                    .any(|slot| held.iter().any(|store| store.slot == *slot));
                if reads_held {
                    deferral.flush = std::mem::take(&mut held);
                }
            }
            Access::Store(_) | Access::Barrier => deferral.flush = std::mem::take(&mut held),
        }
        ops.push(deferral);
    }
    DeferredStores { ops, end: held }
}
