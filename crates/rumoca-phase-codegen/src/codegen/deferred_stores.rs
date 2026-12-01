//! Deferred output stores of a device scalar program.
//!
//! A device thread waits for every load that follows a store, so a program
//! that stores each output where it computes it pays one round trip per
//! output. A program instead holds each output value in a local of its own
//! (`o<k>`, copied where the store stood, since a later operation may reuse
//! the register) and stores the held values together, in their original
//! order: before an operation that may return early or have a side effect
//! (a barrier), before a read of the flush target that may read a held slot,
//! when [`FLUSH_AT`] values are held, and at the end of the program
//! (SPEC_0044 ME-PROJ-001). The analysis serves any family whose programs
//! end in output stores; the device assignment programs use it.

use rumoca_ir_solve as solve;
use solve::{LinearOp, Reg};

/// Held values a program stores at once at most.
pub(super) const FLUSH_AT: usize = 16;

/// Range stores wider than this keep their loop: they flush what is held
/// before them and store in place.
pub(super) const HELD_RANGE_MAX: usize = 64;

/// One held store: the target slot and the local holding its value.
#[derive(Debug, Clone, Copy, PartialEq, Eq, serde::Serialize)]
pub(super) struct HeldStore {
    pub(super) slot: usize,
    pub(super) local: usize,
}

/// One step of a deferred store operation, in order.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum HeldItem {
    /// `const double o<local> = r[src];`
    Hold { local: usize, src: Reg },
    /// Store the listed held values.
    Flush(Vec<HeldStore>),
}

/// The deferral of one operation.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(super) struct OpDeferral {
    /// Held values stored before the operation runs.
    pub(super) flush: Vec<HeldStore>,
    /// For a deferred store operation, what replaces it; `None` renders the
    /// operation as it is.
    pub(super) held: Option<Vec<HeldItem>>,
}

/// The deferral of one program.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(super) struct DeferredStores {
    pub(super) ops: Vec<OpDeferral>,
    /// Held values stored at the end of the program.
    pub(super) end: Vec<HeldStore>,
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

fn access(op: &LinearOp, load_slot: Option<usize>) -> Access {
    match op {
        LinearOp::StoreOutput { src } => Access::Store(vec![*src]),
        LinearOp::StoreOutputRange {
            start,
            count,
            stride,
        } if *count <= HELD_RANGE_MAX => {
            Access::Store((0..*count).map(|k| start + (k * stride) as Reg).collect())
        }
        // A load whose index a shared function reads from its arguments may
        // read any slot.
        LinearOp::LoadY { .. } if load_slot.is_some() => Access::Barrier,
        LinearOp::LoadY { index, .. } => Access::Pure(vec![*index]),
        LinearOp::TensorLoad {
            input: solve::TensorInputKind::Y,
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
) -> Vec<HeldItem> {
    let mut items = Vec::with_capacity(sources.len());
    for (&src, &slot) in sources.iter().zip(slots) {
        let local = *next_local;
        *next_local += 1;
        items.push(HeldItem::Hold { local, src });
        held.push(HeldStore { slot, local });
        if held.len() == FLUSH_AT {
            items.push(HeldItem::Flush(std::mem::take(held)));
        }
    }
    items
}

/// The deferral of `program`, whose operation `i` stores to `slots[i]` (one
/// slot per stored register, empty for an operation that stores nothing)
/// and whose loads read their index from argument `load_slots[i]` when one
/// is given. `target_read` says whether the program's coordinate loads read
/// the array its stores write (the coordinate itself), so that a load of a
/// held slot stores it first; an output array no operation reads has none.
pub(super) fn defer_stores(
    program: &[LinearOp],
    slots: &[Vec<usize>],
    load_slots: &[Option<usize>],
    target_read: bool,
) -> DeferredStores {
    let mut held: Vec<HeldStore> = Vec::new();
    let mut next_local = 0usize;
    let mut ops = Vec::with_capacity(program.len());
    for (index, op) in program.iter().enumerate() {
        let op_slots = slots.get(index).map(Vec::as_slice).unwrap_or(&[]);
        let mut deferral = OpDeferral::default();
        match access(op, load_slots.get(index).copied().flatten()) {
            Access::Store(sources) if sources.len() == op_slots.len() => {
                deferral.held = Some(hold_stores(&sources, op_slots, &mut held, &mut next_local));
            }
            Access::Pure(reads) => {
                let reads_held = target_read
                    && reads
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
