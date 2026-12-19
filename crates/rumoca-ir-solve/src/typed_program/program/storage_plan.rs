//! Host storage plan of one checked typed program.
//!
//! Where each slot and register of a program body lives is decided once,
//! from the issued body, when the program is assembled: an emitter prints
//! the placement it is handed and decides nothing. A program replayed from
//! its wire form assembles its plan again, so no serialized plan is trusted.
//!
//! Slot and register placements describe portable ownership: immutable input
//! views or owned values. The resolved home plan then issues input/output
//! aliases, shared frame cells, and address-free scalar lifetimes. A scalar
//! home has no frame cell; consumers of physical homes print that decision.
//! Fusion-extended readers and the actual alias context participate in the
//! decision, including the separate observation context.

mod aliases;
mod assigned_payloads;
mod cells;
mod fusion;
mod host_workspace;
mod scalar;

use serde::Serialize;

#[cfg(test)]
pub(in crate::typed_program) use aliases::observation_cascades;
pub use aliases::{SolveAliasPlan, SolveRegisterHome};
pub use cells::{SolveFrameCells, SolveFrameCellsRequest};
pub use fusion::{SOLVE_STATIC_MATRIX_WORK, SolveFusedRegister, SolveFusionPlan};
pub use scalar::SolveScalarLifetime;

use crate::typed_program::types::SolveValueKind;

use super::{
    SolveOperation, SolveRegisterId, SolveSlot, SolveSpannedOperation, SolveStorageClass,
    SolveValueType,
};

/// The serde name of a value derived from content that is serialized beside
/// it. Wire formats see it as its value; the block digest leaves it out, so a
/// derived plan is not hashed a second time.
pub(in crate::typed_program) const DERIVED: &str = "rumoca.solve.derived";

/// Serialize `value` as derived content (see [`DERIVED`]).
pub(super) fn derived<T: Serialize, S: serde::Serializer>(
    value: &T,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    serializer.serialize_newtype_struct(DERIVED, value)
}

/// Where one slot of a program body lives.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "placement", rename_all = "snake_case")]
pub enum SolveSlotPlacement {
    /// The caller's array for input `argument`, read in place.
    Argument { argument: usize },
    /// An owned frame array of `extent` elements, copied in from input
    /// `argument` when the slot is an input.
    Frame {
        extent: u32,
        argument: Option<usize>,
    },
}

/// Where one register of a program body lives.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "placement", rename_all = "snake_case")]
pub enum SolveRegisterPlacement {
    /// A read-only view of `slot`, itself the caller's array.
    View { slot: usize },
    /// An owned frame array of `extent` elements.
    Frame { extent: u32 },
}

/// The issued placement of every slot and register of one program body.
/// Only assembly issues one; a caller reads it from
/// [`TypedProgram::storage_plan`](super::TypedProgram::storage_plan).
///
/// ```
/// fn issued(program: &rumoca_ir_solve::TypedProgram) -> &rumoca_ir_solve::SolveStoragePlan {
///     program.storage_plan()
/// }
/// ```
///
/// ```compile_fail
/// let _: rumoca_ir_solve::SolveStoragePlan = Default::default();
/// ```
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveStoragePlan {
    slots: Box<[SolveSlotPlacement]>,
    /// Whether the body contains a store to each typed slot.
    stored_slots: Box<[bool]>,
    registers: Box<[SolveRegisterPlacement]>,
    element_offsets: Box<[Option<u32>]>,
    fusion: SolveFusionPlan,
    aliases: SolveAliasPlan,
    #[serde(skip)]
    cells: Option<SolveFrameCellsRequest>,
    #[serde(skip_serializing_if = "host_workspace::HostWorkspaceCell::is_empty")]
    host_workspace: host_workspace::HostWorkspaceCell,
    #[serde(skip_serializing_if = "assigned_payloads::AssignedPayloadBorrows::is_empty")]
    assigned_payloads: assigned_payloads::AssignedPayloadBorrows,
}

impl SolveStoragePlan {
    pub(super) fn host(
        slots: &[SolveSlot],
        register_types: &[SolveValueType],
        assigned_state_types: &[SolveValueType],
        operations: &[SolveSpannedOperation],
        last_reads: &[Option<usize>],
    ) -> Self {
        let (stored, writes) = stores_and_writes(slots.len(), register_types.len(), operations);
        let mut inputs = 0;
        let slot_placements: Box<[_]> = slots
            .iter()
            .zip(&stored)
            .map(|(slot, &stored)| {
                let extent = slot.value_type().scalar_count();
                if slot.storage() != SolveStorageClass::Input {
                    return SolveSlotPlacement::Frame {
                        extent,
                        argument: None,
                    };
                }
                let argument = inputs;
                inputs += 1;
                if stored {
                    SolveSlotPlacement::Frame {
                        extent,
                        argument: Some(argument),
                    }
                } else {
                    SolveSlotPlacement::Argument { argument }
                }
            })
            .collect();
        let mut registers: Box<[_]> = register_types
            .iter()
            .map(|value_type| SolveRegisterPlacement::Frame {
                extent: value_type.scalar_count(),
            })
            .collect();
        for issued in operations {
            if let SolveOperation::Load { destination, slot } = &issued.operation
                && matches!(
                    slot_placements.get(slot.index()),
                    Some(SolveSlotPlacement::Argument { .. })
                )
                && writes.get(destination.index()) == Some(&1)
                && let Some(placement) = registers.get_mut(destination.index())
            {
                *placement = SolveRegisterPlacement::View { slot: slot.index() };
            }
        }
        let views = aliases::input_views(slots, register_types, operations);
        let fusion = SolveFusionPlan::of(register_types, operations, last_reads, &views);
        let aliases = SolveAliasPlan::of(slots, register_types, operations, &fusion, &[]);
        let cells = cells::frame_cell_request(
            register_types,
            operations,
            fusion.last_reads(),
            aliases.registers(),
        );
        let assigned_payloads = assigned_payloads::AssignedPayloadBorrows::of(
            register_types,
            assigned_state_types,
            operations,
            aliases.registers(),
        );
        Self {
            assigned_payloads,
            slots: slot_placements,
            stored_slots: stored.into_boxed_slice(),
            registers,
            element_offsets: element_offsets(register_types, operations),
            fusion,
            aliases,
            cells,
            host_workspace: Default::default(),
        }
    }

    #[must_use]
    pub fn slots(&self) -> &[SolveSlotPlacement] {
        &self.slots
    }

    #[must_use]
    pub fn registers(&self) -> &[SolveRegisterPlacement] {
        &self.registers
    }

    /// The row-major scalar offset, inside its aggregate, of each element
    /// read or update whose bounds check cannot fail, by operation index;
    /// `None` for every other operation. Such an access indexes directly.
    #[must_use]
    pub fn element_offsets(&self) -> &[Option<u32>] {
        &self.element_offsets
    }

    /// The registers a target may evaluate inside a later loop instead of
    /// storing, and the last reads that follow.
    #[must_use]
    pub fn fusion(&self) -> &SolveFusionPlan {
        &self.fusion
    }

    /// Where each register lives once the alias rules are applied, for an
    /// entry whose output cells only the body's stores write. An observation
    /// entry uses its owner's
    /// [`observation_aliases`](crate::SolvePureCallOwner::observation_aliases).
    #[must_use]
    pub fn aliases(&self) -> &SolveAliasPlan {
        &self.aliases
    }

    /// Assigned input ordinals read by this body or its nested regions, in
    /// interface order. Unread cells may be left untouched on region entry.
    pub fn read_assigned_inputs(&self) -> impl Iterator<Item = usize> + '_ {
        self.assigned_payloads.read_inputs.iter().copied()
    }

    /// Register and assigned-state output for each producer whose payload can
    /// be built in the checked region's private output storage.
    pub fn private_assigned_publications(&self) -> impl Iterator<Item = (usize, usize)> + '_ {
        self.assigned_payloads.publications()
    }

    /// The lifetimes of the groups homed in the body's own frame cells.
    #[must_use]
    #[cfg(test)]
    pub(in crate::typed_program) fn cells(&self) -> SolveFrameCells {
        self.frame_cell_request()
            .expect("valid test frame request")
            .fixture()
    }

    pub fn frame_cell_request(&self) -> Option<&SolveFrameCellsRequest> {
        self.cells.as_ref()
    }
}

impl super::TypedProgram {
    /// Where each slot and register of this body lives, issued once at
    /// assembly; emitters print it.
    #[must_use]
    pub fn storage_plan(&self) -> &SolveStoragePlan {
        &self.storage
    }
}

/// Whether the body stores each slot, and how many operations define each
/// register.
fn stores_and_writes(
    slots: usize,
    registers: usize,
    operations: &[SolveSpannedOperation],
) -> (Vec<bool>, Vec<usize>) {
    let mut stored = vec![false; slots];
    let mut writes = vec![0_usize; registers];
    let mut count = |register: super::SolveRegisterId| {
        if let Some(count) = writes.get_mut(register.index()) {
            *count += 1;
        }
    };
    for issued in operations {
        if let SolveOperation::Store { slot, .. } = &issued.operation
            && let Some(flag) = stored.get_mut(slot.index())
        {
            *flag = true;
        }
        issued.operation.visit_output_registers(&mut count);
    }
    (stored, writes)
}

/// The static offset of each `ProjectElementDynamic` and `UpdateElement`
/// whose one-based indices are all Integer constants defined earlier in this
/// body and within the aggregate's extents (see
/// [`SolveStoragePlan::element_offsets`]).
fn element_offsets(
    register_types: &[SolveValueType],
    operations: &[SolveSpannedOperation],
) -> Box<[Option<u32>]> {
    let mut constants = vec![None; register_types.len()];
    operations
        .iter()
        .map(|issued| match &issued.operation {
            SolveOperation::Constant { destination, value } => {
                if let (SolveValueKind::Integer(value), Some(known)) =
                    (value.kind(), constants.get_mut(destination.index()))
                {
                    *known = Some(value);
                }
                None
            }
            SolveOperation::ProjectElementDynamic {
                aggregate, indices, ..
            }
            | SolveOperation::UpdateElement {
                aggregate, indices, ..
            } => static_offset(register_types, &constants, *aggregate, indices),
            _ => None,
        })
        .collect()
}

/// Row-major offset of constant one-based `indices` into `aggregate`, if
/// every index is a known constant within its extent.
fn static_offset(
    register_types: &[SolveValueType],
    constants: &[Option<i64>],
    aggregate: SolveRegisterId,
    indices: &[SolveRegisterId],
) -> Option<u32> {
    let dimensions = register_types.get(aggregate.index())?.dimensions();
    if indices.len() != dimensions.len() {
        return None;
    }
    indices
        .iter()
        .zip(dimensions)
        .try_fold(0_u32, |offset, (index, &extent)| {
            let value = u32::try_from((*constants.get(index.index())?)?).ok()?;
            (1..=extent)
                .contains(&value)
                .then(|| offset.checked_mul(extent)?.checked_add(value - 1))
                .flatten()
        })
}

impl super::TypedProgram {
    /// Request frame cells under already-issued homes for another entry.
    pub(in crate::typed_program) fn frame_cell_request_for(
        &self,
        aliases: &SolveAliasPlan,
    ) -> Option<SolveFrameCellsRequest> {
        cells::frame_cell_request(
            self.register_types(),
            self.operations(),
            self.storage_plan().fusion().last_reads(),
            aliases.registers(),
        )
    }
}
