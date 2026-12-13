//! Requirements and checked offsets for an instance-owned typed frame.

use std::sync::OnceLock;

use serde::{Serialize, Serializer};

use crate::workspace_ranges::{WorkspaceLifetime, check_ranges};

use super::super::TypedProgram;
use super::{SolveFrameCells, SolveSlotPlacement, SolveValueType};

const CELL_BYTES: usize = 8;

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct HostWorkspace {
    shared: HostFrame,
    isolated: HostFrame,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct HostFrame {
    /// The child slice starts where this invocation's storage ends.
    child_offset: usize,
    slots: Vec<Option<usize>>,
    registers: Vec<Option<usize>>,
    payloads: Vec<Option<usize>>,
}

/// Placement is derived, so whether it has been prepared never changes the
/// identity of a program or the typed operations recorded on the wire.
#[derive(Debug, Clone, Default)]
pub(super) struct HostWorkspaceCell(OnceLock<HostWorkspace>);

impl HostWorkspaceCell {
    pub(super) fn is_empty(&self) -> bool {
        self.0.get().is_none()
    }
}

impl PartialEq for HostWorkspaceCell {
    fn eq(&self, _other: &Self) -> bool {
        true
    }
}

impl Eq for HostWorkspaceCell {}

impl Serialize for HostWorkspaceCell {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.0.get().serialize(serializer)
    }
}

/// A request for both frame variants of a particular typed program.
pub struct SolveHostWorkspaceRequest<'a> {
    program: &'a TypedProgram,
    shared: SolveHostFrameRequest,
    isolated: SolveHostFrameRequest,
}

impl SolveHostWorkspaceRequest<'_> {
    pub fn frames(&self) -> [&SolveHostFrameRequest; 2] {
        [&self.shared, &self.isolated]
    }

    pub fn check(self, proposed: [(&[usize], usize); 2]) -> Option<()> {
        let [shared, isolated] = proposed;
        let layout = HostWorkspace {
            shared: self.shared.check(shared)?,
            isolated: self.isolated.check(isolated)?,
        };
        let cache = &self.program.storage_plan().host_workspace.0;
        (cache.get_or_init(|| layout.clone()) == &layout).then_some(())
    }
}

/// Values that overlap by construction stay pinned until the call returns.
pub struct SolveHostFrameRequest {
    lifetimes: Vec<WorkspaceLifetime>,
    shared: Vec<Option<usize>>,
    slots: usize,
}

impl SolveHostFrameRequest {
    fn new(
        slots: &[SolveSlotPlacement],
        registers: &[SolveValueType],
        assigned: &[SolveValueType],
        cells: Option<&SolveFrameCells>,
    ) -> Option<Self> {
        let register_widths = registers
            .iter()
            .map(|ty| array_width(ty.scalar_count()))
            .collect::<Vec<_>>();
        let shared = (0..registers.len())
            .map(|index| {
                Some(cells?.offsets()[index]? as usize).filter(|_| register_widths[index] != 0)
            })
            .collect::<Vec<_>>();
        let prefix = shared_extent(&shared, &register_widths)?;
        let lifetimes = std::iter::once(prefix)
            .chain(slots.iter().map(|slot| match slot {
                SolveSlotPlacement::Argument { .. } => 0,
                SolveSlotPlacement::Frame { extent, .. } => array_width(*extent),
            }))
            .chain(
                register_widths
                    .iter()
                    .zip(&shared)
                    .map(|(&width, offset)| if offset.is_some() { 0 } else { width }),
            )
            .chain(assigned.iter().map(|ty| array_width(ty.scalar_count())))
            .map(|width| WorkspaceLifetime {
                width,
                first: 0,
                last: 0,
            })
            .collect();
        Some(Self {
            lifetimes,
            shared,
            slots: slots.len(),
        })
    }

    pub fn lifetimes(&self) -> &[WorkspaceLifetime] {
        &self.lifetimes
    }

    fn check(&self, (offsets, extent): (&[usize], usize)) -> Option<HostFrame> {
        check_ranges(&self.lifetimes, offsets, extent)?;
        let child_offset = extent.checked_mul(CELL_BYTES)?;
        let base = *offsets.first()?;
        let mut placements = offsets
            .iter()
            .zip(&self.lifetimes)
            .skip(1)
            .map(|(&offset, lifetime)| (lifetime.width > 0).then_some(offset * CELL_BYTES));
        let slots = placements.by_ref().take(self.slots).collect();
        let registers = self
            .shared
            .iter()
            .zip(placements.by_ref().take(self.shared.len()))
            .map(|(&shared, pinned)| shared.map(|offset| (base + offset) * CELL_BYTES).or(pinned))
            .collect();
        Some(HostFrame {
            child_offset,
            slots,
            registers,
            payloads: placements.collect(),
        })
    }
}

fn array_width(scalars: u32) -> usize {
    if scalars > 1 { scalars as usize } else { 0 }
}

fn shared_extent(offsets: &[Option<usize>], widths: &[usize]) -> Option<usize> {
    offsets
        .iter()
        .zip(widths)
        .try_fold(0, |extent, (&offset, &width)| match offset {
            Some(offset) => Some(extent.max(offset.checked_add(width)?)),
            None => Some(extent),
        })
}

impl TypedProgram {
    /// Construct host frame requests from the same checked native cell groups.
    pub fn host_workspace_request(
        &self,
        cell_offsets: &[usize],
        cell_extent: usize,
    ) -> Option<SolveHostWorkspaceRequest<'_>> {
        let storage = self.storage_plan();
        let cells = storage
            .frame_cell_request()?
            .check(cell_offsets, cell_extent)?;
        let slots = storage.slots();
        let registers = self.register_types();
        let assigned = self.assigned_state_types();
        Some(SolveHostWorkspaceRequest {
            program: self,
            shared: SolveHostFrameRequest::new(slots, registers, assigned, Some(&cells))?,
            // Editing a caller's fold carry uses distinct registers because
            // these specialized writes do not follow the ordinary aliases.
            isolated: SolveHostFrameRequest::new(slots, registers, assigned, None)?,
        })
    }

    pub(crate) fn host_frame_bytes(&self) -> Option<u64> {
        let workspace = self.storage_plan().host_workspace.0.get()?;
        u64::try_from(
            workspace
                .shared
                .child_offset
                .max(workspace.isolated.child_offset),
        )
        .ok()
    }
}
