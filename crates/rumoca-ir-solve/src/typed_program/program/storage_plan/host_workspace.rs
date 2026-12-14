//! Requirements and checked offsets for an instance-owned typed frame.

use std::sync::OnceLock;

use serde::{Serialize, Serializer};

use crate::workspace_ranges::{WorkspaceLifetime, check_ranges};

use super::super::TypedProgram;
use super::{SolveFrameCells, SolveSlotPlacement, SolveValueType};

const CELL_BYTES: usize = 8;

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
pub(super) struct HostWorkspaceCell(OnceLock<HostFrame>);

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

/// Values that overlap by construction stay pinned until the call returns.
struct SolveHostFrameRequest {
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
    /// Issue just the frame used at each occurrence. The external placer
    /// proposes ranges for both the native cells and the enclosing frame.
    pub fn prepare_host_workspace(
        &self,
        place: impl Fn(&[WorkspaceLifetime]) -> Option<(Vec<usize>, usize)>,
    ) -> Option<()> {
        self.visit_host_frames(&mut |body, isolated| {
            let storage = body.storage_plan();
            let cells = if isolated {
                None
            } else {
                let request = storage.frame_cell_request()?;
                let (offsets, extent) = place(request.lifetimes())?;
                Some(request.check(&offsets, extent)?)
            };
            let request = SolveHostFrameRequest::new(
                storage.slots(),
                body.register_types(),
                body.assigned_state_types(),
                cells.as_ref(),
            )?;
            let (offsets, extent) = place(&request.lifetimes)?;
            let frame = request.check((&offsets, extent))?;
            let cache = &storage.host_workspace.0;
            (cache.get_or_init(|| frame.clone()) == &frame).then_some(())
        })
    }

    pub(crate) fn host_frame_bytes(&self) -> Option<u64> {
        u64::try_from(self.storage_plan().host_workspace.0.get()?.child_offset).ok()
    }
}
