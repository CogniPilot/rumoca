//! Byte ranges for an instance-owned typed-program frame.

use serde::Serialize;

use crate::workspace_ranges::{WorkspaceLifetime, place_workspace_ranges};

use super::{SolveFrameCells, SolveSlotPlacement, SolveValueType};

const CELL_BYTES: usize = 8;

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub(super) struct HostWorkspace {
    pub(super) shared: HostFrame,
    pub(super) isolated: HostFrame,
}

/// Arrays use aligned positions in an untyped, caller-owned workspace. Scalar
/// temporaries remain ordinary host locals.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
pub(super) struct HostFrame {
    /// The child slice starts where this invocation’s storage ends.
    #[serde(rename = "child_offset")]
    pub(super) bytes: usize,
    slots: Vec<Option<usize>>,
    registers: Vec<Option<usize>>,
    payloads: Vec<Option<usize>>,
}

impl HostWorkspace {
    pub(super) fn needs_no_storage(layout: &Option<Self>) -> bool {
        layout
            .as_ref()
            .is_some_and(|layout| layout.isolated.bytes == 0)
    }

    pub(super) fn new(
        slots: &[SolveSlotPlacement],
        registers: &[SolveValueType],
        assigned: &[SolveValueType],
        cells: &SolveFrameCells,
    ) -> Option<Self> {
        let has_array = slots
            .iter()
            .any(|slot| matches!(slot, SolveSlotPlacement::Frame { extent, .. } if *extent > 1))
            || registers
                .iter()
                .chain(assigned)
                .any(|ty| ty.scalar_count() > 1);
        if !has_array {
            return Some(Self {
                shared: HostFrame::default(),
                isolated: HostFrame::default(),
            });
        }
        Some(Self {
            shared: HostFrame::new(slots, registers, assigned, Some(cells))?,
            // A region with caller-owned edits retains distinct registers
            // because its specialized writes do not use the normal aliases.
            isolated: HostFrame::new(slots, registers, assigned, None)?,
        })
    }
}

impl HostFrame {
    fn new(
        slots: &[SolveSlotPlacement],
        registers: &[SolveValueType],
        assigned: &[SolveValueType],
        cells: Option<&SolveFrameCells>,
    ) -> Option<Self> {
        let registers_width = registers
            .iter()
            .map(|ty| array_width(ty.scalar_count()))
            .collect::<Vec<_>>();
        let shared = (0..registers.len())
            .map(|index| {
                Some(cells?.offsets()[index]? as usize).filter(|_| registers_width[index] > 0)
            })
            .collect::<Vec<_>>();
        let prefix = shared_extent(&shared, &registers_width)?;
        let widths = std::iter::once(prefix)
            .chain(slots.iter().map(|slot| match slot {
                SolveSlotPlacement::Argument { .. } => 0,
                SolveSlotPlacement::Frame { extent, .. } => array_width(*extent),
            }))
            .chain(
                registers_width
                    .iter()
                    .zip(&shared)
                    .map(|(&width, offset)| if offset.is_some() { 0 } else { width }),
            )
            .chain(assigned.iter().map(|ty| array_width(ty.scalar_count())))
            .collect::<Vec<_>>();
        let pinned = widths
            .iter()
            .map(|&width| WorkspaceLifetime {
                width,
                first: 0,
                last: 0,
            })
            .collect::<Vec<_>>();
        let (offsets, extent) = place_workspace_ranges(&pinned)?;
        let bytes = extent.checked_mul(CELL_BYTES)?;
        let mut placements = offsets
            .into_iter()
            .zip(widths)
            .skip(1)
            .map(|(offset, width)| (width > 0).then_some(offset * CELL_BYTES));
        let slot_offsets = placements.by_ref().take(slots.len()).collect();
        let register_offsets = shared
            .into_iter()
            .zip(placements.by_ref().take(registers.len()))
            .map(|(shared, pinned)| shared.map(|offset| offset * CELL_BYTES).or(pinned))
            .collect();
        Some(Self {
            bytes,
            slots: slot_offsets,
            registers: register_offsets,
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

impl super::super::TypedProgram {
    /// Maximum bytes the body may reserve for one invocation.
    pub(crate) fn host_frame_bytes(&self) -> Option<u64> {
        let workspace = self.storage_plan().host_workspace.as_ref()?;
        u64::try_from(workspace.shared.bytes.max(workspace.isolated.bytes)).ok()
    }
}
