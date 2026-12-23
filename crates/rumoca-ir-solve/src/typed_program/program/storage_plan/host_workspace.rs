//! Requirements and checked offsets for an instance-owned typed frame.

use std::sync::OnceLock;

use serde::{Serialize, Serializer};

use crate::workspace_ranges::{WorkspaceLifetime, check_ranges};

use super::super::TypedProgram;
use super::{SolveFrameCells, SolveRegisterPlacement, SolveSlotPlacement, SolveValueType};

const CELL_BYTES: usize = 8;

/// SOLVE-C152: the frame of one invocation. An array without a placement is
/// a target-local array and takes no frame bytes.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct HostFrame {
    /// The child slice starts where this invocation's storage ends.
    child_offset: usize,
    slots: Vec<Option<HostArray>>,
    registers: Vec<Option<HostArray>>,
    payloads: Vec<Option<HostArray>>,
    /// The local budget the placement was decided under.
    #[serde(skip)]
    local_budget: u64,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
struct HostArray {
    offset: usize,
}

/// SOLVE-C152: which arrays are target-local. Arrays are taken in ascending
/// cell bytes (a stable order, so ties keep slot, register, payload order),
/// and each is local while the running total stays within the budget.
fn local_arrays(widths: &[usize], budget: u64) -> Vec<bool> {
    let mut order = (0..widths.len())
        .filter(|&index| widths[index] != 0)
        .collect::<Vec<_>>();
    order.sort_by_key(|&index| widths[index]);
    let mut local = vec![false; widths.len()];
    let mut total = 0u64;
    for index in order {
        total = total.saturating_add((widths[index] * CELL_BYTES) as u64);
        local[index] = total <= budget;
    }
    local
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

/// Frame arrays that overlap by construction stay pinned until the call
/// returns; target-local arrays request no range.
struct SolveHostFrameRequest {
    lifetimes: Vec<WorkspaceLifetime>,
    shared: Vec<Option<usize>>,
    slots: usize,
    local_budget: u64,
}

impl SolveHostFrameRequest {
    fn new(
        slots: &[SolveSlotPlacement],
        registers: &[SolveRegisterPlacement],
        assigned: &[SolveValueType],
        cells: Option<&SolveFrameCells>,
        local_budget: u64,
    ) -> Option<Self> {
        let slot_widths = slots.iter().map(|slot| match slot {
            SolveSlotPlacement::Argument { .. } => 0,
            SolveSlotPlacement::Frame { extent, .. } => array_width(*extent),
        });
        let register_widths = registers.iter().map(|register| match register {
            SolveRegisterPlacement::View { .. } => 0,
            SolveRegisterPlacement::Frame { extent } => array_width(*extent),
        });
        let payload_widths = assigned.iter().map(|ty| array_width(ty.scalar_count()));
        let widths = slot_widths
            .chain(register_widths)
            .chain(payload_widths)
            .collect::<Vec<_>>();
        let local = local_arrays(&widths, local_budget);
        let frame_widths = widths
            .iter()
            .zip(&local)
            .map(|(&width, &local)| if local { 0 } else { width })
            .collect::<Vec<_>>();
        let (slot_frames, rest) = frame_widths.split_at(slots.len());
        let (register_frames, payload_frames) = rest.split_at(registers.len());
        // Only frame registers keep the cells they own in the shared prefix.
        let shared = (0..registers.len())
            .map(|index| {
                Some(cells?.offsets()[index]? as usize).filter(|_| register_frames[index] != 0)
            })
            .collect::<Vec<_>>();
        let prefix = shared_extent(&shared, register_frames)?;
        let lifetimes = std::iter::once(prefix)
            .chain(slot_frames.iter().copied())
            .chain(
                register_frames
                    .iter()
                    .zip(&shared)
                    .map(|(&width, offset)| if offset.is_some() { 0 } else { width }),
            )
            .chain(payload_frames.iter().copied())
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
            local_budget,
        })
    }

    fn check(&self, (offsets, extent): (&[usize], usize)) -> Option<HostFrame> {
        check_ranges(&self.lifetimes, offsets, extent)?;
        let child_offset = extent.checked_mul(CELL_BYTES)?;
        let base = *offsets.first()?;
        let mut placements =
            offsets
                .iter()
                .zip(&self.lifetimes)
                .skip(1)
                .map(|(&offset, lifetime)| {
                    (lifetime.width > 0).then(|| HostArray {
                        offset: offset * CELL_BYTES,
                    })
                });
        let slots = placements.by_ref().take(self.slots).collect();
        let registers = self
            .shared
            .iter()
            .zip(placements.by_ref().take(self.shared.len()))
            .map(|(&shared, pinned)| {
                shared
                    .map(|cell| HostArray {
                        offset: (base + cell) * CELL_BYTES,
                    })
                    .or(pinned)
            })
            .collect();
        Some(HostFrame {
            child_offset,
            slots,
            registers,
            payloads: placements.collect(),
            local_budget: self.local_budget,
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
    /// Bytes of one host-frame cell: every issued offset is a multiple.
    pub const HOST_CELL_BYTES: usize = CELL_BYTES;

    /// Issue just the frame used at each occurrence. The external placer
    /// proposes ranges for both the native cells and the enclosing frame;
    /// arrays within the target's `local_budget` stay local (SOLVE-C152).
    pub fn prepare_host_workspace(
        &self,
        place: impl Fn(&[WorkspaceLifetime]) -> Option<(Vec<usize>, usize)>,
        local_budget: u64,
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
                storage.registers(),
                body.assigned_state_types(),
                cells.as_ref(),
                local_budget,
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::SolveScalarType;

    fn real(count: u32) -> SolveValueType {
        let arithmetic = crate::SolveArithmeticProfile::construct(
            crate::SolveRealFormat::Binary64,
            crate::SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
        );
        let real = SolveScalarType::real(arithmetic);
        if count == 1 {
            SolveValueType::scalar(real)
        } else {
            SolveValueType::tensor(real, vec![count]).unwrap()
        }
    }

    #[test]
    fn arrays_are_local_while_the_ascending_total_fits_the_budget() {
        // Cell bytes 0, 48, 24, 16, 16: ascending running totals 16, 32, 56, 104.
        let widths = [0, 6, 3, 2, 2];
        assert_eq!(local_arrays(&widths, 0), [false; 5]);
        assert_eq!(local_arrays(&widths, 32), [false, false, false, true, true]);
        assert_eq!(local_arrays(&widths, 56), [false, false, true, true, true]);
        assert_eq!(local_arrays(&widths, 104), [false, true, true, true, true]);
    }

    #[test]
    fn local_arrays_take_no_frame_bytes() {
        let slots = [SolveSlotPlacement::Frame {
            extent: 6,
            argument: None,
        }];
        let registers = [
            SolveRegisterPlacement::Frame { extent: 3 },
            SolveRegisterPlacement::Frame { extent: 1 },
            SolveRegisterPlacement::Frame { extent: 2 },
            SolveRegisterPlacement::View { slot: 0 },
        ];
        let payloads = [real(2)];
        let place = |request: &SolveHostFrameRequest| {
            let mut next = 0;
            let offsets = request
                .lifetimes
                .iter()
                .map(|lifetime| {
                    let offset = next;
                    next += lifetime.width;
                    offset
                })
                .collect::<Vec<_>>();
            request.check((&offsets, next)).unwrap()
        };
        let all = SolveHostFrameRequest::new(&slots, &registers, &payloads, None, 0).unwrap();
        let frame = place(&all);
        assert_eq!(frame.child_offset, (6 + 3 + 2 + 2) * CELL_BYTES);
        assert!(frame.registers[1].is_none());
        assert!(frame.registers[3].is_none());
        // The two-cell register and payload fit 32 bytes and stay local.
        let some = SolveHostFrameRequest::new(&slots, &registers, &payloads, None, 32).unwrap();
        let frame = place(&some);
        assert_eq!(frame.child_offset, (6 + 3) * CELL_BYTES);
        assert!(frame.slots[0].is_some() && frame.registers[0].is_some());
        assert!(frame.registers[2].is_none() && frame.payloads[0].is_none());
        assert_eq!(frame.local_budget, 32);
    }
}
