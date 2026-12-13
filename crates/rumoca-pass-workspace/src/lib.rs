//! First-fit placement for the live ranges issued by Solve programs.

use std::cmp::Reverse;
use std::collections::{BTreeMap, BinaryHeap};

use rumoca_ir_solve::visitor::{SolveVisitor, walk_typed_program};
use rumoca_ir_solve::workspace_ranges::WorkspaceLifetime;
use rumoca_ir_solve::{SolveFrameCells, SolveFrameCellsRequest, TypedProgram};

/// Compact a scalar program using its checked register-range request.
pub fn pack_registers(
    program: &[rumoca_ir_solve::LinearOp],
) -> Option<Vec<rumoca_ir_solve::LinearOp>> {
    let request = rumoca_ir_solve::RegisterPackingRequest::new(program)?;
    let (offsets, extent) = place_workspace_ranges(request.lifetimes())?;
    request.check(&offsets, extent)
}

/// Place outlined event bodies in child-first catalog order.
pub fn conditional_workspaces(
    catalog: &rumoca_ir_solve::ConditionalRegionCatalog,
) -> Option<Vec<rumoca_ir_solve::ConditionalWorkspace>> {
    let mut issued = Vec::with_capacity(catalog.bodies().len());
    for index in 0..catalog.bodies().len() {
        let lifetimes = catalog.workspace_request(index, &issued)?;
        let (offsets, extent) = place_workspace_ranges(&lifetimes)?;
        issued.push(catalog.check_workspace(index, &issued, &offsets, extent)?);
    }
    Some(issued)
}

pub fn event_workspace(
    request: &rumoca_ir_solve::fmi::EventWorkspaceRequest,
) -> Option<rumoca_ir_solve::fmi::EventWorkspace> {
    let (offsets, extent) = place_workspace_ranges(request.lifetimes())?;
    request.check(&offsets, extent)
}

/// Prepare checked frame cells used by the native and C targets.
pub fn frame_cells(request: &SolveFrameCellsRequest) -> Option<SolveFrameCells> {
    let (offsets, extent) = place_workspace_ranges(request.lifetimes())?;
    request.check(&offsets, extent)
}

/// Place a typed body and its nested regions, including a specialized clone.
pub fn prepare_host_program(program: &TypedProgram) -> Option<()> {
    PrepareHostWorkspace.visit_typed_program(program).ok()
}

struct PrepareHostWorkspace;

impl SolveVisitor for PrepareHostWorkspace {
    type Error = ();

    fn visit_typed_program(&mut self, program: &TypedProgram) -> Result<(), Self::Error> {
        place_host_frame(program).ok_or(())?;
        walk_typed_program(self, program)
    }
}

fn place_host_frame(program: &TypedProgram) -> Option<()> {
    let cells = program.storage_plan().frame_cell_request()?;
    let (offsets, extent) = place_workspace_ranges(cells.lifetimes())?;
    let request = program.host_workspace_request(&offsets, extent)?;
    let [shared, isolated] = request.frames();
    let (shared_offsets, shared_extent) = place_workspace_ranges(shared.lifetimes())?;
    let (isolated_offsets, isolated_extent) = place_workspace_ranges(isolated.lifetimes())?;
    request.check([
        (&shared_offsets, shared_extent),
        (&isolated_offsets, isolated_extent),
    ])
}

/// Offsets in input order and the extent of the entire workspace.
/// The original order breaks ties at a shared first operation. A range
/// remains live through its last read, including any writes by that operation.
pub fn place_workspace_ranges(lifetimes: &[WorkspaceLifetime]) -> Option<(Vec<usize>, usize)> {
    let mut order = (0..lifetimes.len()).collect::<Vec<_>>();
    order.sort_unstable_by_key(|&index| (lifetimes[index].first, index));
    let mut offsets = vec![0; lifetimes.len()];
    let mut live = BinaryHeap::<Reverse<(usize, usize, usize)>>::new();
    let mut free = BTreeMap::new();
    let mut extent = 0usize;
    for index in order {
        let value = &lifetimes[index];
        if value.width == 0 {
            continue;
        }
        while live.peek().is_some_and(|entry| entry.0.0 < value.first) {
            let Reverse((_, base, width)) = live.pop()?;
            release(&mut free, base, width)?;
        }
        let base = allocate(&mut free, &mut extent, value.width)?;
        offsets[index] = base;
        live.push(Reverse((value.last, base, value.width)));
    }
    Some((offsets, extent))
}

/// Take the lowest fitting free range, or grow the extent.
fn allocate(free: &mut BTreeMap<usize, usize>, extent: &mut usize, width: usize) -> Option<usize> {
    if let Some((&base, &available)) = free.iter().find(|&(_, &size)| size >= width) {
        free.remove(&base);
        if available > width {
            free.insert(base.checked_add(width)?, available - width);
        }
        return Some(base);
    }
    let base = *extent;
    *extent = extent.checked_add(width)?;
    Some(base)
}

/// Return a range and merge its adjacent free neighbors.
fn release(free: &mut BTreeMap<usize, usize>, mut base: usize, mut width: usize) -> Option<()> {
    if let Some((&previous, &available)) = free.range(..base).next_back()
        && previous.checked_add(available)? == base
    {
        free.remove(&previous);
        base = previous;
        width = width.checked_add(available)?;
    }
    if let Some(available) = free.remove(&base.checked_add(width)?) {
        width = width.checked_add(available)?;
    }
    free.insert(base, width);
    Some(())
}
