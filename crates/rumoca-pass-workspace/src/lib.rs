//! First-fit placement for the live ranges issued by Solve programs.

use std::cmp::Reverse;
use std::collections::{BTreeMap, BinaryHeap};

/// A contiguous value's extent and inclusive program lifetime.
pub struct WorkspaceLifetime {
    pub width: usize,
    pub first: usize,
    pub last: usize,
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
