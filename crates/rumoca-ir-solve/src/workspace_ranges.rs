//! First-fit placement for the live ranges issued by Solve programs.

/// A contiguous value's extent and inclusive program lifetime.
pub(crate) struct WorkspaceLifetime {
    pub(crate) width: usize,
    pub(crate) first: usize,
    pub(crate) last: usize,
}

#[derive(Clone, Copy)]
struct Range {
    base: usize,
    width: usize,
}

/// Offsets in input order and the extent of the entire workspace.
/// The original order breaks ties at a shared first operation. A range
/// remains live through its last read, including any writes by that operation.
pub(crate) fn place_workspace_ranges(
    lifetimes: &[WorkspaceLifetime],
) -> Option<(Vec<usize>, usize)> {
    let mut order = (0..lifetimes.len()).collect::<Vec<_>>();
    order.sort_unstable_by_key(|&index| (lifetimes[index].first, index));
    let mut offsets = vec![0; lifetimes.len()];
    let mut live = Vec::<(usize, Range)>::new();
    let mut free = Vec::<Range>::new();
    let mut extent = 0usize;
    for index in order {
        let value = &lifetimes[index];
        let (released, retained): (Vec<_>, Vec<_>) =
            live.into_iter().partition(|(last, _)| *last < value.first);
        live = retained;
        for (_, range) in released {
            release(&mut free, range)?;
        }
        let base = allocate(&mut free, &mut extent, value.width)?;
        offsets[index] = base;
        live.push((
            value.last,
            Range {
                base,
                width: value.width,
            },
        ));
    }
    Some((offsets, extent))
}

/// Take the lowest fitting free range, or grow the extent.
fn allocate(free: &mut Vec<Range>, extent: &mut usize, width: usize) -> Option<usize> {
    if let Some(index) = free.iter().position(|range| range.width >= width) {
        let base = free[index].base;
        if free[index].width == width {
            free.remove(index);
        } else {
            free[index].base = base.checked_add(width)?;
            free[index].width -= width;
        }
        return Some(base);
    }
    let base = *extent;
    *extent = extent.checked_add(width)?;
    Some(base)
}

/// Return a range and merge adjacent free ranges in address order.
fn release(free: &mut Vec<Range>, range: Range) -> Option<()> {
    free.push(range);
    free.sort_by_key(|range| range.base);
    let mut merged = Vec::<Range>::with_capacity(free.len());
    for range in free.drain(..) {
        if let Some(previous) = merged.last_mut()
            && previous.base.checked_add(previous.width)? == range.base
        {
            previous.width = previous.width.checked_add(range.width)?;
        } else {
            merged.push(range);
        }
    }
    *free = merged;
    Some(())
}
