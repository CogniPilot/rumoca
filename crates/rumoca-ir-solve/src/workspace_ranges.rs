//! Verify the address space and disjointness of an issued workspace plan.

use std::cmp::Reverse;
use std::collections::{BTreeMap, BinaryHeap};

pub(crate) use rumoca_pass_workspace::WorkspaceLifetime;

/// Place and check one homogeneous workspace plane. Plane selection fixes the
/// element type and alignment before placement, so offsets are in scalar cells.
pub(crate) fn place_workspace_ranges(
    lifetimes: &[WorkspaceLifetime],
) -> Option<(Vec<usize>, usize)> {
    let (offsets, extent) = rumoca_pass_workspace::place_workspace_ranges(lifetimes)?;
    check_ranges(lifetimes, &offsets, extent)?;
    Some((offsets, extent))
}

fn check_ranges(lifetimes: &[WorkspaceLifetime], offsets: &[usize], extent: usize) -> Option<()> {
    if lifetimes.len() != offsets.len() {
        return None;
    }
    let mut order = (0..lifetimes.len()).collect::<Vec<_>>();
    order.sort_unstable_by_key(|&index| (lifetimes[index].first, index));
    let mut live = BinaryHeap::new();
    let mut occupied = BTreeMap::new();
    for index in order {
        let lifetime = &lifetimes[index];
        let base = offsets[index];
        let end = base.checked_add(lifetime.width)?;
        if lifetime.first > lifetime.last || end > extent {
            return None;
        }
        if lifetime.width == 0 {
            continue;
        }
        while let Some(&Reverse((last, finished))) = live.peek()
            && last < lifetime.first
        {
            live.pop();
            occupied.remove(&offsets[finished]);
        }
        if occupied
            .range(..=base)
            .next_back()
            .is_some_and(|(_, &previous_end)| previous_end > base)
            || occupied
                .range(base..)
                .next()
                .is_some_and(|(&next_base, _)| next_base < end)
        {
            return None;
        }
        occupied.insert(base, end);
        live.push(Reverse((lifetime.last, index)));
    }
    Some(())
}

impl crate::ScalarProgramBlock {
    /// Exact register capacity proved when this program entered the block.
    pub fn program_register_count(&self, index: usize) -> Option<usize> {
        self.data.program_register_counts.get(index).copied()
    }

    /// Capacity of one register buffer reused across the block's programs.
    pub fn max_register_count(&self) -> usize {
        self.data
            .program_register_counts
            .iter()
            .copied()
            .max()
            .unwrap_or(0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_workspace_with_overlapping_live_ranges_is_refused() {
        let lifetimes = [
            WorkspaceLifetime {
                width: 4,
                first: 0,
                last: 2,
            },
            WorkspaceLifetime {
                width: 3,
                first: 2,
                last: 3,
            },
        ];
        assert_eq!(check_ranges(&lifetimes, &[0, 4], 7), Some(()));
        assert_eq!(check_ranges(&lifetimes, &[0, 1], 7), None);
        assert_eq!(check_ranges(&lifetimes, &[0, 4], 6), None);
    }
}
