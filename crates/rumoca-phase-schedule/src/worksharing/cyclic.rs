// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Partition an already independent cyclic loop into equal numbers of
//! worker groups per instance. The stride is an output of the partition.
//! No item, reduction, tensor pitch or record ordering is chosen here.

use super::grid::{Domain, Partition};

/// Eligible loops visit `slot, slot + workers, ...` below a runtime bound
/// that never exceeds the storage capacity. A whole team owns one item.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Cyclic {
    domain: Domain,
    instances: u32,
    group_lanes: u32,
    block: u32,
}

/// The launch domain and logical loop stride must be consumed together.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Assignment {
    partition: Partition,
    workers: u32,
}

impl Cyclic {
    pub fn new(
        instances: u32,
        capacity: u32,
        team: u32,
        group_lanes: u32,
        block: u32,
    ) -> Option<Self> {
        let domain = Domain::new(instances, capacity, team)?;
        if group_lanes == 0
            || block == 0
            || !group_lanes.is_multiple_of(team)
            || !block.is_multiple_of(group_lanes)
            || capacity < group_lanes / team
        {
            return None;
        }
        Some(Self {
            domain,
            instances,
            group_lanes,
            block,
        })
    }

    pub fn domain(self) -> Domain {
        self.domain
    }

    pub fn instances(self) -> u32 {
        self.instances
    }

    pub fn group_lanes(self) -> u32 {
        self.group_lanes
    }

    pub fn block(self) -> u32 {
        self.block
    }

    pub fn workers_per_group(self) -> u32 {
        self.group_lanes / self.domain.team_size()
    }

    pub fn maximum(self) -> u32 {
        self.domain.teams() / self.instances / self.workers_per_group()
    }

    pub fn groups(self, workers: u32) -> Option<u32> {
        let groups = workers / self.workers_per_group();
        (self.assign(groups)?.workers == workers).then_some(groups)
    }

    pub fn assign(self, groups: u32) -> Option<Assignment> {
        if groups == 0 || groups > self.maximum() {
            return None;
        }
        let workers = groups * self.workers_per_group();
        let capacity = self.domain.teams() / self.instances;
        // The last signed loop increment may overshoot its upper bound.
        if (capacity - 1).checked_add(workers)? > i32::MAX as u32 {
            return None;
        }
        let launch = Domain::new(self.instances, workers, self.domain.team_size())?;
        Some(Assignment {
            partition: launch.partition(self.block)?,
            workers,
        })
    }
}

impl Assignment {
    pub fn partition(self) -> Partition {
        self.partition
    }

    /// Both the logical second dimension and the per-instance loop stride.
    pub fn workers(self) -> u32 {
        self.workers
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn visit(grid: Cyclic, groups: u32, used: u32) {
        let plan = grid.assign(groups).unwrap();
        assert_eq!(grid.groups(plan.workers()), Some(groups));
        let lanes = grid.domain.team_size();
        let mut hits = vec![0u8; (used * grid.instances * lanes) as usize];
        let launch = plan.partition();
        for id in 0..launch.threads() * launch.blocks() {
            let instance = id / lanes / plan.workers();
            if instance >= grid.instances {
                continue;
            }
            let slot = id / lanes % plan.workers();
            for row in (slot..used).step_by(plan.workers() as usize) {
                hits[((instance * used + row) * lanes + id % lanes) as usize] += 1;
            }
        }
        assert!(hits.iter().all(|&n| n == 1));
    }

    #[test]
    fn preserves_every_item_and_team_lane_for_partial_rows_and_tail_blocks() {
        for team in [1, 4, 32] {
            let shape = Cyclic::new(3, 65, team, 32, 128).unwrap();
            for groups in 1..=shape.maximum() {
                [0, 1, 31, 32, 33, 64, 65]
                    .into_iter()
                    .for_each(|used| visit(shape, groups, used));
            }
        }
    }

    #[test]
    fn no_partial_teams_or_invalid_strides() {
        assert!(Cyclic::new(1, 32, 3, 32, 128).is_none());
        assert!(Cyclic::new(2, 32, 1, 32, 48).is_none());
        assert!(Cyclic::new(1, 31, 1, 32, 64).is_none());
        assert!(Cyclic::new(0, 31, 1, 32, 64).is_none());
        let shape = Cyclic::new(8192, 300, 1, 32, 256).unwrap();
        assert_eq!(shape.maximum(), 9);
        assert!(shape.assign(10).is_none() && shape.assign(0).is_none());
        assert!(shape.groups(63).is_none());
        assert_eq!(shape.assign(2).unwrap().workers(), 64);
        let giant = Cyclic::new(1, i32::MAX as u32, 1, 32, 128).unwrap();
        assert!(giant.assign(1).is_none());
    }
}
