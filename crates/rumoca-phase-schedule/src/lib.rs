// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Predict elapsed time for a fixed deployment with caller-supplied durations.
//!
//! Each resource serves its groups in input order. A group starts when its
//! predecessors have finished and all its resources are available together.
//! Later users cannot fill an idle gap ahead of an earlier reservation.
//! Independent groups on disjoint resources can overlap.

pub mod batch;
mod calibration;
pub mod differentiation;
pub mod dispatch;
pub mod embedded;
pub mod graph;
pub mod hardware;
pub mod layout;
pub mod measured;
pub mod product;
pub mod search;
pub mod sensitivity;
pub mod sequence;
pub mod triangle;
pub mod worksharing;

use std::{collections::BTreeMap, fmt};

/// One operation or group of operations with a single duration.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Group<R> {
    /// A known duration may be zero. An unknown duration prevents scheduling.
    pub duration_ns: Option<u64>,
    /// Zero-based indices of earlier groups that must finish before this one.
    pub predecessors: Vec<usize>,
    /// At least one exclusive resource, held for the entire duration.
    /// Repeated IDs refer to the same resource.
    pub resources: Vec<R>,
}

/// Predicted times relative to the beginning of the deployment.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Timing {
    pub start_ns: u64,
    pub finish_ns: u64,
    /// Maximum delay of this group without changing the makespan or resource order.
    pub slack_ns: u64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Schedule {
    /// Timings in input order.
    groups: Vec<Timing>,
    /// The latest finish time, or zero for an empty deployment.
    makespan_ns: u64,
    /// One longest chain of dependency or resource edges, in execution order.
    /// Equal finishes favor the largest group index, including at the final node.
    critical_path: Vec<usize>,
}

impl Schedule {
    pub fn groups(&self) -> &[Timing] {
        &self.groups
    }

    pub const fn makespan_ns(&self) -> u64 {
        self.makespan_ns
    }

    /// The issued longest path. Consumers cannot alter its coordinates:
    ///
    /// ```compile_fail
    /// # let mut plan = rumoca_phase_schedule::schedule::<u8>(&[]).unwrap();
    /// plan.critical_path.push(100);
    /// ```
    pub fn critical_path(&self) -> &[usize] {
        &self.critical_path
    }
}

/// All indices refer to the supplied group order.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScheduleError {
    UnknownDuration { group: usize },
    MissingResource { group: usize },
    MissingPredecessor { group: usize, predecessor: usize },
    PredecessorNotEarlier { group: usize, predecessor: usize },
    TimeOverflow { group: usize },
}

impl fmt::Display for ScheduleError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match *self {
            Self::UnknownDuration { group } => write!(f, "group {group} has no duration estimate"),
            Self::MissingResource { group } => write!(f, "group {group} has no assigned resource"),
            Self::MissingPredecessor { group, predecessor } => {
                write!(
                    f,
                    "group {group} refers to missing predecessor {predecessor}"
                )
            }
            Self::PredecessorNotEarlier { group, predecessor } => {
                write!(
                    f,
                    "predecessor {predecessor} must come before group {group}"
                )
            }
            Self::TimeOverflow { group } => {
                write!(f, "time at group {group} exceeds the nanosecond range")
            }
        }
    }
}

impl std::error::Error for ScheduleError {}

impl<R> Group<R> {
    fn checked_duration(&self, group: usize, count: usize) -> Result<u64, ScheduleError> {
        if self.resources.is_empty() {
            return Err(ScheduleError::MissingResource { group });
        }
        check_edges(group, count, &self.predecessors)?;
        self.duration_ns
            .ok_or(ScheduleError::UnknownDuration { group })
    }
}

fn check_edges(group: usize, count: usize, predecessors: &[usize]) -> Result<(), ScheduleError> {
    for &predecessor in predecessors {
        if predecessor >= count {
            return Err(ScheduleError::MissingPredecessor { group, predecessor });
        }
        if predecessor >= group {
            return Err(ScheduleError::PredecessorNotEarlier { group, predecessor });
        }
    }
    Ok(())
}

/// Evaluate a topologically ordered deployment without reordering or assigning work.
///
/// Every edge must point from an earlier group to a later one, which excludes
/// self-dependencies and cycles. The price of a transfer, synchronization or
/// other operation must be supplied by the caller as part of the deployment.
pub fn schedule<R: Copy + Ord>(groups: &[Group<R>]) -> Result<Schedule, ScheduleError> {
    let mut previous = BTreeMap::new();
    let mut timings: Vec<Timing> = Vec::with_capacity(groups.len());
    let mut parent = Vec::with_capacity(groups.len());
    for (group, item) in groups.iter().enumerate() {
        let duration = item.checked_duration(group, groups.len())?;
        let resource_edges = item.resources.iter().filter_map(|r| previous.get(r));
        let latest = item
            .predecessors
            .iter()
            .chain(resource_edges)
            .copied()
            .max_by_key(|&i| (timings[i].finish_ns, i));
        let start_ns = latest.map_or(0, |i| timings[i].finish_ns);
        let finish_ns = start_ns
            .checked_add(duration)
            .ok_or(ScheduleError::TimeOverflow { group })?;
        timings.push(Timing {
            start_ns,
            finish_ns,
            slack_ns: 0,
        });
        parent.push(latest);
        for &resource in &item.resources {
            previous.insert(resource, group);
        }
    }

    let end = (0..groups.len()).max_by_key(|&i| (timings[i].finish_ns, i));
    let makespan_ns = end.map_or(0, |i| timings[i].finish_ns);
    let mut critical_path: Vec<_> = std::iter::successors(end, |&i| parent[i]).collect();
    critical_path.reverse();
    compute_slack(groups, &mut timings, makespan_ns)?;
    Ok(Schedule {
        groups: timings,
        makespan_ns,
        critical_path,
    })
}

/// Propagate latest starts back along both kinds of edges. Only the next
/// reservation of each resource matters because later ones wait for it.
fn compute_slack<R: Copy + Ord>(
    groups: &[Group<R>],
    timings: &mut [Timing],
    makespan_ns: u64,
) -> Result<(), ScheduleError> {
    let mut deadlines = vec![makespan_ns; groups.len()];
    let mut next = BTreeMap::new();
    for (group, item) in groups.iter().enumerate().rev() {
        let deadline = item
            .resources
            .iter()
            .filter_map(|r| next.get(r).copied())
            .fold(deadlines[group], u64::min);
        let timing = &mut timings[group];
        let overflow = ScheduleError::TimeOverflow { group };
        timing.slack_ns = deadline.checked_sub(timing.finish_ns).ok_or(overflow)?;
        let latest_start = timing
            .start_ns
            .checked_add(timing.slack_ns)
            .ok_or(overflow)?;
        for &i in &item.predecessors {
            deadlines[i] = deadlines[i].min(latest_start);
        }
        for &resource in &item.resources {
            next.insert(resource, latest_start);
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use Resource::{Cpu, Gpu, Link};

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
    enum Resource {
        Cpu,
        Gpu,
        Link,
    }

    fn group(ns: u64, predecessors: &[usize], resources: &[Resource]) -> Group<Resource> {
        Group {
            duration_ns: Some(ns),
            predecessors: predecessors.to_vec(),
            resources: resources.to_vec(),
        }
    }

    fn times(result: &Schedule) -> Vec<(u64, u64, u64)> {
        result
            .groups
            .iter()
            .map(|t| (t.start_ns, t.finish_ns, t.slack_ns))
            .collect()
    }

    #[test]
    fn fork_join_overlaps_cpu_work_with_compute_and_transfer() {
        let result = schedule(&[
            group(3, &[], &[Cpu]),
            group(10, &[0], &[Gpu]),
            group(4, &[0], &[Cpu]),
            group(2, &[1], &[Link]),
            group(1, &[2, 3], &[Cpu]),
        ])
        .unwrap();
        assert_eq!(
            times(&result),
            [(0, 3, 0), (3, 13, 0), (3, 7, 8), (13, 15, 0), (15, 16, 0)]
        );
        assert_eq!(result.makespan_ns, 16);
        assert_eq!(result.critical_path, [0, 1, 3, 4]);
    }

    #[test]
    fn joint_reservation_blocks_later_users_even_when_they_could_fit_an_idle_gap() {
        let result = schedule(&[
            group(8, &[], &[Cpu]),
            group(4, &[], &[Gpu]),
            group(6, &[0], &[Gpu, Link]),
            group(2, &[], &[Link]),
            group(1, &[], &[Gpu]),
            group(3, &[3], &[Cpu]),
        ])
        .unwrap();
        assert_eq!(
            times(&result),
            [
                (0, 8, 0),
                (0, 4, 4),
                (8, 14, 0),
                (14, 16, 0),
                (14, 15, 4),
                (16, 19, 0)
            ]
        );
        assert_eq!(result.makespan_ns, 19);
        assert_eq!(result.critical_path, [0, 2, 3, 5]);
    }

    #[test]
    fn zero_duration_join_keeps_dependencies_and_breaks_ties_by_index() {
        let result = schedule(&[
            group(7, &[], &[Cpu]),
            group(7, &[], &[Gpu]),
            group(0, &[1, 0], &[Link, Link]),
        ])
        .unwrap();
        assert_eq!(times(&result), [(0, 7, 0), (0, 7, 0), (7, 7, 0)]);
        assert_eq!(result.critical_path, [1, 2]);
        let empty = schedule::<Resource>(&[]).unwrap();
        assert_eq!(empty.makespan_ns, 0);
        assert!(empty.critical_path.is_empty());
    }

    #[test]
    fn rejects_missing_future_self_and_cyclic_dependencies() {
        assert_eq!(
            schedule(&[group(1, &[1], &[Cpu])]),
            Err(ScheduleError::MissingPredecessor {
                group: 0,
                predecessor: 1
            })
        );
        assert_eq!(
            schedule(&[group(1, &[0], &[Cpu])]),
            Err(ScheduleError::PredecessorNotEarlier {
                group: 0,
                predecessor: 0
            })
        );
        for second in [group(1, &[], &[Gpu]), group(1, &[0], &[Gpu])] {
            assert_eq!(
                schedule(&[group(1, &[1], &[Cpu]), second]),
                Err(ScheduleError::PredecessorNotEarlier {
                    group: 0,
                    predecessor: 1
                })
            );
        }
    }

    #[test]
    fn missing_estimates_and_resources_are_errors() {
        let mut unknown = group(0, &[], &[Cpu]);
        unknown.duration_ns = None;
        assert_eq!(
            schedule(&[unknown]),
            Err(ScheduleError::UnknownDuration { group: 0 })
        );
        assert_eq!(
            schedule(&[group(0, &[], &[])]),
            Err(ScheduleError::MissingResource { group: 0 })
        );
    }

    #[test]
    fn checks_overflow_on_the_serial_chain_only() {
        let mut groups = [group(u64::MAX, &[], &[Cpu]), group(1, &[], &[Gpu])];
        let result = schedule(&groups).unwrap();
        assert_eq!(result.makespan_ns, u64::MAX);
        assert_eq!(result.groups[1].slack_ns, u64::MAX - 1);
        groups[1].resources = vec![Cpu];
        assert_eq!(
            schedule(&groups),
            Err(ScheduleError::TimeOverflow { group: 1 })
        );
    }
}
