// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Independent workers sharing a coordinator for submission and readback.
//! Every worker gets one request, and all submissions precede the first read.
//! Results are indexed by caller identity regardless of completion order.

use crate::{Group, ScheduleError, schedule};
use std::cmp::Reverse;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Worker {
    pub submit_ns: u64,
    pub service_ns: u64,
    pub read_ns: u64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Order {
    pub dispatch: Vec<usize>,
    pub collect: Vec<usize>,
    pub makespan_ns: u64,
    /// Submission completion to read start, including time behind earlier reads.
    pub latency_ns: Vec<u64>,
}

fn evaluate(
    workers: &[Worker],
    order: &[usize],
    ready_first: bool,
) -> Result<Order, ScheduleError> {
    let mut groups = Vec::with_capacity(3 * order.len());
    let mut collect = order.to_vec();
    let mut ready = vec![0u128; workers.len()];
    let mut submit = 0u128;
    for &id in order {
        let w = workers[id];
        submit += u128::from(w.submit_ns);
        ready[id] = submit + u128::from(w.service_ns);
        groups.push(Group {
            duration_ns: Some(w.submit_ns),
            predecessors: vec![],
            resources: vec![0],
        });
    }
    // For fixed releases, any non-idling read order minimizes the final
    // completion time. Visiting the earliest ready worker avoids a stall.
    if ready_first {
        collect.sort_by_key(|&id| ready[id]);
    }
    let mut position = vec![0; workers.len()];
    for (index, &id) in order.iter().enumerate() {
        position[id] = groups.len();
        groups.push(Group {
            duration_ns: Some(workers[id].service_ns),
            predecessors: vec![index],
            resources: vec![id + 1],
        });
    }
    for &id in &collect {
        groups.push(Group {
            duration_ns: Some(workers[id].read_ns),
            predecessors: vec![position[id]],
            resources: vec![0],
        });
    }
    let times = schedule(&groups)?;
    let mut latency_ns = vec![0; workers.len()];
    let replies = &times.groups[2 * order.len()..];
    for (&id, read) in collect.iter().zip(replies) {
        latency_ns[id] = read.start_ns - times.groups[position[id]].start_ns;
    }
    Ok(Order {
        dispatch: order.to_vec(),
        collect,
        makespan_ns: times.makespan_ns,
        latency_ns,
    })
}

fn permutations(
    workers: &[Worker],
    order: &mut [usize],
    start: usize,
    best: &mut Order,
) -> Result<(), ScheduleError> {
    if start == order.len() {
        let candidate = evaluate(workers, order, true)?;
        if candidate.makespan_ns < best.makespan_ns {
            *best = candidate;
        }
    }
    for i in start..order.len() {
        order.swap(start, i);
        permutations(workers, order, start + 1, best)?;
        order.swap(start, i);
    }
    Ok(())
}

/// Keep caller order on a tie. With asynchronous readback, longest
/// service first is optimal by exchanging adjacent inverted requests.
/// With blocking reads, search all submissions up to 24 permutations.
/// Larger batches compare roster and longest-first with ready-first reads.
pub fn choose(workers: &[Worker]) -> Result<Order, ScheduleError> {
    let mut order: Vec<_> = (0..workers.len()).collect();
    let mut best = evaluate(workers, &order, false)?;
    if workers.len() <= 4 && workers.iter().any(|w| w.read_ns != 0) {
        permutations(workers, &mut order, 0, &mut best)?;
    } else {
        for sorted in [false, true] {
            if sorted {
                order.sort_by_key(|&id| Reverse(workers[id].service_ns));
            }
            let candidate = evaluate(workers, &order, true)?;
            if candidate.makespan_ns < best.makespan_ns {
                best = candidate;
            }
        }
    }
    Ok(best)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn worker(service_ns: u64, read_ns: u64) -> Worker {
        Worker {
            submit_ns: 1,
            service_ns,
            read_ns,
        }
    }

    #[test]
    fn earlier_replies_are_consumed_while_the_slowest_runs() {
        let work = [worker(5, 3), worker(12, 2), worker(1, 2), worker(4, 2)];
        let baseline = evaluate(&work, &[0, 1, 2, 3], false).unwrap();
        let plan = choose(&work).unwrap();
        assert_eq!(plan.dispatch[0], 1);
        assert_eq!(plan.collect.last(), Some(&1));
        assert_eq!(plan.makespan_ns, 15);
        assert!(plan.makespan_ns < baseline.makespan_ns);
    }

    #[test]
    fn asynchronous_replies_need_only_the_last_worker() {
        let work = [worker(1, 0), worker(7, 0), worker(9, 0)];
        let plan = choose(&work).unwrap();
        assert_eq!(plan.dispatch, [2, 1, 0]);
        assert_eq!(plan.makespan_ns, 10);
    }

    #[test]
    fn ties_and_empty_batches_preserve_input_order() {
        assert_eq!(choose(&[]).unwrap().makespan_ns, 0);
        for n in [1, 2, 4, 5, 32] {
            let plan = choose(&vec![worker(10, 2); n]).unwrap();
            assert!(plan.dispatch.into_iter().eq(0..n));
            assert!(plan.collect.into_iter().eq(0..n));
        }
    }
}
