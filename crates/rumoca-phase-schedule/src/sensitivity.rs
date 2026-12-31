// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Sensitivity of a fixed schedule to the durations of its groups.

use super::{Group, Schedule, ScheduleError, schedule};
use std::collections::{BTreeMap, BinaryHeap};

impl Schedule {
    /// Reverse-mode product of the scalar makespan and the duration Jacobian.
    /// At a tie, use one consistent subgradient of the maximum. Its entries
    /// need not equal the one-sided derivatives of individual coordinates.
    pub fn duration_vjp(&self, upstream: f64) -> Vec<f64> {
        let mut gradient = vec![0.; self.groups.len()];
        for &i in &self.critical_path {
            gradient[i] = upstream;
        }
        gradient
    }
}

/// Exact response to one independent change, keeping all edges and resource
/// reservations in the same order. Durations are nonnegative nanoseconds.
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub struct Response {
    bypass_ns: u64,
    other_ns: u64,
    duration_ns: u64,
}

impl Response {
    /// Longest path after replacing only this group's duration. Returns
    /// None if the cost of a path through the group overflows.
    pub fn replace_ns(self, duration_ns: u64) -> Option<u64> {
        Some(self.bypass_ns.max(self.other_ns.checked_add(duration_ns)?))
    }

    /// Maximum saving from accelerating this one group, capped by other paths.
    pub fn saving_ns(self) -> u64 {
        (self.other_ns + self.duration_ns).saturating_sub(self.bypass_ns.max(self.other_ns))
    }

    /// Left and right slopes with respect to this duration. At duration zero
    /// only the right slope is feasible.
    pub fn slopes(self) -> (u8, u8) {
        let through = self.other_ns + self.duration_ns;
        (
            u8::from(through > self.bypass_ns),
            u8::from(through >= self.bypass_ns),
        )
    }
}

/// Compute all single-group responses in one sweep after scheduling.
/// With E dependencies and resource reservations and V groups, this takes
/// O((V + E) log(V + E)) time and O(V + E) space. Changes to assignment,
/// topology or multiple durations require scoring the new schedule.
pub fn analyze<R: Copy + Ord>(
    groups: &[Group<R>],
) -> Result<(Schedule, Vec<Response>), ScheduleError> {
    let plan = schedule(groups)?;
    let mut previous = BTreeMap::new();
    let n = groups.len();
    let mut starts = vec![Vec::new(); n];
    for (to, group) in groups.iter().enumerate() {
        let step = &plan.groups[to];
        let suffix = plan.makespan_ns - step.slack_ns - step.start_ns;
        // Any path avoiding i either stays on one side of i or contains
        // an edge from < i to > i. Include the virtual source and sink.
        starts[0].push((suffix, to));
        if to + 1 < n {
            starts[to + 1].push((step.finish_ns, n));
        }
        let implicit = group.resources.iter().filter_map(|r| previous.get(r));
        for &from in group.predecessors.iter().chain(implicit) {
            if from + 1 < to {
                starts[from + 1].push((plan.groups[from].finish_ns + suffix, to));
            }
        }
        for &resource in &group.resources {
            previous.insert(resource, to);
        }
    }
    let mut active = BinaryHeap::new();
    let mut responses = Vec::with_capacity(n);
    for (i, entries) in starts.into_iter().enumerate() {
        active.extend(entries);
        while active.peek().is_some_and(|&(_, end)| end <= i) {
            active.pop();
        }
        let step = &plan.groups[i];
        let duration_ns = step.finish_ns - step.start_ns;
        responses.push(Response {
            bypass_ns: active.peek().map_or(0, |&(cost, _)| cost),
            other_ns: plan.makespan_ns - step.slack_ns - duration_ns,
            duration_ns,
        });
    }
    Ok((plan, responses))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn task(ns: u64, resource: u8, predecessors: &[usize]) -> Group<u8> {
        Group {
            duration_ns: Some(ns),
            predecessors: predecessors.to_vec(),
            resources: vec![resource],
        }
    }

    #[test]
    fn equal_branches_have_distinct_one_sided_slopes_and_one_valid_vjp() {
        let groups = [
            task(3, 0, &[]),
            task(8, 1, &[0]),
            task(8, 2, &[0]),
            task(1, 0, &[1, 2]),
        ];
        let (plan, response) = analyze(&groups).unwrap();
        assert_eq!(plan.duration_vjp(-2.), [-2., 0., -2., -2.]);
        for i in [1, 2] {
            assert_eq!(response[i].slopes(), (0, 1));
            assert_eq!(response[i].saving_ns(), 0);
            assert_eq!(response[i].replace_ns(9), Some(13));
        }
        assert_eq!(response[0].slopes(), (1, 1));
        assert_eq!(response[0].saving_ns(), 3);
    }

    #[test]
    fn reverse_pass_predicts_both_unit_changes_away_from_ties() {
        let mut groups = [
            task(3, 0, &[]),
            task(9, 0, &[]),
            task(5, 1, &[0]),
            task(2, 2, &[1, 2]),
        ];
        let (plan, response) = analyze(&groups).unwrap();
        assert_eq!(response[1].saving_ns(), 4);
        assert_eq!(response[2].slopes(), (0, 0));
        for (i, gradient) in plan.duration_vjp(1.).into_iter().enumerate() {
            let d = groups[i].duration_ns.unwrap();
            groups[i].duration_ns = Some(d + 1);
            let high = schedule(&groups).unwrap().makespan_ns;
            groups[i].duration_ns = Some(d - 1);
            let low = schedule(&groups).unwrap().makespan_ns;
            groups[i].duration_ns = Some(d);
            assert_eq!(gradient, (high - plan.makespan_ns) as f64);
            assert_eq!(gradient, (plan.makespan_ns - low) as f64);
        }
    }

    #[test]
    fn response_matches_rescheduling_every_four_node_dag() {
        for mask in 0..64 {
            let mut groups = [
                task(1, 0, &[]),
                task(3, 1, &[]),
                task(0, 2, &[]),
                task(2, 3, &[]),
            ];
            for (i, g) in groups.iter_mut().enumerate() {
                let start = i * i.saturating_sub(1) / 2;
                g.predecessors = (0..i).filter(|j| mask & (1 << (start + j)) != 0).collect();
            }
            check_replacements(&mut groups);
            groups[3].resources = vec![0, 1, 1];
            check_replacements(&mut groups);
        }
    }

    fn check_replacements(groups: &mut [Group<u8>]) {
        let (plan, responses) = analyze(groups).unwrap();
        for (i, response) in responses.into_iter().enumerate() {
            let saved = groups[i].duration_ns;
            assert_eq!(
                response.saving_ns(),
                plan.makespan_ns - response.replace_ns(0).unwrap()
            );
            for d in [0, 1, 2, 3, 10, u64::MAX] {
                groups[i].duration_ns = Some(d);
                let actual = schedule(groups).ok().map(|s| s.makespan_ns);
                assert_eq!(response.replace_ns(d), actual);
            }
            groups[i].duration_ns = saved;
        }
    }
}
