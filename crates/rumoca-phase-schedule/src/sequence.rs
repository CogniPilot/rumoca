// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Partition a serial recurrence into consecutive invocations. The producer
//! supplies implementations that preserve each step, including its failure
//! semantics, within one ownership domain. Costs cannot authorize a join.
//! Only the cut position survives between invocations, so one cheapest prefix
//! per cut suffices. For N steps and maximum span M this takes O(NM) time
//! and O(N) space, independent of the number of possible partitions.

pub mod profile;
pub mod retention;
#[cfg(test)]
mod tests;

use std::ops::Range;

/// Unknown effects, shared writes, or an unproved implementation require
/// `Separate`. Equal local keys identify the same sequence implementation,
/// state ownership, and input layout throughout a run.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Step<K> {
    #[default]
    Separate,
    Local {
        key: K,
        /// Number of steps which must finish before this input is available.
        /// Zero means the input is resident before the first invocation.
        ready_after: usize,
        /// A consumer outside the recurrence requires this intermediate state.
        publish: bool,
    },
}

/// A complete cover. Only the optimizer constructs spans, in execution order.
#[derive(Debug, PartialEq, Eq)]
pub struct Partition {
    spans: Vec<Range<usize>>,
    duration_ns: u64,
}

impl Partition {
    pub fn spans(&self) -> &[Range<usize>] {
        &self.spans
    }

    pub fn duration_ns(&self) -> u64 {
        self.duration_ns
    }
}

/// The earliest possible start is monotone. A later input fence also
/// excludes crossing that fence with any longer invocation.
fn earliest<K: Eq>(steps: &[Step<K>], index: usize, previous: usize) -> Option<usize> {
    let Step::Local {
        key, ready_after, ..
    } = &steps[index]
    else {
        return Some(index);
    };
    if *ready_after > index {
        return None;
    }
    match steps[..index].last() {
        Some(Step::Local {
            key: prior,
            publish: false,
            ..
        }) if prior == key => Some(previous.max(*ready_after)),
        _ => Some(index),
    }
}

/// Find a minimum-time cover using only legal, priced intervals. A missing
/// price excludes that interval. Equal times prefer fewer invocations, then
/// the longer last invocation. Keep the original deployment on `None`.
pub fn select<K: Eq>(
    steps: &[Step<K>],
    max_span: usize,
    mut duration_ns: impl FnMut(Range<usize>) -> Option<u64>,
) -> Option<Partition> {
    // Each reachable cut records (time, invocation count, preceding cut).
    let mut best = vec![None; steps.len() + 1];
    best[0] = Some((0_u64, 0_usize, 0_usize));
    let mut first = 0;
    for end in 1..=steps.len() {
        first = earliest(steps, end - 1, first)?.max(end.saturating_sub(max_span));
        best[end] = (first..end)
            .filter_map(|start| {
                let (time, count, _) = best[start]?;
                let finish = time.checked_add(duration_ns(start..end)?)?;
                Some((finish, count + 1, start))
            })
            .min();
    }
    let mut end = steps.len();
    let (duration_ns, count, _) = best[end]?;
    let mut spans = Vec::with_capacity(count);
    while end != 0 {
        let (_, _, start) = best[end]?;
        spans.push(start..end);
        end = start;
    }
    spans.reverse();
    Some(Partition { spans, duration_ns })
}
