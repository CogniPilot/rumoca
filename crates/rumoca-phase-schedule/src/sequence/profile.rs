// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare measured implementations of a recurrence at an exact batch size.
//! Steps are in execution order, including when binding a reverse sweep.

use super::{Step, select};
use std::{collections::BTreeMap, ops::Range};

/// A split implementation is always available. A joined implementation
/// may also cover just one step, for example by fusing its internal stages.
#[derive(Debug, PartialEq, Eq)]
pub enum Invocation {
    Split(usize),
    Joined(Range<usize>),
}

/// The selected implementation and the sum of its measured invocation costs.
/// The estimate covers only the work included in the original measurements.
#[derive(Debug, PartialEq, Eq)]
pub struct Schedule {
    invocations: Vec<Invocation>,
    duration_ns: u64,
}

impl Schedule {
    pub fn invocations(&self) -> &[Invocation] {
        &self.invocations
    }

    pub fn duration_ns(&self) -> u64 {
        self.duration_ns
    }
}

/// Measured costs for one device, operator, workload and arithmetic mode.
#[derive(Debug)]
pub struct Profile {
    batches: BTreeMap<usize, BTreeMap<usize, u64>>,
}

impl Profile {
    /// Each row gives (batch size, span, nanoseconds per invocation).
    /// Span zero prices one split step, including all its stages.
    pub fn new(
        max_span: usize,
        rows: impl IntoIterator<Item = (usize, usize, u64)>,
    ) -> Result<Self, &'static str> {
        let mut batches = BTreeMap::<_, BTreeMap<_, _>>::new();
        for (batch, span, ns) in rows {
            if batch == 0 || ns == 0 || span > max_span {
                return Err("expected positive batch and duration and a span within max_span");
            }
            if batches.entry(batch).or_default().insert(span, ns).is_some() {
                return Err("duplicate span timing for this batch");
            }
        }
        if batches.values().any(|rows| !rows.contains_key(&0)) {
            return Err("each measured batch needs a split cost (span = 0)");
        }
        Ok(Self { batches })
    }

    /// Leave an unmeasured or infeasible sequence to the caller's fallback.
    /// Only a local step may substitute a joined singleton for split stages.
    pub fn schedule<K: Eq>(&self, batch: usize, steps: &[Step<K>]) -> Option<Schedule> {
        let costs = self.batches.get(&batch)?;
        let split = costs[&0];
        let width = steps.len().min(*costs.keys().next_back()?).max(1);
        let mut joined = vec![None; width + 1];
        for (&span, &ns) in costs.range(1..=width) {
            joined[span] = Some(ns);
        }
        let separate = |range: &Range<usize>| {
            range.len() == 1
                && (matches!(steps[range.start], Step::Separate)
                    || joined[1].is_none_or(|price| split <= price))
        };
        let plan = select(steps, width, |range| {
            if separate(&range) {
                Some(split)
            } else {
                joined[range.len()]
            }
        })?;
        let invocations = plan
            .spans()
            .iter()
            .map(|range| {
                if separate(range) {
                    Invocation::Split(range.start)
                } else {
                    Invocation::Joined(range.clone())
                }
            })
            .collect();
        Some(Schedule {
            invocations,
            duration_ns: plan.duration_ns(),
        })
    }
}
