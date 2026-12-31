// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Discrete min-marginals for a single forced variant at any region.
//!
//! A matching prefix and suffix agree on their cut's live implementations and
//! materialized copies. Their charges are therefore additive, including
//! conversions shared across the cut. A cheaper, smaller prefix on the same
//! frontier can replace any dominated prefix without changing the suffix.
//! The same holds in reverse once we have priced the forced transition.

use super::{
    Curve, Cut, Frontier, LayoutError, Region, ResidentPlan, Trace, admit, boundary, charge,
    extend, follow, materialize, search, validate_bytes,
};

/// Time for the entire deployment, breaking ties by persistent storage.
/// A forced alternative can exceed u64 nanoseconds even when the optimum fits.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct ResidentCost {
    pub duration_ns: u128,
    pub resident_bytes: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Witness {
    cost: ResidentCost,
    prefix: Option<usize>,
    suffix: Option<usize>,
}

/// Capacity-constrained optimum and every feasible single-variant optimum.
#[derive(Debug, PartialEq, Eq)]
pub struct ResidentAnalysis {
    /// The same selection and forward evaluation count as [`super::plan_resident`].
    pub best: ResidentPlan,
    /// Total transitions priced in both directions.
    pub evaluations: usize,
    witnesses: Vec<Vec<Option<Witness>>>,
    prefixes: Trace,
    suffixes: Trace,
}

impl ResidentAnalysis {
    fn witness(&self, region: usize, variant: usize) -> Option<Witness> {
        *self.witnesses.get(region)?.get(variant)?
    }

    /// Minimum cost when fixing this variant and reoptimizing every other
    /// region. Unknown indices and infeasible choices return `None`.
    pub fn conditional(&self, region: usize, variant: usize) -> Option<ResidentCost> {
        Some(self.witness(region, variant)?.cost)
    }

    /// Reconstruct one attaining assignment in region order using shared links.
    /// An exact tie may have several witnesses. Traversal order resolves it.
    pub fn choices_for(&self, region: usize, variant: usize) -> Option<Vec<usize>> {
        let witness = self.witness(region, variant)?;
        let mut choices = Vec::with_capacity(self.witnesses.len());
        follow(&self.prefixes, witness.prefix, &mut choices);
        choices.reverse();
        choices.push(variant);
        follow(&self.suffixes, witness.suffix, &mut choices);
        Some(choices)
    }
}

/// Price all single-variant constraints with one forward and one reverse pass.
/// Inputs and allocation rules match [`super::plan_resident`]. The shared budget
/// pays for each forward transition, each reverse frontier and variant pair
/// (including failures), and each additional suffix point examined for a pair.
/// Exhaustion in either pass returns [`LayoutError::BudgetExceeded`].
///
/// The reverse pass consumes saved prefix cuts from last to first and retains
/// only the current suffix cut. Each suffix price needs a single predecessor
/// lookup in the prefix curve. The result keeps shared links for witnesses
/// so a query takes linear time in the number of regions.
pub fn analyze_resident(
    regions: &[Region],
    bytes: &[Vec<u64>],
    capacity: u64,
    budget: usize,
) -> Result<ResidentAnalysis, LayoutError> {
    validate_bytes(regions, bytes)?;
    let mut cuts = Vec::new();
    let forward = search(
        regions,
        capacity,
        budget,
        |r, v| bytes[r][v],
        |cut| cuts.push(cut),
    )?;
    let mut reverse = Reverse {
        regions,
        bytes,
        last: &forward.last,
        capacity,
        budget,
        evaluations: forward.selection.evaluations,
        trace: Trace::new(),
    };
    let mut witnesses: Vec<_> = bytes.iter().map(|row| vec![None; row.len()]).collect();
    let mut suffixes = boundary();
    for (region, prefixes) in cuts.into_iter().enumerate().rev() {
        let mut previous = Cut::new();
        for (frontier, before) in prefixes {
            let curve = reverse.predecessor(
                region,
                &frontier,
                &before,
                &suffixes,
                &mut witnesses[region],
            )?;
            if !curve.is_empty() {
                previous.insert(frontier, curve);
            }
        }
        suffixes = previous;
    }
    debug_assert_eq!(
        suffixes[&Frontier::new()]
            .last_key_value()
            .map(|(&b, p)| (p.ns, b)),
        Some((
            u128::from(forward.selection.duration_ns),
            forward.resident_bytes
        ))
    );
    let best = ResidentPlan {
        plan: materialize(regions, forward.selection)?,
        resident_bytes: forward.resident_bytes,
    };
    Ok(ResidentAnalysis {
        best,
        evaluations: reverse.evaluations,
        witnesses,
        prefixes: forward.trace,
        suffixes: reverse.trace,
    })
}

struct Reverse<'a> {
    regions: &'a [Region],
    bytes: &'a [Vec<u64>],
    last: &'a [usize],
    capacity: u64,
    budget: usize,
    evaluations: usize,
    trace: Trace,
}

impl Reverse<'_> {
    fn predecessor(
        &mut self,
        region: usize,
        frontier: &Frontier,
        before: &Curve,
        suffixes: &Cut,
        row: &mut [Option<Witness>],
    ) -> Result<Curve, LayoutError> {
        let mut curve = Curve::new();
        for (variant, winner) in row.iter_mut().enumerate() {
            charge(&mut self.evaluations, self.budget)?;
            let resident_bytes = self.bytes[region][variant];
            if resident_bytes > self.capacity {
                continue;
            }
            let Some((target, duration_ns)) =
                extend(self.regions, self.last, frontier, region, variant, |_| {})
            else {
                continue;
            };
            let Some(after) = suffixes.get(&target) else {
                continue;
            };
            let cost = ResidentCost {
                duration_ns,
                resident_bytes,
            };
            self.join(variant, cost, before, after, &mut curve, winner)?;
        }
        Ok(curve)
    }

    fn join(
        &mut self,
        variant: usize,
        fixed: ResidentCost,
        before: &Curve,
        after: &Curve,
        curve: &mut Curve,
        winner: &mut Option<Witness>,
    ) -> Result<(), LayoutError> {
        let available = self.capacity - fixed.resident_bytes;
        for (i, (&used, tail)) in after.range(..=available).enumerate() {
            if i != 0 {
                charge(&mut self.evaluations, self.budget)?;
            }
            // The most expensive prefix in bytes that still fits is the fastest.
            // Once none fits, later tails need even more storage.
            let Some((&bytes, head)) = before.range(..=available - used).next_back() else {
                break;
            };
            let suffix_bytes = fixed.resident_bytes + used;
            let ns = fixed.duration_ns.saturating_add(tail.ns);
            let cost = ResidentCost {
                duration_ns: head.ns.saturating_add(ns),
                resident_bytes: bytes + suffix_bytes,
            };
            // Another variant can dominate this suffix for earlier queries
            // while being ineligible for this forced choice.
            if winner.is_none_or(|w| cost < w.cost) {
                *winner = Some(Witness {
                    cost,
                    prefix: head.parent,
                    suffix: tail.parent,
                });
            }
            admit(
                curve,
                suffix_bytes,
                ns,
                variant,
                tail.parent,
                &mut self.trace,
            );
        }
        Ok(())
    }
}
