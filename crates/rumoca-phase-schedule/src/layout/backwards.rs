// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Each suffix owns its run costs and the copies of its internal values.
//! The only information an earlier producer needs about the suffix is the
//! set of layouts in which the suffix consumes that producer's result.

use super::{LayoutError, Plan, Region, Variant, last_uses, plan_for};
use std::collections::{BTreeMap, BTreeSet};

// Sorted unique pairs. One producer can have several simultaneous consumers.
type Demands = Vec<(usize, u32)>;

#[derive(Clone, Copy, Default)]
struct Suffix {
    ns: u128,
    link: Option<usize>,
}

// Once all consumers of a single-implementation producer have been
// visited, its copy costs are known. Forget those requests immediately,
// even if the producer is many steps away in the topological order.
fn pinned_inputs(regions: &[Region]) -> Vec<Option<(usize, &Variant)>> {
    let mut pinned = vec![None; regions.len()];
    for (i, task) in regions.iter().enumerate().rev() {
        for &input in &task.inputs {
            if let [variant] = regions[input].variants.as_slice() {
                pinned[input] = Some((i, variant));
            }
        }
    }
    pinned
}

fn extend(
    pending: &Demands,
    region: usize,
    inputs: &[usize],
    variant: &Variant,
    pinned: &[Option<(usize, &Variant)>],
) -> Option<(Demands, u128)> {
    let split = pending.partition_point(|&(producer, _)| producer < region);
    let mut ns = u128::from(variant.duration_ns);
    for &(_, layout) in &pending[split..] {
        if variant.output != layout {
            ns += u128::from(*variant.conversions.get(&layout)?);
        }
    }
    let mut next = pending[..split].to_vec();
    for (&input, &layout) in inputs.iter().zip(&variant.inputs) {
        if pinned[input].is_none_or(|(_, v)| v.output != layout) {
            next.push((input, layout));
        }
    }
    if next.len() != split {
        next.sort_unstable();
        next.dedup();
    }
    let mut open = 0;
    for i in 0..next.len() {
        let (input, layout) = next[i];
        if let Some((first, source)) = pinned[input]
            && first == region
        {
            ns += u128::from(*source.conversions.get(&layout)?);
        } else {
            next[open] = next[i];
            open += 1;
        }
    }
    next.truncate(open);
    Some((next, ns))
}

// Replay the cheapest individual kernels as a feasible upper bound. The
// copy set includes final consumers, even when they require different
// devices. If a required conversion is missing we can still search.
fn initial_cost(regions: &[Region]) -> Option<u128> {
    let mut selected: Vec<&Variant> = Vec::with_capacity(regions.len());
    let mut copies = BTreeSet::new();
    let mut ns = 0u128;
    for task in regions {
        let variant = task.variants.iter().min_by_key(|v| v.duration_ns)?;
        ns = ns.saturating_add(u128::from(variant.duration_ns));
        for (&producer, &layout) in task.inputs.iter().zip(&variant.inputs) {
            let source = selected[producer];
            if source.output != layout && copies.insert((producer, layout)) {
                ns = ns.saturating_add(u128::from(*source.conversions.get(&layout)?));
            }
        }
        selected.push(variant);
    }
    Some(ns)
}

fn lower_bounds(regions: &[Region]) -> Vec<u128> {
    let mut total = 0u128;
    regions
        .iter()
        .map(|r| {
            let before = total;
            let cheapest = r
                .variants
                .iter()
                .map(|v| v.duration_ns)
                .min()
                .unwrap_or_default();
            total = total.saturating_add(u128::from(cheapest));
            before
        })
        .collect()
}

/// Minimize serial cost from consumers to producers. At each cut, keep the
/// cheapest suffix for each distinct set of operand requirements. Equal
/// costs favor lexicographically earlier choices in the original input order.
/// The transition budget includes infeasible and pruned candidates.
pub fn plan_backwards(regions: &[Region], budget: usize) -> Result<Plan, LayoutError> {
    last_uses(regions)?;
    let pinned = pinned_inputs(regions);
    let upper = initial_cost(regions).unwrap_or(u128::MAX);
    let lower = lower_bounds(regions);
    let mut current = vec![(Demands::new(), Suffix::default())];
    let mut trace = Vec::new();
    let mut evaluations = 0;
    for (region, task) in regions.iter().enumerate().rev() {
        let mut next = BTreeMap::<Demands, Suffix>::new();
        // Visit (variant, suffix) in caller order. The link is also the
        // suffix rank, so ties need no path comparisons or path copies.
        let transitions = task.variants.iter().enumerate().flat_map(|(index, v)| {
            current
                .iter()
                .map(move |(pending, suffix)| (index, v, pending, suffix))
        });
        for (index, v, pending, suffix) in transitions {
            if evaluations == budget {
                return Err(LayoutError::BudgetExceeded);
            }
            evaluations += 1;
            let Some((state, cost)) = extend(pending, region, &task.inputs, v, &pinned) else {
                continue;
            };
            let ns = suffix.ns.saturating_add(cost);
            if ns.saturating_add(lower[region]) > upper
                || next.get(&state).is_some_and(|s| s.ns <= ns)
            {
                continue;
            }
            let link = Some(trace.len());
            trace.push((index, suffix.link));
            next.insert(state, Suffix { ns, link });
        }
        if next.is_empty() {
            return Err(LayoutError::Infeasible { region });
        }
        current = next.into_iter().collect();
        current.sort_unstable_by_key(|(_, suffix)| suffix.link);
    }
    let winner = current[0].1;
    let mut choices = Vec::with_capacity(regions.len());
    let mut link = winner.link;
    while let Some(i) = link {
        let (variant, parent) = trace[i];
        choices.push(variant);
        link = parent;
    }
    let mut plan = plan_for(regions, &choices)?;
    debug_assert_eq!(winner.ns, u128::from(plan.selection.duration_ns));
    plan.selection.evaluations = evaluations;
    Ok(plan)
}
