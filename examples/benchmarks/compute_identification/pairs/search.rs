// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Result,
    data::{Entry, Plan, Trial, columns},
    estimator::{Model, Prediction},
};
use rumoca_pass_schedule::product::minimum_pair;
use std::collections::{BTreeMap, BTreeSet, btree_map};

pub struct Proposal {
    pub plan: Plan,
    pub estimate: [Prediction; 2],
    pub pairs: usize,
    pub scored: usize,
}

// Cache size only affects the consumer. One warp can index at most one
// support word per lane without starting another group batch.
const GROUP_COUNTS: [u32; 7] = [0, 4, 8, 12, 16, 24, 32];

struct Options {
    entries: Vec<Entry>,
    costs: Vec<u64>,
    estimates: Vec<Prediction>,
}

fn shapes(base: &Trial, stage: usize, ordering: [u32; 3]) -> BTreeSet<Entry> {
    let anchor = columns(base.plan, stage);
    let width = base.device.hw.warp_size;
    let [bins, span, product] = ordering;
    let mut shapes = BTreeSet::new();
    let mut prototype = anchor;
    prototype[4..7].copy_from_slice(&ordering);
    shapes.insert(prototype);
    let extents = if stage == 0 {
        vec![0, 1, 2, 4, 8]
    } else {
        (0..=8).collect()
    };
    // Include unconstrained counts and all bounds that cross a whole-grid
    // residency threshold under the observed static shared allocation.
    let bounds = base
        .device
        .bounds(base.worlds(), base.used[stage][1], anchor[2]);
    let caches = if stage == 0 {
        &[0][..]
    } else {
        &GROUP_COUNTS[..]
    };
    for [band, unroll] in pivot_choices(width) {
        for &bound in &bounds {
            for &tile in &extents {
                shapes.extend(
                    caches
                        .iter()
                        .map(|&groups| [band, unroll, bound, tile, bins, span, product, groups]),
                );
            }
        }
    }
    shapes
}

fn pivot_choices(width: u32) -> impl Iterator<Item = [u32; 2]> {
    [2, 4, 8, 16, 32]
        .into_iter()
        .filter(move |&n| n <= width)
        .flat_map(|band| {
            [1, 2, 4, 8]
                .into_iter()
                .take_while(move |&n| n <= band)
                .map(move |n| [band, n])
        })
}

fn variants(
    model: &Model,
    base: &Trial,
    stage: usize,
    ordering: [u32; 3],
    alpha: f64,
) -> Result<Options> {
    let mut entries = Vec::new();
    let mut costs = Vec::new();
    let mut estimates = Vec::new();
    for entry in shapes(base, stage, ordering) {
        let item = model.predict(entry)?;
        // LinUCB with a cost objective. This is an acquisition heuristic.
        // Final selection uses only measured, checked complete graphs.
        let cost = item.fraction * (-alpha * item.leverage).exp();
        if !cost.is_finite() || cost <= 0.0 {
            return Err("invalid stage cost".into());
        }
        costs.push((cost * 1e9).round().max(1.) as u64);
        entries.push(entry);
        estimates.push(item);
    }
    Ok(Options {
        entries,
        costs,
        estimates,
    })
}

fn compose(a: Entry, b: Entry) -> Plan {
    debug_assert_eq!(a[4..6], b[4..6]);
    debug_assert_eq!(a[6], b[6].min(1));
    [
        a[0], a[1], a[2], a[3], b[0], b[1], b[2], b[3], a[4], a[5], b[6], b[7],
    ]
}

// A single changed layout at a time identifies its incremental cost
// before exploring interactions. Include each applicable alternative
// even when the first prediction has a strong preference for one.
fn isolate_layout(
    base: Plan,
    seen: &BTreeSet<Plan>,
    models: &[Model; 2],
) -> Result<Option<Proposal>> {
    let products = (0..3).map(|product| [product, base[11]]);
    // Pair an uncached control with a middle-sized prefix. All other
    // extents stay in the global search and the single-change probes.
    for layout in products.chain([[2, 0], [2, 12]]) {
        let mut plan = base;
        plan[10..].copy_from_slice(&layout);
        if !seen.contains(&plan) {
            let estimate = [
                models[0].predict(columns(plan, 0))?,
                models[1].predict(columns(plan, 1))?,
            ];
            return Ok(Some(Proposal {
                plan,
                estimate,
                pairs: 1,
                scored: 2,
            }));
        }
    }
    Ok(None)
}

// Sample an incumbent's immediate neighborhood as well as global
// candidates. This separates the effect of one code-generation change
// from a simultaneous change to all fields of both launches.
fn single_changes(base: &Trial, center: Plan, orders: &BTreeSet<[u32; 2]>) -> BTreeSet<Plan> {
    let mut plans = BTreeSet::new();
    for stage in 0..2 {
        let original = columns(center, stage);
        let order = [original[4], original[5], original[6]];
        for shape in shapes(base, stage, order) {
            let mut plan = center;
            plan[4 * stage..4 * stage + 4].copy_from_slice(&shape[..4]);
            if stage == 1 {
                plan[11] = shape[7];
            }
            if plan.iter().zip(center).filter(|(a, b)| **a != *b).count() == 1 {
                plans.insert(plan);
            }
        }
    }
    for order in orders {
        let mut plan = center;
        plan[8..10].copy_from_slice(order);
        plans.insert(plan);
    }
    for product in 0..3 {
        let mut plan = center;
        plan[10] = product;
        plans.insert(plan);
    }
    plans.remove(&center);
    plans
}

fn near(
    plans: BTreeSet<Plan>,
    models: &[Model; 2],
    seen: &BTreeSet<Plan>,
) -> Result<Option<Proposal>> {
    let mut predictions = [BTreeMap::new(), BTreeMap::new()];
    let mut winner = None;
    let mut pairs = 0;
    for plan in plans.difference(seen) {
        let mut predict = |stage: usize| -> Result<Prediction> {
            let entry = columns(*plan, stage);
            let key = predictions[stage].entry(entry);
            match key {
                btree_map::Entry::Occupied(old) => Ok(*old.get()),
                btree_map::Entry::Vacant(new) => Ok(*new.insert(models[stage].predict(entry)?)),
            }
        };
        let estimate = [predict(0)?, predict(1)?];
        let cost = estimate[0].fraction + estimate[1].fraction;
        pairs += 1;
        if winner.as_ref().is_none_or(|(best, _, _)| cost < *best) {
            winner = Some((cost, *plan, estimate));
        }
    }
    Ok(winner.map(|(_, plan, estimate)| Proposal {
        plan,
        estimate,
        pairs,
        scored: predictions.iter().map(BTreeMap::len).sum(),
    }))
}

pub fn next(trials: &[Trial], total: usize, incumbent: Plan) -> Result<Proposal> {
    let base = &trials[0];
    let seen = trials.iter().map(|t| t.plan).collect::<BTreeSet<_>>();
    let models = [Model::fit(trials, 0)?, Model::fit(trials, 1)?];
    if let Some(proposal) = isolate_layout(base.plan, &seen, &models)? {
        return Ok(proposal);
    }
    // Probe uncertain regions early and revisit the current predicted minimum
    // every fourth trial. The last proposal is the best untested prediction.
    let alpha = if trials.len() + 1 == total || trials.len().is_multiple_of(4) {
        0.
    } else {
        0.10
    };
    let mut orders = BTreeSet::from([[0, 0], [base.plan[8], base.plan[9]]]);
    for buckets in [16, 32, 64, 128] {
        for width in [1, 2, 4, 8] {
            orders.insert([buckets, width]);
        }
    }
    if trials.len() % 3 == 1
        && trials.len() + 1 < total
        && let Some(result) = near(single_changes(base, incumbent, &orders), &models, &seen)?
    {
        return Ok(result);
    }
    let mut winner = None;
    let mut pairs = 0;
    let mut scored = 0;
    for [bins, span] in orders {
        // Both sparse consumers share one producer and one support check.
        let mut producer = None;
        for product in 0..3 {
            if product != 2 {
                let options = variants(&models[0], base, 0, [bins, span, product], alpha)?;
                scored += options.entries.len();
                producer = Some(options);
            }
            let a = producer.as_ref().ok_or("missing producer")?;
            let b = variants(&models[1], base, 1, [bins, span, product], alpha)?;
            pairs += a.entries.len() * b.entries.len();
            scored += b.entries.len();
            let selected = minimum_pair(&a.costs, &b.costs, |i, j| {
                seen.contains(&compose(a.entries[i], b.entries[j]))
            });
            if let Some((i, j, cost)) = selected
                && winner.as_ref().is_none_or(|(best, _, _)| cost < *best)
            {
                winner = Some((
                    cost,
                    compose(a.entries[i], b.entries[j]),
                    [a.estimates[i], b.estimates[j]],
                ));
            }
        }
    }
    let (_, plan, estimate) = winner.ok_or("no unexplored legal schedule")?;
    Ok(Proposal {
        plan,
        estimate,
        pairs,
        scored,
    })
}
