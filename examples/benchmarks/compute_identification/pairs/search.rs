// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Result,
    data::{Entry, Plan, Trial, columns},
    estimator::{Model, Prediction},
};
use rumoca_phase_schedule::product::minimum_pair;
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
const QUEUE_BATCHES: [u32; 5] = [0, 1, 2, 4, 8];

// Keep the broad probes even if the allocation fit is unavailable. Add the
// largest cache before each loss of residency. Adjacent unknown allocations
// cannot establish a threshold. Recompute for this fit, layout and device.
fn cache_frontier(mut capacity: impl FnMut(u32) -> Option<u32>) -> BTreeSet<u32> {
    let mut groups = BTreeSet::from(GROUP_COUNTS);
    let mut previous = None;
    for count in 1..=32 {
        let current = capacity(count);
        if let (Some(before), Some(after)) = (previous, current)
            && before > after
        {
            groups.insert(count - 1);
        }
        previous = current;
    }
    groups
}

fn caches(model: &Model, base: &Trial, stage: usize, mut probe: Entry) -> BTreeSet<u32> {
    if stage == 0 {
        return BTreeSet::from([0]);
    }
    // A minimal positive allocation isolates the shared-memory ceiling.
    // Each layout is still ranked with its own predicted register budget.
    let worlds = base.worlds();
    cache_frontier(|groups| {
        probe[7] = groups;
        let bytes = model.storage(probe)?;
        Some(base.device.resident(worlds, 1, bytes))
    })
}

struct Options {
    entries: Vec<Entry>,
    costs: Vec<u64>,
}

fn shapes(model: &Model, base: &Trial, stage: usize, ordering: [u32; 3]) -> Vec<Entry> {
    let anchor = columns(base.plan, stage);
    let width = base.device.hw.warp_size;
    let [bins, span, product] = ordering;
    let mut shapes = BTreeSet::new();
    let mut prototype = anchor;
    prototype[4..7].copy_from_slice(&ordering);
    // Enumerate each allocation once before crossing it with the
    // admitted consumer schedules. Producer launches stay identical.
    prototype[8..10].fill(0);
    prototype[10] = 1;
    shapes.insert(prototype);
    let extents = if stage == 0 {
        QUEUE_BATCHES.to_vec()
    } else {
        model.tiles.choices()
    };
    // Each tile has its own shared-memory residency thresholds. Use the
    // measured baseline while no allocation is known for a given layout.
    for &tile in &extents {
        let mut probe = prototype;
        probe[3] = tile;
        for groups in caches(model, base, stage, probe) {
            probe[7] = groups;
            let shared = model.storage(probe).unwrap_or(base.used[stage][1]);
            let bounds = base.device.bounds(base.worlds(), shared, anchor[2]);
            for bound in bounds {
                shapes.extend(pivot_choices(width).map(|[band, unroll]| {
                    [
                        band, unroll, bound, tile, bins, span, product, groups, 0, 0, 1,
                    ]
                }));
            }
        }
    }
    let modes = if stage == 1 { 4 } else { 1 };
    let widths = model.traffic.choices();
    let mut entries = Vec::with_capacity(shapes.len() * modes * widths.len());
    for mut shape in shapes {
        // The trailing bits sort after all of the unique allocation
        // fields. Expanding them in order preserves deterministic ties.
        for index in 0..modes {
            shape[8] = (index >> 1) as u32;
            shape[9] = (index & 1) as u32;
            for &width in widths {
                shape[10] = width;
                entries.push(shape);
            }
        }
    }
    entries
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
    let entries = shapes(model, base, stage, ordering);
    let costs = entries
        .iter()
        .map(|&entry| model.cost(entry, alpha))
        .collect::<Result<_>>()?;
    Ok(Options { entries, costs })
}

fn compose(a: Entry, b: Entry) -> Plan {
    debug_assert_eq!(a[4..6], b[4..6]);
    debug_assert_eq!(a[6], b[6].min(1));
    [
        a[0], a[1], a[2], a[3], b[0], b[1], b[2], b[3], a[4], a[5], b[6], b[7], b[8], b[9], a[10],
    ]
}

// Pair the consumer control with both compiler allocation policies.
// A vote can change spilling even when the driver reports the same
// residency. Retain the original producer and execution order.
fn control_probes(base: Plan, alternative: Option<u32>) -> impl Iterator<Item = Plan> {
    let mut voted = base;
    voted[12] ^= 1;
    let mut fused = base;
    fused[13] ^= 1;
    let mut both = fused;
    both[12] ^= 1;
    [voted, fused, both]
        .into_iter()
        .chain(alternative.into_iter().flat_map(move |limit| {
            [base, voted, fused, both].map(|mut plan| {
                plan[6] = limit;
                plan
            })
        }))
}

fn alternative_limit(base: &Trial) -> Option<u32> {
    if base.plan[6] != 0 {
        return Some(0);
    }
    let [_, shared, _, resident] = base.used[1];
    base.device
        .bounds(base.worlds(), shared, 0)
        .into_iter()
        .find(|&limit| limit > resident)
}

// Cross the best stage-isolated measurements before searching unmeasured
// shapes. Fixing the other entry also fixes the work order and the shared
// packed/sparse ABI. A joint proposal still needs an intact graph replay.
fn cross_stages(base: Plan, measured: impl IntoIterator<Item = (Plan, f64)>) -> Option<Plan> {
    let anchor = [columns(base, 0), columns(base, 1)];
    let mut best = anchor;
    let mut cost = [1.; 2];
    for (plan, ratio) in measured {
        let proposed = [columns(plan, 0), columns(plan, 1)];
        for i in 0..2 {
            if proposed[1 - i] == anchor[1 - i] && proposed[i] != anchor[i] && ratio < cost[i] {
                best[i] = proposed[i];
                cost[i] = ratio;
            }
        }
    }
    (cost[0] < 1. && cost[1] < 1.).then(|| compose(best[0], best[1]))
}

fn isolate_layout(
    trials: &[Trial],
    seen: &BTreeSet<Plan>,
    models: &[Model; 2],
) -> Result<Option<Proposal>> {
    let first = &trials[0];
    let base = first.plan;
    let measured = trials.iter().map(|trial| {
        (
            models[1].tiles.canonical(trial.plan),
            trial.ratio(first, None).0,
        )
    });
    let joint = cross_stages(base, measured);
    let products = (0..3).map(|product| [product, base[11]]);
    // Pair an uncached control with a middle-sized prefix. All other
    // extents stay in the global search and the single-change probes.
    let stores = models[0].traffic.choices().iter().rev().map(|&width| {
        let mut plan = base;
        plan[14] = width;
        plan
    });
    let controls = control_probes(base, alternative_limit(first));
    let layouts = products.chain([[2, 0], [2, 12]]).map(|layout| {
        let mut plan = base;
        plan[10..12].copy_from_slice(&layout);
        plan
    });
    for plan in stores.chain(controls).chain(layouts).chain(joint) {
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

fn vary(
    plans: &mut BTreeSet<Plan>,
    center: Plan,
    field: usize,
    values: impl IntoIterator<Item = u32>,
) {
    for value in values {
        let mut plan = center;
        plan[field] = value;
        plans.insert(plan);
    }
}

// The global grid only crosses selected unrolls and cache lengths. A local
// search can visit every valid length without rebuilding either Cartesian
// product. The unchanged partner still bounds each pivot choice.
fn local_sizes(plans: &mut BTreeSet<Plan>, center: Plan, width: u32) {
    let powers = || [1, 2, 4, 8, 16, 32].into_iter().take_while(|&n| n <= width);
    for pos in [0, 4] {
        vary(
            plans,
            center,
            pos,
            powers().filter(|&n| n >= center[pos + 1]),
        );
        vary(
            plans,
            center,
            pos + 1,
            powers().filter(|&n| n <= center[pos]),
        );
    }
    vary(plans, center, 11, 0..=32);
}

// Sample the incumbent's immediate neighborhood with one code-generation
// change at a time. Ordering remains a coupled bucket/width decision.
fn single_changes(
    models: &[Model; 2],
    base: &Trial,
    center: Plan,
    orders: &BTreeSet<[u32; 2]>,
) -> BTreeSet<Plan> {
    let mut plans = BTreeSet::new();
    local_sizes(&mut plans, center, base.device.hw.warp_size);
    vary(&mut plans, center, 3, QUEUE_BATCHES);
    vary(&mut plans, center, 7, models[1].tiles.choices());
    vary(&mut plans, center, 10, 0..3);
    vary(&mut plans, center, 12, 0..=1);
    vary(&mut plans, center, 13, 0..=1);
    vary(
        &mut plans,
        center,
        14,
        models[0].traffic.choices().iter().copied(),
    );
    for (stage, model) in models.iter().enumerate() {
        let original = columns(center, stage);
        let shared = model.storage(original).unwrap_or(base.used[stage][1]);
        let bounds = base.device.bounds(base.worlds(), shared, original[2]);
        vary(&mut plans, center, 4 * stage + 2, bounds);
    }
    for order in orders {
        let mut plan = center;
        plan[8..10].copy_from_slice(order);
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
    let models = [Model::fit(trials, 0)?, Model::fit(trials, 1)?];
    let tiles = &models[1].tiles;
    let seen = trials
        .iter()
        .map(|t| tiles.canonical(t.plan))
        .collect::<BTreeSet<_>>();
    let incumbent = tiles.canonical(incumbent);
    if let Some(proposal) = isolate_layout(trials, &seen, &models)? {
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
        && let Some(result) = near(
            single_changes(&models, base, incumbent, &orders),
            &models,
            &seen,
        )?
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
                && winner.as_ref().is_none_or(|(best, _)| cost < *best)
            {
                winner = Some((cost, compose(a.entries[i], b.entries[j])));
            }
        }
    }
    let (_, plan) = winner.ok_or("no unexplored legal schedule")?;
    let estimate = [
        models[0].predict(columns(plan, 0))?,
        models[1].predict(columns(plan, 1))?,
    ];
    Ok(Proposal {
        plan,
        estimate,
        pairs,
        scored,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{data::decode_plan, stage_design};

    #[test]
    fn cache_thresholds_follow_current_layout_and_device() {
        let baseline = BTreeSet::from(GROUP_COUNTS);
        assert_eq!(cache_frontier(|_| None), baseline);
        // Neither side of an unknown allocation proves a residency change.
        assert_eq!(
            cache_frontier(|n| (n != 7).then_some(if n < 7 { 3 } else { 1 })),
            baseline
        );
        for capacity in [64, 128, 256] {
            for stride in 1..=5 {
                let fit = |n| capacity / (32 + n * stride);
                let actual = cache_frontier(|n| Some(fit(n)));
                let mut expected = baseline.clone();
                // Exhaustively find the greatest extent at each residency.
                for blocks in 1..=capacity / 32 {
                    if let Some(last) = (1..=32).rfind(|&n| fit(n) == blocks) {
                        expected.insert(last);
                    }
                }
                assert_eq!(actual, expected);
            }
        }
    }

    #[test]
    fn local_extents_cover_each_legal_single_change() {
        let center = decode_plan("32 2 3 1 8 1 8 2 64 2 2 12 0").unwrap();
        let mut plans = BTreeSet::new();
        local_sizes(&mut plans, center, 32);
        let mut expected = BTreeSet::new();
        for i in [0, 1, 4, 5, 11] {
            for n in 0u32..=32 {
                let mut plan = center;
                plan[i] = n;
                if i == 11 || (n.is_power_of_two() && plan[0] >= plan[1] && plan[4] >= plan[5]) {
                    expected.insert(plan);
                }
            }
        }
        assert_eq!(plans, expected);
    }

    #[test]
    fn isolate_allocation_interactions_without_changing_ownership() {
        let base = decode_plan("8 2 3 1 4 1 8 2 64 2 2 12 0").unwrap();
        assert_eq!(control_probes(base, None).count(), 3);
        let mut variants = BTreeSet::new();
        for plan in control_probes(base, Some(0)) {
            assert_eq!(columns(plan, 0), columns(base, 0));
            variants.insert((plan[6], plan[12], plan[13]));
            let mut restored = plan;
            restored[6] = base[6];
            restored[12..].copy_from_slice(&base[12..]);
            assert_eq!(restored, base);
        }
        assert_eq!(
            variants,
            BTreeSet::from([
                (8, 1, 0),
                (8, 0, 1),
                (8, 1, 1),
                (0, 0, 0),
                (0, 0, 1),
                (0, 1, 0),
                (0, 1, 1)
            ])
        );
    }

    #[test]
    fn fold_placement_is_independent_of_control_and_allocation() {
        for control in 0..=1 {
            let old = format!("8 1 2 0 4 2 4 0 4 8 2 16 {control}");
            let base = decode_plan(&old).unwrap();
            let fused = decode_plan(&format!("{old} 1")).unwrap();
            assert_eq!(base[13], 0);
            assert_eq!(columns(base, 0), columns(fused, 0));
            assert_eq!(columns(base, 1)[..9], columns(fused, 1)[..9]);
            assert_eq!(columns(fused, 1)[8..], [control, 1, 1]);
            assert_eq!(compose(columns(base, 0), columns(fused, 1)), fused);
        }
    }

    #[test]
    fn combine_isolated_gains_and_reject_shared_changes() {
        let base = decode_plan("8 2 3 1 4 1 8 2 64 2 2 12 0").unwrap();
        let mut a = base;
        a[14] = 4;
        let mut b = base;
        b[12] = 1;
        let mut joint = b;
        joint[14] = 4;
        let mut change = base;
        change[8] = 32;
        for ratio in [1., 1.05] {
            assert_eq!(
                cross_stages(base, [(a, ratio), (b, 0.95), (change, 0.5)]),
                None
            );
        }
        assert_eq!(
            cross_stages(base, [(b, 0.97), (change, 0.5), (a, 0.96)]),
            Some(joint)
        );
    }

    #[test]
    fn store_width_changes_only_the_producer() {
        let old = "8 1 2 0 4 2 4 0 4 8 2 16 1 1";
        let base = decode_plan(old).unwrap();
        assert_eq!(base[14], 1);
        for width in [1, 2, 4] {
            let plan = decode_plan(&format!("{old} {width}")).unwrap();
            let consumer = columns(base, 1);
            assert_eq!(columns(plan, 1), consumer);
            let producer = columns(plan, 0);
            assert_eq!(producer[8..], [0, 0, width]);
            assert_eq!(compose(producer, consumer), plan);
        }
    }

    #[test]
    fn control_changes_only_the_consumer() {
        let old = "8 1 2 0 4 2 4 0 4 8 2 16";
        let mut plan = decode_plan(old).unwrap();
        let producer = columns(plan, 0);
        assert_eq!(plan[12], 0);
        for control in 0..=1 {
            plan[12] = control;
            assert_eq!(decode_plan(&format!("{old} {control}")).unwrap(), plan);
            assert_eq!(columns(plan, 0), producer);
            let consumer = columns(plan, 1);
            assert_eq!(compose(producer, consumer), plan);
            let input = consumer.map(f64::from);
            let device = [32., 32., 1024., 65536., 49152., 1.];
            let (design,) = stage_design::apply(
                input.first_chunk().unwrap(),
                &device,
                input[8],
                &[0.; 2],
                input[9],
                0.,
            )
            .unwrap();
            assert_eq!(design[29], f64::from(control));
            assert_eq!(design[24], 0.);
            let mut unrestricted = input;
            unrestricted[2] = 0.;
            let (other,) = stage_design::apply(
                unrestricted.first_chunk().unwrap(),
                &device,
                input[8],
                &[0.; 2],
                input[9],
                0.,
            )
            .unwrap();
            assert_eq!(other[24], f64::from(control));
        }
        for invalid in ["2", "-1", "0 2", "0 1 0", "0 0 3", "0 1 2 3", "x"] {
            assert!(decode_plan(&format!("{old} {invalid}")).is_err());
        }
    }
}
