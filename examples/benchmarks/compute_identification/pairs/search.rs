// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    Result,
    data::{Entry, Plan, Trial, columns},
    estimator::{Model, Prediction},
};
use rumoca_pass_schedule::product::minimum_pair;
use std::collections::BTreeSet;

pub struct Proposal {
    pub plan: Plan,
    pub estimate: [Prediction; 2],
    pub pairs: usize,
    pub scored: usize,
}

struct Options {
    entries: Vec<Entry>,
    costs: Vec<u64>,
    estimates: Vec<Prediction>,
}

fn variants(
    model: &Model,
    base: &Trial,
    stage: usize,
    ordering: [u32; 2],
    alpha: f64,
) -> Result<Options> {
    let anchor = columns(base.plan, stage);
    let width = base.device.hw.warp_size;
    let [bins, span] = ordering;
    let mut shapes = BTreeSet::new();
    let mut prototype = anchor;
    prototype[4..].copy_from_slice(&ordering);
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
    for &bound in &bounds {
        for &tile in &extents {
            for band in [2, 4, 8, 16, 32] {
                for unroll in [1, 2, 4, 8] {
                    if band <= width && unroll <= band {
                        shapes.insert([band, unroll, bound, tile, bins, span]);
                    }
                }
            }
        }
    }
    let mut entries = Vec::new();
    let mut costs = Vec::new();
    let mut estimates = Vec::new();
    for entry in shapes {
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
    debug_assert_eq!(a[4..], b[4..]);
    [a[0], a[1], a[2], a[3], b[0], b[1], b[2], b[3], a[4], a[5]]
}

pub fn next(trials: &[Trial], total: usize) -> Result<Proposal> {
    let base = &trials[0];
    let seen = trials.iter().map(|t| t.plan).collect::<BTreeSet<_>>();
    let models = [Model::fit(trials, 0)?, Model::fit(trials, 1)?];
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
    let mut winner = None;
    let mut pairs = 0;
    let mut scored = 0;
    for order in orders {
        let a = variants(&models[0], base, 0, order, alpha)?;
        let b = variants(&models[1], base, 1, order, alpha)?;
        pairs += a.entries.len() * b.entries.len();
        scored += a.entries.len() + b.entries.len();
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
    let (_, plan, estimate) = winner.ok_or("no unexplored legal schedule")?;
    Ok(Proposal {
        plan,
        estimate,
        pairs,
        scored,
    })
}
