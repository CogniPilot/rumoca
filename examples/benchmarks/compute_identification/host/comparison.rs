// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A resample keeps the paired mappings, all depths and both methods together.

use super::{
    Result,
    data::Split,
    model::{Case, Method, Predictors},
    scores,
};
use std::{collections::BTreeMap, io::Write};

const DRAWS: usize = 50_000;

pub struct Stream(u64);

impl Stream {
    pub fn new() -> Self {
        Self(20261226)
    }
    pub fn index(&mut self, n: usize) -> usize {
        self.0 = self.0.wrapping_add(0x9e3779b97f4a7c15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58476d1ce4e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d049bb133111eb);
        z ^= z >> 31;
        ((u128::from(z) * n as u128) >> 64) as usize
    }
}

#[derive(Default, Copy, Clone)]
struct Change {
    log_ratio: f64,
    error_delta: f64,
    count: usize,
}

impl Change {
    fn accumulate(&mut self, x: &Self) {
        self.log_ratio += x.log_ratio;
        self.error_delta += x.error_delta;
        self.count += x.count;
    }

    fn effects(self) -> [f64; 2] {
        [
            100. * (self.log_ratio / self.count as f64).exp_m1(),
            self.error_delta / self.count as f64,
        ]
    }
}

fn interval(clusters: &[Change]) -> [[f64; 2]; 2] {
    let mut rng = Stream::new();
    let mut samples = [Vec::with_capacity(DRAWS), Vec::with_capacity(DRAWS)];
    for _ in 0..DRAWS {
        let mut total = Change::default();
        for _ in 0..clusters.len() {
            total.accumulate(&clusters[rng.index(clusters.len())]);
        }
        for (values, value) in samples.iter_mut().zip(total.effects()) {
            values.push(value);
        }
    }
    samples.map(|mut values| {
        values.sort_by(f64::total_cmp);
        [values[DRAWS / 40 - 1], values[DRAWS * 39 / 40 - 1]]
    })
}

fn mapping(case: &Case, model: &Predictors, method: Method) -> Result<(usize, f64)> {
    let ns = case
        .inputs
        .iter()
        .map(|x| model.estimate(method, x))
        .collect::<Result<Vec<_>>>()?;
    let error = ns
        .iter()
        .zip(&case.measured)
        .map(|(p, y)| (p / y - 1.).abs())
        .sum::<f64>();
    Ok((scores::choose(&ns)?, 100. * error / ns.len() as f64))
}

pub const HEADER: &str = "run\tclusters\tworkloads\tsame_layout\tfaster\tequal_time\tslower\ttime_delta_pct\tlo\thi\tmape_delta_pp\tlo\thi";

pub fn paired(id: usize, model: &Predictors, cases: &[Case], out: &mut impl Write) -> Result<()> {
    let mut clusters = BTreeMap::new();
    let mut same = 0;
    let mut counts = [0; 3];
    let mut total = Change::default();
    for c in cases.iter().filter(|c| c.work.split() == Split::Test) {
        let (p, e1) = mapping(c, model, Method::Parametric)?;
        let (h, e2) = mapping(c, model, Method::Hybrid)?;
        let t = c.measured[h] / c.measured[p];
        same += usize::from(h == p);
        counts[if t < 1. {
            0
        } else if t == 1. {
            1
        } else {
            2
        }] += 1;
        let difference = Change {
            log_ratio: t.ln(),
            error_delta: e2 - e1,
            count: 1,
        };
        total.accumulate(&difference);
        clusters
            .entry((c.work.groups, c.work.points))
            .or_insert_with(Change::default)
            .accumulate(&difference);
    }
    let cells = clusters.into_values().collect::<Vec<_>>();
    if cells.is_empty() || cells.iter().any(|c| c.count != 4) {
        return Err("expected all four depths for each held-out cluster".into());
    }
    let [t, e] = total.effects();
    let [[t0, t1], [e0, e1]] = interval(&cells);
    let [wins, ties, losses] = counts;
    writeln!(
        out,
        "{id}\t{}\t{}\t{same}\t{wins}\t{ties}\t{losses}\t{t:.6}\t{t0:.6}\t{t1:.6}\t{e:.6}\t{e0:.6}\t{e1:.6}",
        cells.len(),
        total.count
    )?;
    Ok(())
}
