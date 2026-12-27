// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Contrast one launch against its own baseline. Only the calibration
//! widths participate in model selection. Entire widths leave the fit at
//! once, including the same kernel under a different reduction policy.

use super::{
    Result,
    data::{Dataset, Key, Series},
    exploration_radius, launch_contrast, launch_curve,
    regression::Update,
};
use std::collections::{BTreeMap, BTreeSet};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Method {
    Constant,
    Issue,
    Learned,
    Hybrid,
    Curve,
    IssueCurve,
    HybridCurve,
}

const METHODS: [Method; 7] = [
    Method::Constant,
    Method::Issue,
    Method::Learned,
    Method::Hybrid,
    Method::Curve,
    Method::IssueCurve,
    Method::HybridCurve,
];

pub struct Encoding {
    x: [f64; 32],
    pub issue: f64,
}

pub fn encode(series: &Series, width: u32, schedulers: u32) -> Result<Encoding> {
    let entry = &series.entry;
    let d = entry.device;
    if schedulers == 0 || schedulers > d.warps {
        return Err("inconsistent scheduler count".into());
    }
    let shape = [
        f64::from(entry.domain.teams()) * f64::from(entry.domain.team_size()),
        f64::from(d.warp),
        f64::from(d.sms),
        f64::from(d.warps),
        f64::from(schedulers),
        f64::from(d.blocks),
        f64::from(d.registers),
        f64::from(d.shared),
        f64::from(entry.registers),
        f64::from(entry.local),
        f64::from(entry.shared),
        series.base()?,
        f64::from(entry.cyclic.map_or(0, |c| c.block())),
        f64::from(entry.worlds),
    ];
    let block = [entry.baseline, width];
    let resident = block.map(|w| f64::from(entry.residency[&w]));
    let (x, issue) = launch_contrast::apply(&shape, &block.map(f64::from), &resident)
        .map_err(|e| format!("launch basis {e:?}"))?;
    if x.iter().any(|v| !v.is_finite()) || !issue.is_finite() || issue <= 0.0 {
        return Err("invalid hardware response".into());
    }
    Ok(Encoding { x, issue })
}

struct Row {
    key: Key,
    base_width: u32,
    width: u32,
    features: Encoding,
    ratio: f64,
}

pub struct Model {
    pub method: Method,
    pub schedulers: u32,
    pub error: f64,
    pub support: BTreeSet<u32>,
    anchors: BTreeMap<Key, BTreeMap<u32, [f64; 5]>>,
    direct: Update,
    hybrid: Update,
}

/// A fitted method must still beat the constant after dropping *any one*
/// calibration width from the scores. Repeated kernel launches and the
/// two modes at that width do not count as independent experiments.
pub(super) fn select_method(losses: &[[f64; 7]]) -> Result<(usize, [f64; 7])> {
    if losses.len() < 2 {
        return Err("need at least two distinct calibration coordinates".into());
    }
    if !losses.iter().flatten().all(|v| v.is_finite() && *v >= 0.0) {
        return Err("invalid calibration loss".into());
    }
    let totals: [f64; 7] = std::array::from_fn(|i| losses.iter().map(|fold| fold[i]).sum());
    let stable = |i: usize| {
        losses
            .iter()
            .all(|fold| totals[i] - fold[i] < totals[0] - fold[0])
    };
    let best = (1..METHODS.len())
        .filter(|&i| stable(i))
        .min_by(|&i, &j| totals[i].total_cmp(&totals[j]))
        .unwrap_or(0);
    Ok((best, totals.map(|total| total / losses.len() as f64)))
}

impl Model {
    fn refit(samples: &[Row], schedulers: u32, omitted: Option<u32>) -> Result<Self> {
        let mut model = Model {
            schedulers,
            method: Method::Constant,
            error: 0.0,
            support: BTreeSet::new(),
            anchors: BTreeMap::new(),
            direct: Update::new(1.0)?,
            hybrid: Update::new(1.0)?,
        };
        for row in samples.iter().filter(|r| Some(r.width) != omitted) {
            model.direct.observe(&row.features.x, row.ratio, 1.0)?;
            model
                .hybrid
                .observe(&row.features.x, row.ratio, row.features.issue)?;
            model.support.insert(row.width);
        }
        for row in samples {
            let points = model.anchors.entry(row.key.clone()).or_default();
            points.insert(
                row.base_width,
                [f64::from(row.base_width), 1.0, 1.0, 1.0, 1.0],
            );
            if Some(row.width) != omitted {
                let x = &row.features;
                let fitted = model.hybrid.estimate.predict(&x.x, x.issue)?;
                points.insert(
                    row.width,
                    [f64::from(row.width), row.ratio, 1.0, x.issue, fitted],
                );
            }
        }
        Ok(model)
    }

    fn predict(&self, key: &Key, width: u32, features: &Encoding) -> Result<[f64; 7]> {
        let direct = self.direct.estimate.predict(&features.x, 1.0)?;
        let fitted = self.hybrid.estimate.predict(&features.x, features.issue)?;
        let query = [f64::from(width), 1.0, features.issue, fitted];
        let mut out = [
            1.0,
            features.issue,
            direct,
            fitted,
            1.0,
            features.issue,
            fitted,
        ];
        if let Some(points) = self.anchors.get(key) {
            let left = points
                .range(..=width)
                .next_back()
                .or_else(|| points.first_key_value());
            let right = points
                .range(width..)
                .next()
                .or_else(|| points.last_key_value());
            if let (Some((_, a)), Some((_, b))) = (left, right) {
                let (curve,) = launch_curve::apply(a, b, &query)
                    .map_err(|e| format!("launch interpolation {e:?}"))?;
                out[4..].copy_from_slice(&curve);
            }
        }
        Ok(out)
    }

    pub fn fit(base: &Dataset, probes: &Dataset, schedulers: u32) -> Result<Self> {
        let mut rows = Vec::new();
        for (key, series) in base {
            let reference = series.base()?;
            for &width in probes[key].samples.keys() {
                if width != series.entry.baseline {
                    rows.push(Row {
                        key: key.clone(),
                        base_width: series.entry.baseline,
                        width,
                        features: encode(series, width, schedulers)?,
                        ratio: probes[key].median(width)? / reference,
                    });
                }
            }
        }
        let mut model = Self::refit(&rows, schedulers, None)?;
        let mut losses = Vec::new();
        for width in &model.support {
            let fold = Self::refit(&rows, schedulers, Some(*width))?;
            let mut sums = [0.; 7];
            let mut count = 0;
            for row in rows.iter().filter(|r| r.width == *width) {
                let ratios = fold.predict(&row.key, row.width, &row.features)?;
                for i in 0..METHODS.len() {
                    sums[i] += (ratios[i] / row.ratio).ln().abs();
                }
                count += 1;
            }
            losses.push(sums.map(|total| total / f64::from(count)));
        }
        let (best, errors) = select_method(&losses)?;
        model.method = METHODS[best];
        model.error = errors[best];
        println!(
            "{} calibration contrasts, leave-one-width-out mean absolute log error {errors:.5?}, selected {:?}",
            rows.len(),
            model.method
        );
        Ok(model)
    }

    pub fn estimate(&self, key: &Key, series: &Series, width: u32) -> Result<Estimate> {
        let features = encode(series, width, self.schedulers)?;
        let ratios = self.predict(key, width, &features)?;
        // Both fits share the same inverse design matrix.
        let (radius,) = exploration_radius::apply(&features.x, &self.direct.covariance)
            .map_err(|e| format!("launch uncertainty {e:?}"))?;
        let ratio = ratios[self.method as usize];
        let surcharge = if width == series.entry.baseline {
            0.0
        } else {
            self.error * (1.0 + radius)
        };
        Ok(Estimate {
            ratios,
            ratio,
            radius,
            cost: ratio * surcharge.exp(),
        })
    }
}

pub struct Estimate {
    pub ratios: [f64; 7],
    pub ratio: f64,
    pub radius: f64,
    pub cost: f64,
}
