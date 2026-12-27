// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Contrast one launch against its own baseline. Only the calibration
//! widths participate in model selection. Entire widths leave the fit at
//! once, including the same kernel under a different reduction policy.

use super::{
    Result,
    data::{Dataset, Key, Series},
    exploration_radius, launch_contrast, launch_cost, launch_curve,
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

type Points = BTreeMap<u32, [f64; 5]>;

fn interpolate(points: &Points, width: u32, query: [f64; 4]) -> Result<[f64; 3]> {
    let Some((_, a)) = points
        .range(..=width)
        .next_back()
        .or_else(|| points.first_key_value())
    else {
        return Err("empty launch curve".into());
    };
    let (_, b) = points
        .range(width..)
        .next()
        .or_else(|| points.last_key_value())
        .ok_or("empty launch curve")?;
    let (curve,) =
        launch_curve::apply(a, b, &query).map_err(|e| format!("launch interpolation {e:?}"))?;
    Ok(curve)
}

/// Retain the inflation of each measured time relative to its pooled
/// median. Interpolation uses the same log weights as the nominal curve.
#[derive(Default)]
struct Drift {
    ratios: Points,
    windows: BTreeMap<u32, f64>,
}

impl Drift {
    fn observe(
        &mut self,
        width: u32,
        ratio: f64,
        reference: [f64; 3],
        observed: [f64; 3],
    ) -> Result<()> {
        let (upper, worst) = launch_cost::apply(ratio, 0., 0., &reference, &observed)
            .map_err(|e| format!("launch drift {e:?}"))?;
        self.ratios
            .insert(width, [f64::from(width), upper, ratio, ratio, ratio]);
        if worst > 0. {
            self.windows.insert(width, worst);
        }
        Ok(())
    }

    fn bound(&self, width: u32, ratio: f64) -> Result<f64> {
        let query = [f64::from(width), ratio, ratio, ratio];
        Ok(interpolate(&self.ratios, width, query)?[0].max(ratio))
    }
}

pub struct Model {
    pub method: Method,
    pub schedulers: u32,
    pub error: f64,
    pub support: BTreeSet<u32>,
    anchors: BTreeMap<Key, Points>,
    drift: BTreeMap<Key, Drift>,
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
            drift: BTreeMap::new(),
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
            out[4..].copy_from_slice(&interpolate(points, width, query)?);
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
        model.observe_windows(base, probes)?;
        println!(
            "{} calibration contrasts, leave-one-width-out mean absolute log error {errors:.5?}, selected {:?}",
            rows.len(),
            model.method
        );
        Ok(model)
    }

    fn observe_windows(&mut self, base: &Dataset, probes: &Dataset) -> Result<()> {
        // Only the residual curves interpolate their measured knots
        // exactly. Never use the validation traces to choose a cost.
        if matches!(
            self.method,
            Method::Curve | Method::IssueCurve | Method::HybridCurve
        ) {
            for (key, series) in base {
                let control = series.entry.baseline;
                let reference = series.windows(control)?;
                let mut drift = Drift::default();
                drift.observe(control, 1., reference, reference)?;
                let Some(points) = self.anchors.get(key) else {
                    continue;
                };
                for (&width, point) in points {
                    if width != control {
                        drift.observe(width, point[1], reference, probes[key].windows(width)?)?;
                    }
                }
                self.drift.insert(key.clone(), drift);
            }
        }
        Ok(())
    }

    pub fn estimate(&self, key: &Key, series: &Series, width: u32) -> Result<Estimate> {
        let features = encode(series, width, self.schedulers)?;
        let ratios = self.predict(key, width, &features)?;
        // Both fits share the same inverse design matrix.
        let (radius,) = exploration_radius::apply(&features.x, &self.direct.covariance)
            .map_err(|e| format!("launch uncertainty {e:?}"))?;
        let ratio = ratios[self.method as usize];
        let (cost, worst_window) =
            self.guarded(key, series.entry.baseline, width, ratio, radius)?;
        Ok(Estimate {
            ratios,
            ratio,
            radius,
            cost,
            worst_window,
        })
    }

    fn guarded(
        &self,
        key: &Key,
        baseline: u32,
        width: u32,
        ratio: f64,
        radius: f64,
    ) -> Result<(f64, f64)> {
        if width == baseline {
            return Ok((1., 0.));
        }
        let mut guarded = ratio;
        if let Some(drift) = self.drift.get(key) {
            if let Some(&worst) = drift.windows.get(&width) {
                return Ok((drift.ratios[&width][1], worst));
            }
            guarded = drift.bound(width, ratio)?;
        }
        launch_cost::apply(guarded, self.error, radius, &[0.; 3], &[0.; 3])
            .map_err(|e| format!("launch cost {e:?}").into())
    }
}

pub struct Estimate {
    pub ratios: [f64; 7],
    pub ratio: f64,
    pub radius: f64,
    pub cost: f64,
    pub worst_window: f64,
}

#[test]
fn interpolating_next_to_a_noisy_measurement_cannot_hide_its_drift() -> Result<()> {
    let mut drift = Drift::default();
    let control = [100.; 3];
    drift.observe(128, 1., control, control)?;
    drift.observe(512, 0.81, control, [79., 81., 121.])?;
    // 256 lies exactly halfway between the two widths in log space.
    // The apparent 10% gain becomes a 10% loss at the upper envelope.
    assert!((drift.bound(256, 0.90)? - 1.10).abs() < 1e-12);
    assert!(!drift.windows.contains_key(&256));
    assert_eq!(drift.bound(128, 1.)?, 1.);
    Ok(())
}
