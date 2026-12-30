// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Choose a schedule and, optionally, a batch size for one deployment.
//!
//! All rows must describe the same device, learner, numerical contract,
//! update horizon and timing boundary. A key identifies an implementation
//! whose timings may be interpolated across the supplied legal batch sizes.
//! The caller separates incompatible dispatch regimes into different keys.
//! Cost predictions never authorize a new kernel or an allocation.

mod shared;

use crate::calibration::{interpolate, median};
use std::{cmp::Ordering, collections::BTreeMap, num::NonZeroU32};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Objective {
    /// Minimize complete update time at this exact count.
    Fixed(NonZeroU32),
    /// Minimize time per environment step over the allowed counts.
    MaxThroughput,
}

/// One independent run. Time is the warmed mean duration of one update.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Trial<K> {
    pub schedule: K,
    pub worlds: u32,
    pub elapsed_ns: u64,
    pub resident_bytes: u64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Source {
    Measured {
        runs: usize,
    },
    /// Fixed shape and launch. Only the layout changed.
    Layout {
        evaluations: usize,
    },
    Interpolated {
        lower: u32,
        upper: u32,
    },
    /// The anchor is a measured toggle, or one observed count of this
    /// variant when a fixed stage time was supplied for disjoint sizes.
    Paired {
        lower: u32,
        upper: u32,
        anchor: u32,
        extra_bytes_per_world: u64,
        fixed_update_ns: Option<u64>,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Estimate {
    pub elapsed_ns: u64,
    pub resident_bytes: u64,
    /// Extra memory requested for an interpolated allocation. This is
    /// an empirical allowance. A device allocation can still fail.
    pub allowance_bytes: u64,
    pub source: Source,
}

impl Estimate {
    pub fn fits(&self, budget_bytes: u64) -> bool {
        self.resident_bytes
            .checked_add(self.allowance_bytes)
            .is_some_and(|need| need <= budget_bytes)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Choice<'a, K> {
    pub worlds: NonZeroU32,
    pub schedule: &'a K,
    pub estimate: Estimate,
}

impl<K: Ord> Choice<'_, K> {
    /// The horizon is constant across the experiment. Cancel it before
    /// comparing ratios, and avoid rounding the duration of a single step.
    fn compare(&self, other: &Self) -> Ordering {
        let a = u128::from(self.estimate.elapsed_ns) * u128::from(other.worlds.get());
        let b = u128::from(other.estimate.elapsed_ns) * u128::from(self.worlds.get());
        a.cmp(&b)
            .then_with(|| {
                self.estimate
                    .resident_bytes
                    .cmp(&other.estimate.resident_bytes)
            })
            .then_with(|| self.worlds.cmp(&other.worlds))
            .then_with(|| self.schedule.cmp(other.schedule))
    }

    pub fn ns_per_step(&self, horizon: NonZeroU32) -> f64 {
        self.estimate.elapsed_ns as f64 / f64::from(self.worlds.get()) / f64::from(horizon.get())
    }
}

#[derive(Debug, Default)]
struct Samples {
    times: Vec<u64>,
    resident_bytes: u64,
}

impl Samples {
    fn estimate(mut self) -> Estimate {
        Estimate {
            elapsed_ns: median(&mut self.times),
            resident_bytes: self.resident_bytes,
            allowance_bytes: 0,
            source: Source::Measured {
                runs: self.times.len(),
            },
        }
    }
}

#[derive(Debug)]
struct Curve {
    points: BTreeMap<u32, Estimate>,
    layouts: BTreeMap<u32, Estimate>,
    allowance_bytes: Option<u64>,
    paired: Option<shared::Variant>,
}

// Price each interior count from its immediate neighbors, as for a new size.
fn memory_error(sizes: &[(usize, u64)]) -> Option<u64> {
    sizes
        .windows(3)
        .map(|w| interpolate(w[0], w[2], w[1].0).abs_diff(w[1].1))
        .max()
}

impl Curve {
    fn fit(samples: BTreeMap<u32, Samples>) -> Self {
        let points: BTreeMap<_, _> = samples
            .into_iter()
            .map(|(n, s)| (n, s.estimate()))
            .collect();
        let sizes: Vec<_> = points
            .iter()
            .map(|(&n, e)| (n as usize, e.resident_bytes))
            .collect();
        Self {
            points,
            layouts: BTreeMap::new(),
            allowance_bytes: memory_error(&sizes),
            paired: None,
        }
    }
}

#[derive(Debug)]
pub struct Profile<K>(BTreeMap<K, Curve>);

impl<K: Ord> Profile<K> {
    /// Use the median independent run and the largest observed allocation
    /// at each measured size. Incomplete or zero-cost trials are errors.
    pub fn fit(trials: impl IntoIterator<Item = Trial<K>>) -> Result<Self, &'static str> {
        let mut data = BTreeMap::<K, BTreeMap<u32, Samples>>::new();
        for row in trials {
            if row.worlds == 0 || row.elapsed_ns == 0 || row.resident_bytes == 0 {
                return Err("batch calibration requires positive counts, times and memory");
            }
            let point = data
                .entry(row.schedule)
                .or_default()
                .entry(row.worlds)
                .or_default();
            point.times.push(row.elapsed_ns);
            point.resident_bytes = point.resident_bytes.max(row.resident_bytes);
        }
        if data.is_empty() {
            return Err("empty batch profile");
        }
        Ok(Self(
            data.into_iter().map(|(k, p)| (k, Curve::fit(p))).collect(),
        ))
    }

    pub fn schedules(&self) -> impl Iterator<Item = &K> {
        self.0.keys()
    }

    /// Supply a complete time and allocation predicted by a layout search
    /// for one exact shape. It cannot become a calibration or interpolation
    /// anchor. A measured cost at this point always takes precedence.
    pub fn project_layout(
        &mut self,
        trial: Trial<K>,
        allowance_bytes: u64,
        evaluations: usize,
    ) -> Result<(), &'static str> {
        if trial.worlds == 0
            || trial.elapsed_ns == 0
            || trial.resident_bytes == 0
            || evaluations == 0
        {
            return Err("expected a complete positive layout forecast");
        }
        let curve = self
            .0
            .entry(trial.schedule)
            .or_insert_with(|| Curve::fit(BTreeMap::new()));
        if curve.layouts.contains_key(&trial.worlds) {
            return Err("duplicate layout forecast");
        }
        curve.layouts.insert(
            trial.worlds,
            Estimate {
                elapsed_ns: trial.elapsed_ns,
                resident_bytes: trial.resident_bytes,
                allowance_bytes,
                source: Source::Layout { evaluations },
            },
        );
        Ok(())
    }

    /// Measured points and explicit layout forecasts take precedence. Bracket an unseen count with
    /// observations of the same implementation. A fixed overhead plus
    /// per-world work is locally affine in elapsed time. An explicitly
    /// paired variant can extend coverage inside their combined range.
    pub fn estimate(&self, key: &K, worlds: NonZeroU32) -> Option<Estimate> {
        let curve = self.0.get(key)?;
        let points = &curve.points;
        let n = worlds.get();
        if let Some(point) = points.get(&n).or_else(|| curve.layouts.get(&n)) {
            return Some(*point);
        }
        let (Some((&lower, a)), Some((&upper, b))) =
            (points.range(..n).next_back(), points.range(n..).next())
        else {
            return curve.paired.as_ref()?.estimate(curve, n);
        };
        let blend = |x, y| interpolate((lower as usize, x), (upper as usize, y), n as usize);
        let resident_bytes = blend(a.resident_bytes, b.resident_bytes);
        // With just two measurements there is no way to cross-validate.
        // Reserve at least the larger observed allocation in that case.
        let allowance_bytes = curve
            .allowance_bytes
            .unwrap_or_else(|| a.resident_bytes.max(b.resident_bytes) - resident_bytes);
        Some(Estimate {
            elapsed_ns: blend(a.elapsed_ns, b.elapsed_ns),
            resident_bytes,
            allowance_bytes,
            source: Source::Interpolated { lower, upper },
        })
    }

    /// Search only caller-admitted pairs. The caller may decline a launch,
    /// supply a stricter memory bound, or require an exact measurement.
    /// An unpriced fixed count cannot silently fall back to another count.
    pub fn select<'a>(
        &'a self,
        objective: Objective,
        admitted: impl IntoIterator<Item = (NonZeroU32, &'a K)>,
        budget_bytes: u64,
    ) -> Option<Choice<'a, K>> {
        self.select_with_timing(objective, admitted, budget_bytes, |_, _, time| time)
    }

    /// Refine elapsed time between calibration points with an independent
    /// workload fit. Memory bounds, exact measurements, legal implementations
    /// and the calibrated domain remain under the batch profile's control.
    pub fn select_with_timing<'a>(
        &'a self,
        objective: Objective,
        admitted: impl IntoIterator<Item = (NonZeroU32, &'a K)>,
        budget_bytes: u64,
        interpolate_ns: impl Fn(NonZeroU32, &K, u64) -> u64,
    ) -> Option<Choice<'a, K>> {
        admitted
            .into_iter()
            .filter_map(|(worlds, key)| {
                if let Objective::Fixed(requested) = objective
                    && worlds != requested
                {
                    return None;
                }
                let mut estimate = self.estimate(key, worlds)?;
                if matches!(estimate.source, Source::Interpolated { .. }) {
                    estimate.elapsed_ns = interpolate_ns(worlds, key, estimate.elapsed_ns);
                }
                (estimate.elapsed_ns > 0 && estimate.fits(budget_bytes)).then_some(Choice {
                    worlds,
                    schedule: key,
                    estimate,
                })
            })
            .min_by(Choice::compare)
    }
}

#[cfg(test)]
mod tests;
