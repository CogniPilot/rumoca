// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Extend a sparse profile using a known allocation difference between
//! two schedules. Transfer elapsed time with a measured per-world contrast.

use super::{Curve, Estimate, Profile, Source, memory_error};
use crate::calibration::{interpolate, median};
use std::{collections::BTreeMap, num::NonZeroU64, sync::Arc};

#[derive(Debug)]
pub(super) struct Variant {
    model: Arc<Shared>,
    added: bool,
}

#[derive(Debug)]
struct Shared {
    common: BTreeMap<u32, Point>,
    extra_bytes_per_world: u64,
    fixed_update_ns: Option<u64>,
    allowance: u64,
    floor: u64,
}

#[derive(Debug)]
struct Point {
    bytes: u64,
    elapsed: [Option<u64>; 2],
}

impl<K: Ord> Profile<K> {
    /// Share the resident allocation of two implementations that differ
    /// by an additive per-world buffer and a per-world time offset.
    /// A common measurement count identifies both differences. Without
    /// one, supply the allocation size and the fixed part of an update
    /// from an independent stage profile.
    ///
    /// Returns false if a variant or a matching count for inference is
    /// absent. No new schedule is constructed. Same-key brackets win.
    pub fn pair(
        &mut self,
        base: &K,
        extended: &K,
        fixed_update_ns: Option<NonZeroU64>,
        extra_bytes_per_world: Option<NonZeroU64>,
    ) -> Result<bool, &'static str> {
        if base == extended {
            return Err("expected distinct variants");
        }
        let (Some(a), Some(b)) = (self.0.get(base), self.0.get(extended)) else {
            return Ok(false);
        };
        if a.points.is_empty() || b.points.is_empty() {
            return Ok(false);
        }
        if a.paired.is_some() || b.paired.is_some() {
            return Err("schedule already paired");
        }
        let Some(bytes) = extra_bytes_per_world.or_else(|| measured_bytes(a, b)) else {
            return Ok(false);
        };
        let overlap = a.points.keys().any(|n| b.points.contains_key(n));
        if !overlap && fixed_update_ns.is_none() {
            return Ok(false);
        }
        let fallback = fixed_update_ns.filter(|_| !overlap).map(NonZeroU64::get);
        let model = Arc::new(Shared::fit(a, b, bytes.get(), fallback)?);
        for (key, added) in [(base, false), (extended, true)] {
            let curve = self.0.get_mut(key).expect("both variants were measured");
            curve.paired = Some(Variant {
                model: Arc::clone(&model),
                added,
            });
        }
        Ok(true)
    }
}

fn measured_bytes(a: &Curve, b: &Curve) -> Option<NonZeroU64> {
    let mut rates = Vec::new();
    for (&worlds, x) in &a.points {
        if let Some(y) = b.points.get(&worlds) {
            let delta = y.resident_bytes.checked_sub(x.resident_bytes)?;
            rates.push(delta.div_ceil(u64::from(worlds)));
        }
    }
    if rates.is_empty() {
        return None;
    }
    NonZeroU64::new(median(&mut rates))
}

impl Shared {
    fn fit(
        a: &Curve,
        b: &Curve,
        extra_bytes_per_world: u64,
        fixed_update_ns: Option<u64>,
    ) -> Result<Self, &'static str> {
        if fixed_update_ns.is_some_and(|fixed| {
            a.points
                .values()
                .chain(b.points.values())
                .any(|obs| obs.elapsed_ns <= fixed)
        }) {
            return Err("fixed time must be below the measured update time");
        }
        let mut common = BTreeMap::new();
        let mut peak = 0;
        let mut mismatch = 0;
        for (arm, curve, extra) in [(0, a, 0), (1, b, extra_bytes_per_world)] {
            for (&n, obs) in &curve.points {
                peak = peak.max(obs.resident_bytes);
                let baseline = extra
                    .checked_mul(u64::from(n))
                    .and_then(|cost| obs.resident_bytes.checked_sub(cost))
                    .filter(|&value| value > 0)
                    .ok_or("extra storage must be below the measured allocation")?;
                let point = common.entry(n).or_insert(Point {
                    bytes: baseline,
                    elapsed: [None; 2],
                });
                mismatch = mismatch.max(baseline.abs_diff(point.bytes));
                point.bytes = point.bytes.max(baseline);
                point.elapsed[arm] = Some(obs.elapsed_ns);
            }
        }
        let sizes: Vec<_> = common
            .iter()
            .map(|(&n, point)| (n as usize, point.bytes))
            .collect();
        let error = memory_error(&sizes);
        // Include disagreement at paired counts as well as interpolation
        // error. With only two sizes retain the larger *observed* peak.
        let allowance = mismatch.saturating_add(error.unwrap_or(0));
        let floor = if error.is_none() { peak } else { 0 };
        Ok(Self {
            common,
            extra_bytes_per_world,
            fixed_update_ns,
            allowance,
            floor,
        })
    }

    fn measured_delta(&self, n: u32) -> Option<(u32, i128)> {
        self.common
            .iter()
            .filter_map(|(&k, p)| {
                let [base, added] = p.elapsed;
                Some((k, i128::from(added?) - i128::from(base?)))
            })
            .min_by_key(|&(k, _)| k.abs_diff(n))
    }
}

fn blend(lower: u32, left: u64, upper: u32, right: u64, n: u32) -> u64 {
    if lower == upper {
        left
    } else {
        interpolate((lower as usize, left), (upper as usize, right), n as usize)
    }
}

impl Variant {
    fn timing(&self, curve: &Curve, n: u32, lower: u32, upper: u32) -> Option<(u32, u64)> {
        let m = &self.model;
        if let Some(fixed) = m.fixed_update_ns {
            // There is no measured toggle. Scale only the variable part of
            // this schedule's closest observation.
            let (&anchor, point) = curve
                .points
                .range(..n)
                .next_back()
                .or_else(|| curve.points.range(n..).next())?;
            let varying = u128::from(point.elapsed_ns - fixed) * u128::from(n);
            let scaled = varying.div_ceil(u128::from(anchor));
            return Some((anchor, fixed.checked_add(u64::try_from(scaled).ok()?)?));
        }
        // Express each endpoint in the requested implementation before
        // interpolating. Caching can help or hurt.
        let (anchor, delta) = m.measured_delta(n)?;
        let converted = |k: u32| {
            let values = m.common.get(&k)?.elapsed;
            if let Some(measured) = values[usize::from(self.added)] {
                return Some(measured);
            }
            let other = i128::from(values[usize::from(!self.added)]?);
            let diff = if self.added { delta } else { -delta };
            let divisor = i128::from(anchor);
            let total = other * divisor + diff * i128::from(k);
            let t = u64::try_from((total + divisor / 2) / divisor).ok()?;
            (t > 0).then_some(t)
        };
        Some((
            anchor,
            blend(lower, converted(lower)?, upper, converted(upper)?, n),
        ))
    }

    pub(super) fn estimate(&self, curve: &Curve, n: u32) -> Option<Estimate> {
        let m = &self.model;
        let (&lower, a) = m.common.range(..=n).next_back()?;
        let (&upper, b) = m.common.range(n..).next()?;
        let common = blend(lower, a.bytes, upper, b.bytes, n);
        let charge = if self.added {
            m.extra_bytes_per_world.checked_mul(u64::from(n))?
        } else {
            0
        };
        let resident_bytes = common.checked_add(charge)?;
        let allowance_bytes = m.allowance.max(m.floor.saturating_sub(resident_bytes));

        let (anchor, elapsed_ns) = self.timing(curve, n, lower, upper)?;
        Some(Estimate {
            elapsed_ns,
            resident_bytes,
            allowance_bytes,
            source: Source::Paired {
                lower,
                upper,
                anchor,
                extra_bytes_per_world: m.extra_bytes_per_world,
                fixed_update_ns: m.fixed_update_ns,
            },
        })
    }
}
