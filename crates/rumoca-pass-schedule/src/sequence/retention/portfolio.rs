// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Select two tapes under one budget using complete operation timings.
//! The auxiliary allocation is discrete unless the caller establishes
//! that its intermediate prefixes use the same implementation.
use super::{BTreeMap, Curve, Plan, Profile, best_prefix, interpolate};
use crate::calibration::median;
use std::num::NonZeroUsize;

/// The caller admits each consecutive auxiliary record up to this limit.
/// Both record types must be independently replayable at every prefix.
#[derive(Clone, Copy, Debug)]
pub struct AuxiliaryPrefix {
    pub record_bytes: NonZeroUsize,
    pub limit: usize,
}

/// One profile per measured auxiliary allocation in bytes.
#[derive(Debug)]
pub struct Portfolio<K>(BTreeMap<usize, Profile<K>>);

impl<K: Copy + Ord> Portfolio<K> {
    /// Rows give (auxiliary bytes, batch, steps, implementation, prefix, ns).
    pub fn new(
        rows: impl IntoIterator<Item = (usize, usize, usize, K, usize, u64)>,
    ) -> Result<Self, &'static str> {
        let mut groups = BTreeMap::new();
        for (bytes, n, h, k, prefix, ns) in rows {
            groups
                .entry(bytes)
                .or_insert_with(Vec::new)
                .push((n, h, k, prefix, ns));
        }
        if groups.is_empty() {
            return Err("empty retention portfolio");
        }
        groups
            .into_iter()
            .map(|(bytes, rows)| Ok((bytes, Profile::new(rows)?)))
            .collect::<Result<_, _>>()
            .map(Self)
    }

    /// Median of independent whole-run means for each measured point.
    /// An update within a run is not an independent replicate. Aggregate
    /// before interpolating so repeated points cannot bias other shapes.
    pub fn from_trials(
        trials: impl IntoIterator<Item = (usize, usize, usize, K, usize, u64)>,
    ) -> Result<Self, &'static str> {
        let mut samples = BTreeMap::new();
        for (bytes, batch, steps, key, prefix, ns) in trials {
            if ns == 0 {
                return Err("invalid checkpoint timing");
            }
            samples
                .entry((bytes, batch, steps, key, prefix))
                .or_insert_with(Vec::new)
                .push(ns);
        }
        Self::new(
            samples
                .into_iter()
                .map(|((b, n, h, k, count), mut times)| (b, n, h, k, count, median(&mut times))),
        )
    }

    // Keep grouping alternatives visible even when they reserve equal space.
    fn candidates(
        &self,
        batch: usize,
        steps: usize,
        budget: usize,
        record_bytes: usize,
    ) -> impl Iterator<Item = (usize, K, Plan)> + '_ {
        self.0
            .range(..=budget)
            .filter_map(move |(&bytes, profile)| {
                let capacity = (budget - bytes).checked_div(record_bytes)?;
                Some((bytes, profile, capacity))
            })
            .flat_map(move |(bytes, profile, capacity)| {
                profile
                    .candidates(batch, steps, capacity)
                    .map(move |(key, plan)| (bytes, key, plan))
            })
    }

    /// Return (auxiliary bytes, implementation, prefix). An unmeasured
    /// shape or a budget below every reservation has no prediction.
    pub fn select(
        &self,
        batch: usize,
        steps: usize,
        budget: usize,
        record_bytes: usize,
    ) -> Option<(usize, K, Plan)> {
        self.select_with(batch, steps, budget, record_bytes, |_, _, _| {})
    }

    /// Report the cheapest legal prefix for every affordable reservation
    /// and implementation, in order of bytes then key, during selection.
    /// This lets callers retime close competitors without a second search.
    pub fn select_with(
        &self,
        batch: usize,
        steps: usize,
        budget: usize,
        record_bytes: usize,
        report: impl FnMut(usize, K, Plan),
    ) -> Option<(usize, K, Plan)> {
        self.select_with_auxiliary(batch, steps, budget, record_bytes, None, report)
    }

    /// Optionally price intermediate whole-record reservations. Report the
    /// measured reservations first, followed by the interpolated choices.
    /// Primary costs are never extrapolated beyond either measured curve.
    pub fn select_with_auxiliary(
        &self,
        batch: usize,
        steps: usize,
        budget: usize,
        record_bytes: usize,
        auxiliary: Option<AuxiliaryPrefix>,
        mut report: impl FnMut(usize, K, Plan),
    ) -> Option<(usize, K, Plan)> {
        let primary = NonZeroUsize::new(record_bytes)?;
        let extra = auxiliary
            .into_iter()
            .flat_map(|tape| self.intermediate(batch, steps, budget, primary, tape));
        self.candidates(batch, steps, budget, record_bytes)
            .chain(extra)
            .inspect(|&(bytes, key, plan)| report(bytes, key, plan))
            .min_by_key(|(bytes, key, plan)| {
                // Capacity bounds the product and sum by the caller's budget.
                (
                    plan.duration_ns(),
                    bytes + record_bytes * plan.count(),
                    *bytes,
                    *key,
                )
            })
    }

    // Scan one tape only. A pair of adjacent curves with matching knots
    // defines a piecewise bilinear cost surface. For fixed auxiliary bytes
    // its minimum is at a knot or the affordable end of the primary tape.
    fn intermediate(
        &self,
        batch: usize,
        steps: usize,
        budget: usize,
        primary: NonZeroUsize,
        auxiliary: AuxiliaryPrefix,
    ) -> impl Iterator<Item = (usize, K, Plan)> + '_ {
        let stride = auxiliary.record_bytes.get();
        let limit = auxiliary.limit.min(budget / stride);
        let profiles = self.0.iter().filter_map(move |(&bytes, profile)| {
            let variants = profile.curves.get(&(batch, steps))?;
            Some((bytes, variants))
        });
        profiles
            .clone()
            .zip(profiles.skip(1))
            .flat_map(move |((a, left), (b, right))| {
                left.iter().filter_map(move |(&key, low)| {
                    let high = right.get(&key)?;
                    low.keys()
                        .eq(high.keys())
                        .then_some((key, (a, low), (b, high)))
                })
            })
            .flat_map(move |(key, left, right)| {
                auxiliary
                    .interior(left.0, right.0, limit)
                    .map(move |slots| {
                        let bytes = slots * stride;
                        let cap = (budget - bytes) / primary;
                        (bytes, key, blended_prefix(left, right, bytes, cap))
                    })
            })
    }
}

fn blended_prefix(
    (a, low): (usize, &Curve),
    (b, high): (usize, &Curve),
    bytes: usize,
    capacity: usize,
) -> Plan {
    let blend = |lo, hi| {
        let x = Plan {
            count: a,
            duration_ns: lo,
        };
        let y = Plan {
            count: b,
            duration_ns: hi,
        };
        interpolate(x, y, bytes).duration_ns()
    };
    let points = low
        .range(1..)
        .zip(high.range(1..))
        .map(|((&count, &lo), (_, &hi))| (count, blend(lo, hi)));
    best_prefix(blend(low[&0], high[&0]), points, capacity)
}

impl AuxiliaryPrefix {
    fn interior(self, a: usize, b: usize, limit: usize) -> std::ops::Range<usize> {
        let size = self.record_bytes.get();
        if !a.is_multiple_of(size) || !b.is_multiple_of(size) || b / size > self.limit {
            return 0..0;
        }
        // a < b, so the first interior index cannot overflow.
        a / size + 1..(b / size).min(limit.saturating_add(1))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn price_both_allocations_without_combining_unrelated_measurements() {
        let p = Portfolio::new([
            (0, 8, 4, 0, 0, 300),
            (0, 8, 4, 1, 4, 180),
            (25, 8, 4, 0, 0, 215),
            (25, 8, 4, 1, 4, 165),
            (25, 8, 4, 2, 4, 155),
        ])
        .unwrap();
        let choose = |budget| {
            p.select(8, 4, budget, 10)
                .map(|(b, k, x)| (b, k, x.count(), x.duration_ns()))
        };
        assert_eq!(choose(24), Some((0, 1, 2, 240)));
        assert_eq!(choose(25), Some((25, 0, 0, 215)));
        assert_eq!(choose(40), Some((0, 1, 4, 180)));
        assert_eq!(choose(55), Some((25, 2, 3, 170)));
        assert_eq!(choose(65), Some((25, 2, 4, 155)));
        assert_eq!(p.select(7, 4, 65, 10), None);
        assert_eq!(p.select(8, 4, 65, 0), None);
    }

    #[test]
    fn expose_competing_implementations_within_one_reservation() {
        let p = Portfolio::from_trials([
            (2, 8, 4, 0, 0, 100),
            (2, 8, 4, 2, 4, 80),
            (2, 8, 4, 1, 4, 80),
            (8, 8, 4, 0, 0, 50),
            (1, 1, 4, 0, 0, 20),
        ])
        .unwrap();
        let mut seen = Vec::new();
        let selected = p.select_with(8, 4, 4, 1, |b, k, plan| {
            seen.push((b, k, plan.count(), plan.duration_ns()));
        });
        assert_eq!(seen, [(2, 0, 0, 100), (2, 1, 2, 90), (2, 2, 2, 90)]);
        assert_eq!(selected, p.select(8, 4, 4, 1));
        assert_eq!(selected.unwrap().1, 1);
    }

    #[test]
    fn aggregate_whole_trials_before_interpolation() {
        let rows = [
            (0, 8, 4, 1, 0, 800),
            (0, 8, 4, 1, 4, 660),
            (0, 8, 4, 1, 4, 1150),
            (0, 8, 4, 1, 4, 670),
            (10, 8, 4, 1, 0, 760),
            (10, 8, 4, 1, 4, 680),
            (10, 8, 4, 1, 4, 690),
            (0, 1, 4, 1, 0, 22),
        ];
        assert!(Portfolio::new(rows).is_err());
        for p in [
            Portfolio::from_trials(rows),
            Portfolio::from_trials(rows.into_iter().rev()),
        ] {
            let p = p.unwrap();
            let choices = p
                .candidates(8, 4, 30, 10)
                .map(|(b, _, p)| (b, p.count(), p.duration_ns()))
                .collect::<Vec<_>>();
            assert_eq!(choices, [(0, 3, 703), (10, 2, 723)]);
            assert_eq!(p.select(8, 4, 30, 10).unwrap().0, 0);
            assert_eq!(p.select(1, 4, 30, 10).unwrap().2.duration_ns(), 22);
        }
    }

    fn tape(bytes: usize, limit: usize) -> Option<AuxiliaryPrefix> {
        Some(AuxiliaryPrefix {
            record_bytes: NonZeroUsize::new(bytes)?,
            limit,
        })
    }

    #[test]
    fn search_both_prefixes_matches_exhaustive_integer_budget_search() {
        // Savings from each tape depend on the other. These samples give
        // an exact bilinear surface with integer prices at every point.
        let price = |s: usize, p: usize| (500 - 12 * s - 20 * p + s * p) as u64;
        let rows = [0, 4, 7]
            .into_iter()
            .flat_map(|s| [0, 5, 8].map(move |p| (3 * s, 42, 8, (), p, price(s, p))));
        let profile = Portfolio::new(rows).unwrap();
        for budget in 0..=72 {
            let mut reported = Vec::new();
            let (bytes, _, plan) = profile
                .select_with_auxiliary(42, 8, budget, 5, tape(3, 7), |b, _, p| {
                    assert!(b + 5 * p.count() <= budget);
                    assert_eq!(p.duration_ns(), price(b / 3, p.count()));
                    reported.push(b / 3);
                })
                .unwrap();
            reported.sort_unstable();
            assert_eq!(reported, (0..=7.min(budget / 3)).collect::<Vec<_>>());
            let expected = (0..=7)
                .flat_map(|s| (0..=8).map(move |p| (price(s, p), 3 * s + 5 * p, 3 * s, p)))
                .filter(|&(_, cost, _, _)| cost <= budget)
                .min()
                .unwrap();
            assert_eq!(
                (
                    plan.duration_ns(),
                    bytes + 5 * plan.count(),
                    bytes,
                    plan.count()
                ),
                expected,
            );
        }
    }

    #[test]
    fn only_blend_matching_prefixes_shapes_and_keys() {
        let p = Portfolio::new([
            (0, 2, 8, 0, 0, 200),
            (0, 2, 8, 0, 8, 80),
            (0, 2, 8, 1, 8, 72),
            (8, 2, 8, 0, 0, 140),
            (8, 2, 8, 0, 8, 52),
            (8, 2, 8, 1, 6, 60),
            (8, 2, 8, 2, 8, 42),
            (4, 1, 8, 0, 0, 1),
        ])
        .unwrap();
        let mut seen = Vec::new();
        let best = p.select_with_auxiliary(2, 8, 4, 1, tape(2, 4), |b, k, plan| {
            if b > 0 {
                seen.push((b, k, plan.count(), plan.duration_ns()));
            }
        });
        assert_eq!(seen, [(2, 0, 2, 157), (4, 0, 0, 170)]);
        assert_eq!(best, p.select(2, 8, 4, 1));
        for shape in [None, tape(3, 4), tape(2, 3)] {
            let result = p.select_with_auxiliary(2, 8, 7, 1, shape, |b, _, _| assert_eq!(b, 0));
            assert_eq!(result, p.select(2, 8, 7, 1));
        }
        assert!(
            p.select_with_auxiliary(2, 8, 4, 0, tape(2, 4), |_, _, _| unreachable!())
                .is_none()
        );
    }

    #[test]
    fn auxiliary_slots_use_only_legal_interiors_at_size_limits() {
        let keys = tape(1, usize::MAX).unwrap();
        let max = usize::MAX;
        assert_eq!(
            keys.interior(max - 2, max, max).collect::<Vec<_>>(),
            [max - 1]
        );
        let p = Portfolio::new([
            (max - 2, 1, 1, (), 0, u64::MAX),
            (max, 1, 1, (), 0, u64::MAX - 2),
        ])
        .unwrap();
        let best = p
            .select_with_auxiliary(1, 1, max - 1, max, Some(keys), |_, _, _| {})
            .unwrap();
        assert_eq!(best.0, max - 1);
        assert_eq!(best.2.duration_ns(), u64::MAX - 1);
    }

    #[test]
    fn reject_bad_trials_even_when_the_median_would_hide_them() {
        let point = |ns| (0, 1, 1, (), 0, ns);
        assert!(Portfolio::from_trials([point(0), point(2), point(3)]).is_err());
        let p = Portfolio::from_trials([point(u64::MAX - 1), point(u64::MAX)]).unwrap();
        assert_eq!(p.select(1, 1, 0, 1).unwrap().2.duration_ns(), u64::MAX);
    }

    #[test]
    fn every_reservation_needs_its_own_baseline() {
        assert!(Portfolio::new([(0, 3, 4, (), 0, 100), (16, 3, 4, (), 2, 30)]).is_err());
        let p = Portfolio::new([(usize::MAX, 3, 4, (), 0, 100)]).unwrap();
        assert_eq!(p.select(3, 4, usize::MAX - 1, 1), None);
        assert_eq!(p.select(3, 4, usize::MAX, usize::MAX).unwrap().2.count(), 0);
    }
}
