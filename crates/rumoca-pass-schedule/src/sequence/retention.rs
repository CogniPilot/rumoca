// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Choose how many equal-sized records to keep for a reverse sweep. The
//! caller establishes that each interval can be replayed from its boundary,
//! that a retained prefix preserves the result and that the workspace for
//! replay is already reserved. Measure the complete operation to capture
//! costs shared by the two sweeps, including the cost of writing the tape.

mod portfolio;
pub use portfolio::{AuxiliaryPrefix, Portfolio};

use crate::calibration;
use std::collections::BTreeMap;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct Plan {
    count: usize,
    duration_ns: u64,
}

impl Plan {
    pub fn count(self) -> usize {
        self.count
    }

    pub fn duration_ns(self) -> u64 {
        self.duration_ns
    }
}

type Curve = BTreeMap<usize, u64>;
type Shape = (usize, usize);

/// One deployment on one device. Each shape has a common replay baseline
/// and one timing curve per alternative implementation of a retained step.
/// The key can identify any legal schedule, independently of the target.
#[derive(Debug)]
pub struct Profile<K> {
    curves: BTreeMap<Shape, BTreeMap<K, Curve>>,
}

impl<K: Ord + Copy> Profile<K> {
    /// Rows give (batch, steps, implementation, retained prefix, elapsed ns).
    /// Count zero must occur once per shape and is shared across variants.
    pub fn new(
        rows: impl IntoIterator<Item = (usize, usize, K, usize, u64)>,
    ) -> Result<Self, &'static str> {
        let mut curves = BTreeMap::<Shape, BTreeMap<K, Curve>>::new();
        let mut baseline = BTreeMap::new();
        for (batch, steps, key, count, ns) in rows {
            if batch == 0 || steps == 0 || count > steps || ns == 0 {
                return Err("invalid checkpoint timing");
            }
            let shape = (batch, steps);
            if count == 0 && baseline.insert(shape, ns).is_some() {
                return Err("duplicate replay baseline");
            }
            let curve = curves.entry(shape).or_default().entry(key).or_default();
            if curve.insert(count, ns).is_some() {
                return Err("duplicate checkpoint timing");
            }
        }
        if curves.is_empty() || curves.len() != baseline.len() {
            return Err("each checkpoint curve needs a replay baseline");
        }
        for (shape, variants) in &mut curves {
            for curve in variants.values_mut() {
                curve.insert(0, baseline[shape]);
            }
        }
        Ok(Self { curves })
    }

    /// Minimize estimated time for this exact shape. Equal prices prefer
    /// fewer records, then the lower key. Never extrapolate, mix different
    /// implementations when interpolating, or infer an unmeasured shape.
    pub fn select(&self, batch: usize, steps: usize, capacity: usize) -> Option<(K, Plan)> {
        self.candidates(batch, steps, capacity)
            .min_by_key(|(key, plan)| (plan.duration_ns, plan.count, *key))
    }

    fn candidates(
        &self,
        batch: usize,
        steps: usize,
        capacity: usize,
    ) -> impl Iterator<Item = (K, Plan)> + '_ {
        self.curves
            .get(&(batch, steps))
            .into_iter()
            .flatten()
            .map(move |(&key, curve)| {
                (
                    key,
                    best_prefix(
                        curve[&0],
                        curve.range(1..).map(|(&n, &t)| (n, t)),
                        capacity.min(steps),
                    ),
                )
            })
    }
}

// A piecewise linear segment reaches its minimum at an endpoint or at the
// capacity. O(measurements) time, O(1) extra space, independent of horizon.
fn best_prefix(
    duration_ns: u64,
    points: impl Iterator<Item = (usize, u64)>,
    capacity: usize,
) -> Plan {
    let mut best = Plan {
        count: 0,
        duration_ns,
    };
    let mut previous = best;
    for (count, duration_ns) in points {
        let mut choice = Plan { count, duration_ns };
        if count > capacity {
            choice = interpolate(previous, choice, capacity);
        }
        if choice.duration_ns < best.duration_ns {
            best = choice;
        }
        if count >= capacity {
            break;
        }
        previous = choice;
    }
    best
}

fn interpolate(a: Plan, b: Plan, count: usize) -> Plan {
    Plan {
        count,
        duration_ns: calibration::interpolate(
            (a.count, a.duration_ns),
            (b.count, b.duration_ns),
            count,
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn retain_only_when_profitable_and_priced() {
        let p = Profile::new([
            (4, 8, (), 0, 100),
            (4, 8, (), 8, 110),
            (1, 8, (), 0, 80),
            (1, 8, (), 4, 56),
        ])
        .unwrap();
        assert_eq!(p.select(4, 8, 8).unwrap().1.count(), 0);
        assert_eq!(p.select(1, 8, 8).unwrap().1.count(), 4);
        assert_eq!(p.select(1, 8, 0).unwrap().1.count(), 0);
        assert_eq!(
            p.select(1, 8, 3),
            Some((
                (),
                Plan {
                    count: 3,
                    duration_ns: 62
                }
            ))
        );
        assert_eq!(p.select(1, 7, 8), None);
        assert_eq!(p.select(3, 8, 8), None);
    }

    #[test]
    fn compare_complete_curves_without_interpolating_across_variants() {
        let p = Profile::new([(1, 8, 0, 0, 100), (1, 8, 1, 4, 60), (1, 8, 2, 8, 44)]).unwrap();
        assert_eq!(
            p.select(1, 8, 5),
            Some((
                1,
                Plan {
                    count: 4,
                    duration_ns: 60
                }
            ))
        );
        assert_eq!(
            p.select(1, 8, 6),
            Some((
                2,
                Plan {
                    count: 6,
                    duration_ns: 58
                }
            ))
        );
        assert_eq!(
            p.select(1, 8, 8),
            Some((
                2,
                Plan {
                    count: 8,
                    duration_ns: 44
                }
            ))
        );
    }

    #[test]
    fn search_crosses_local_minima_and_handles_large_times() {
        let p = Profile::new([
            (1, 8, (), 0, 100),
            (1, 8, (), 2, 60),
            (1, 8, (), 4, 80),
            (1, 8, (), 8, 40),
        ])
        .unwrap();
        assert_eq!(p.select(1, 8, 6).unwrap().1.count(), 2);
        assert_eq!(
            p.select(1, 8, 7),
            Some((
                (),
                Plan {
                    count: 7,
                    duration_ns: 50
                }
            ))
        );
        assert_eq!(p.select(1, 8, usize::MAX).unwrap().1.count(), 8);
        let p = Profile::new([(1, 3, (), 0, u64::MAX), (1, 3, (), 3, u64::MAX - 4)]).unwrap();
        assert_eq!(p.select(1, 3, 2).unwrap().1.duration_ns(), u64::MAX - 3);
    }

    #[test]
    fn reject_missing_baseline_duplicates_and_impossible_records() {
        assert!(Profile::<u8>::new([]).is_err());
        assert!(Profile::new([(1, 1, 1, 1, 42)]).is_err());
        assert!(Profile::new([(1, 1, 1, 0, 42), (1, 1, 2, 0, 2)]).is_err());
        assert!(Profile::new([(1, 1, 1, 0, 42), (1, 1, 2, 1, 2), (1, 1, 2, 1, 3)]).is_err());
        for row in [
            (0, 1, 1, 0, 2),
            (1, 0, 1, 0, 2),
            (1, 1, 1, 2, 2),
            (1, 1, 1, 0, 0),
        ] {
            assert!(Profile::new([(1, 1, 0, 0, 1), row]).is_err());
        }
    }
}
