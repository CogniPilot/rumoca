//! Requested output coordinates are independent of how many event rows
//! a solver emitted. A gap invalidates the three-way convergence check.

use anyhow::{Result, ensure};
use serde::Serialize;

pub(super) fn checked_change(time: f64, left: f64, right: f64) -> Result<f64> {
    let change = (left - right).abs();
    ensure!(
        change.is_finite(),
        "absolute change between reference samples is not finite at {time}"
    );
    Ok(change)
}

#[derive(Clone, Copy)]
pub(super) enum Observation {
    Missing,
    Event { low: f64, high: f64 },
    Value(f64),
}

impl Observation {
    fn range(self) -> Option<(f64, f64)> {
        match self {
            Self::Missing => None,
            Self::Value(v) => Some((v, v)),
            Self::Event { low, high } => Some((low, high)),
        }
    }
}

/// The distance between disjoint ranges is a lower bound for every
/// pairing. The farthest two endpoints bound every pairing from above.
#[derive(Debug, Default, Serialize)]
pub(super) struct ChangeBounds {
    pub initial_lower: f64,
    pub confirmation_upper: f64,
}

impl ChangeBounds {
    pub(super) fn record(&mut self, time: f64, samples: [Observation; 3]) -> Result<()> {
        let [Some((a, b)), Some((c, d)), Some((e, f))] = samples.map(Observation::range) else {
            // GridFailure records gaps and will reject this study.
            return Ok(());
        };
        let lower = (c - b).max(a - d).max(0.0);
        let upper = (d - e).max(f - c);
        ensure!(
            lower.is_finite() && upper.is_finite(),
            "non-finite change bound at {time}"
        );
        self.initial_lower = self.initial_lower.max(lower);
        self.confirmation_upper = self.confirmation_upper.max(upper);
        Ok(())
    }
}

#[derive(Debug, Default, Serialize)]
pub(super) struct Gaps {
    pub count: usize,
    pub first: Option<f64>,
    pub last: Option<f64>,
}

#[derive(Debug, Serialize)]
pub(super) struct Pair {
    pub samples: usize,
    pub time: f64,
    pub values: [f64; 2],
    pub absolute_change: f64,
}

#[derive(Debug, Serialize)]
pub(super) struct GridFailure {
    pub tolerances: [f64; 3],
    pub gaps: [Gaps; 3],
    pub complete_pair: Option<Pair>,
}

impl std::fmt::Display for GridFailure {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "OMC skipped requested output times on the regular grid.")
    }
}

impl std::error::Error for GridFailure {}

impl GridFailure {
    pub(super) fn new(tolerances: [f64; 3]) -> Self {
        Self {
            tolerances,
            gaps: Default::default(),
            complete_pair: None,
        }
    }

    pub(super) fn record(&mut self, time: f64, samples: [Observation; 3]) -> Result<()> {
        for (value, gaps) in samples.iter().zip(&mut self.gaps) {
            if matches!(value, Observation::Missing) {
                gaps.count += 1;
                gaps.first.get_or_insert(time);
                gaps.last = Some(time);
            }
        }
        if self.gaps[1].count != 0 || self.gaps[2].count != 0 {
            self.complete_pair = None;
            return Ok(());
        }
        let [_, Observation::Value(selected), Observation::Value(tight)] = samples else {
            return Ok(());
        };
        let absolute_change = checked_change(time, selected, tight)?;
        let pair = self.complete_pair.get_or_insert(Pair {
            samples: 0,
            time,
            values: [selected, tight],
            absolute_change,
        });
        pair.samples += 1;
        if pair.absolute_change < absolute_change {
            pair.time = time;
            pair.values = [selected, tight];
            pair.absolute_change = absolute_change;
        }
        Ok(())
    }
}
