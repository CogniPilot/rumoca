//! Requested output coordinates are independent of how many event rows
//! a solver emitted. A gap invalidates the three-way convergence check.

use anyhow::{Result, ensure};
use serde::Serialize;

#[derive(Clone, Copy)]
pub(super) enum Observation {
    Missing,
    Event,
    Value(f64),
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
        let absolute_change = (selected - tight).abs();
        ensure!(
            absolute_change.is_finite(),
            "non-finite difference at {time}"
        );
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
