// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Keep predictions for the alternatives alongside the observed winner.
//! Validation never contributes a timing to the calibration directory.
use super::{AuxiliaryPrefix, Costs, Result, ReverseLaunch};
use rumoca_phase_schedule::sequence::retention::Plan;
use serde::Serialize;
use std::{fs::File, io::Write, path::Path};

#[derive(Clone, Copy, Serialize)]
pub(super) struct Candidate {
    pub(super) slope_bytes: usize,
    #[serde(flatten)]
    pub(super) launch: ReverseLaunch,
    pub(super) retained: usize,
    predicted_ns: u64,
}

impl Candidate {
    fn new(slope_bytes: usize, launch: ReverseLaunch, plan: Plan) -> Self {
        Self {
            slope_bytes,
            launch: if plan.count() == 0 {
                ReverseLaunch::default()
            } else {
                launch
            },
            retained: plan.count(),
            predicted_ns: plan.duration_ns(),
        }
    }
}

#[derive(Serialize)]
pub(in crate::g1_sensitivity::window) struct Forecast {
    deployment: String,
    worlds: usize,
    horizon: usize,
    budget_bytes: usize,
    physics_record_bytes: usize,
    pub(super) selected: Candidate,
    candidates: Vec<Candidate>,
}

impl Forecast {
    pub(super) fn select(
        (deployment, costs): (String, Costs),
        worlds: usize,
        horizon: usize,
        budget_bytes: usize,
        physics_record_bytes: usize,
        tape: Option<AuxiliaryPrefix>,
    ) -> Option<Self> {
        let mut candidates = Vec::new();
        let (bytes, launch, plan) = costs.select_with_auxiliary(
            worlds, horizon, budget_bytes, physics_record_bytes, tape,
            |b, group, plan| {
                eprintln!(
                    "checkpoint candidate slope_bytes={b} span={:?} max_blocks_per_sm={} retained={} estimate_ns={}",
                    group.span(), group.max_blocks_per_sm(), plan.count(), plan.duration_ns()
                );
                candidates.push(Candidate::new(b, group, plan));
            },
        )?;
        eprintln!("checkpoint update estimate {} ns", plan.duration_ns());
        Some(Self {
            deployment,
            worlds,
            horizon,
            budget_bytes,
            physics_record_bytes,
            selected: Candidate::new(bytes, launch, plan),
            candidates,
        })
    }

    fn validate(&self, seed: u32, actual_ns: u64) -> Result<Validation<'_>> {
        if actual_ns == 0 {
            return Err("missing update duration".into());
        }
        let predicted = self.selected.predicted_ns;
        Ok(Validation {
            seed,
            actual_ns,
            absolute_error_pct: 100.0 * predicted.abs_diff(actual_ns) as f64 / actual_ns as f64,
            forecast: self,
        })
    }

    pub(in crate::g1_sensitivity::window) fn write(
        &self,
        out: &Path,
        seed: u32,
        actual_ns: u64,
    ) -> Result<()> {
        let report = self.validate(seed, actual_ns)?;
        let text = toml::to_string(&report)?;
        File::create_new(out.join("validation.toml"))?.write_all(text.as_bytes())?;
        eprintln!(
            "checkpoint validation predicted_ns={} actual_ns={actual_ns} absolute_error_pct={:.3}",
            self.selected.predicted_ns, report.absolute_error_pct
        );
        Ok(())
    }
}

#[derive(Serialize)]
struct Validation<'a> {
    seed: u32,
    actual_ns: u64,
    absolute_error_pct: f64,
    forecast: &'a Forecast,
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::num::NonZeroUsize;

    #[test]
    fn validate_interpolated_choice_without_labelling_other_candidates_as_measured() -> Result<()> {
        let default = ReverseLaunch::default();
        let joined = ReverseLaunch::new(Some(2), 5)?;
        let costs = Costs::new([
            (0, 8, 4, default, 0, 300),
            (0, 8, 4, joined, 4, 100),
            (4, 8, 4, default, 0, 260),
            (4, 8, 4, joined, 4, 60),
        ])?;
        let tape = AuxiliaryPrefix {
            record_bytes: NonZeroUsize::new(1).unwrap(),
            limit: 4,
        };
        let plan = Forecast::select(("fixture".into(), costs), 8, 4, 6, 1, Some(tape)).unwrap();
        assert!(plan.validate(42, 0).is_err());
        let text = toml::to_string(&plan.validate(42, 100)?)?;
        let report: toml::Value = toml::from_str(&text)?;
        let choice = &report["forecast"]["selected"];
        assert_eq!(choice["predicted_ns"].as_integer(), Some(80));
        assert_eq!(choice["slope_bytes"].as_integer(), Some(2));
        assert_eq!(choice["retained"].as_integer(), Some(4));
        assert_eq!(choice["span"].as_integer(), Some(2));
        assert_eq!(choice["max_blocks_per_sm"].as_integer(), Some(5));
        assert_eq!(report["absolute_error_pct"].as_float(), Some(20.0));
        let rows = report["forecast"]["candidates"].as_array().unwrap();
        assert!(rows.contains(choice));
        assert!(
            rows.iter()
                .any(|row| row["predicted_ns"].as_integer() == Some(100))
        );
        assert!(rows.iter().all(|row| row.get("actual_ns").is_none()));
        assert!(report.get("timing").is_none());
        Ok(())
    }
}
