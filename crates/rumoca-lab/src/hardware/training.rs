// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Apply the Lab workload fit to one deployment at a time. The caller binds
//! timings to a device, task, numerical contract and recording mode. Validation
//! samples never participate in the forecast being checked.

use super::Result;
use crate::timing::identification::HardwareFit;
use rumoca_phase_schedule::{
    batch::{Objective, Profile, Source, Trial},
    hardware::check_prediction,
};
use serde::{Deserialize, Serialize};
use std::{
    io,
    num::{NonZeroU32, NonZeroU64},
};

#[derive(Deserialize)]
#[serde(tag = "action", rename_all = "lowercase", deny_unknown_fields)]
enum Request {
    Plan {
        counts: Vec<NonZeroU32>,
        budget: NonZeroU64,
        horizon: NonZeroU32,
        trials: Vec<Measurement>,
    },
    Check {
        predicted: NonZeroU64,
        samples: Vec<NonZeroU64>,
    },
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Measurement {
    count: NonZeroU32,
    nanos: NonZeroU64,
    bytes: NonZeroU64,
}

#[derive(Serialize)]
struct Forecast {
    count: NonZeroU32,
    nanos: u64,
    rate: f64,
    bytes: u64,
    measured: bool,
}

#[derive(Serialize)]
struct Plan {
    method: String,
    error_percent: Option<f64>,
    selected: Option<Forecast>,
    candidates: Vec<Forecast>,
}

fn plan(
    counts: Vec<NonZeroU32>,
    budget: NonZeroU64,
    horizon: NonZeroU32,
    trials: Vec<Measurement>,
) -> Result<Plan> {
    let mut pairs = Vec::with_capacity(trials.len() * 2);
    let profile = Profile::fit(trials.into_iter().map(|m| {
        pairs.extend([f64::from(m.count.get()), m.nanos.get() as f64 / 1e6]);
        Trial {
            schedule: (),
            worlds: m.count.get(),
            elapsed_ns: m.nanos.get(),
            resident_bytes: m.bytes.get(),
        }
    }))?;
    let fit = HardwareFit::new(&pairs);
    let estimate = |count: NonZeroU32, _: &(), linear| {
        fit.estimate(count.get().into())
            .map_or(linear, |ms| (ms * 1e6).round() as u64)
    };
    let price = |objective, admitted: &[NonZeroU32]| {
        profile
            .select_with_timing(
                objective,
                admitted.iter().map(|&count| (count, &())),
                budget.get(),
                estimate,
            )
            .map(|c| Forecast {
                count: c.worlds,
                nanos: c.estimate.elapsed_ns,
                rate: 1e9 / c.ns_per_step(horizon),
                bytes: c.estimate.resident_bytes + c.estimate.allowance_bytes,
                measured: matches!(c.estimate.source, Source::Measured { .. }),
            })
    };
    // Keep the prediction for the count that wins validation, even if the
    // first proposal loses to a neighbor. Never re-fit on validation samples.
    let selected = price(Objective::MaxThroughput, &counts);
    let candidates = counts
        .into_iter()
        .filter_map(|n| price(Objective::Fixed(n), &[n]))
        .collect();
    Ok(Plan {
        method: fit.method(),
        error_percent: fit.error_percent(),
        selected,
        candidates,
    })
}

#[derive(Serialize)]
struct Validation {
    median_ns: u64,
    error_percent: f64,
    warn: bool,
}

fn validate(predicted: NonZeroU64, samples: Vec<NonZeroU64>) -> Option<Validation> {
    let times = samples.into_iter().map(NonZeroU64::get).collect::<Vec<_>>();
    let result = check_prediction(predicted.get(), &times)?;
    Some(Validation {
        median_ns: result.observed_ns,
        error_percent: result.relative_error * 100.,
        warn: result.warn,
    })
}

pub(super) fn run() -> Result<()> {
    let request = serde_json::from_reader(io::stdin().lock())?;
    let out = io::stdout().lock();
    match request {
        Request::Plan {
            counts,
            budget,
            horizon,
            trials,
        } => {
            serde_json::to_writer(out, &plan(counts, budget, horizon, trials)?)?;
        }
        Request::Check { predicted, samples } => {
            serde_json::to_writer(out, &validate(predicted, samples))?;
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn count(n: u32) -> NonZeroU32 {
        NonZeroU32::new(n).unwrap()
    }

    fn value(n: u64) -> NonZeroU64 {
        NonZeroU64::new(n).unwrap()
    }

    fn sample(n: u32) -> Measurement {
        Measurement {
            count: count(n),
            nanos: value((u64::from(n) + 10) * 1000),
            bytes: value(u64::from(n) * 100),
        }
    }

    #[test]
    fn model_prices_only_admitted_counts_under_the_memory_budget() {
        let samples = [2, 4, 6, 8, 10].map(sample);
        let p = plan(
            [1, 3, 5, 9, 11].map(count).to_vec(),
            value(500),
            count(8),
            samples.into(),
        )
        .unwrap();
        assert!(p.error_percent.is_some());
        let winner = p.selected.unwrap();
        let legal: Vec<_> = p.candidates.iter().map(|f| f.count.get()).collect();
        assert_eq!(legal, [3, 5]);
        assert!(!winner.measured);
        assert_eq!(winner.count, count(5));
        assert_eq!(winner.bytes, 500);
        assert!((winner.rate - 40e9 / winner.nanos as f64).abs() < 1e-6);
    }

    #[test]
    fn insufficient_data_or_memory_never_produce_a_recommendation() {
        let result = plan(
            vec![count(2), count(4)],
            value(100),
            count(1),
            vec![sample(2)],
        )
        .unwrap();
        assert!(result.selected.is_none());
        assert!(plan(vec![count(2)], value(1000), count(1), vec![]).is_err());
    }

    #[test]
    fn drift_requires_repeated_one_sided_disagreement() {
        assert!(validate(value(100), vec![value(200); 4]).is_none());
        assert!(
            !validate(value(100), [200, 100, 95, 100, 102].map(value).into())
                .unwrap()
                .warn
        );
        assert!(
            validate(value(100), [70, 70, 71, 69, 100].map(value).into())
                .unwrap()
                .warn
        );
    }
}
