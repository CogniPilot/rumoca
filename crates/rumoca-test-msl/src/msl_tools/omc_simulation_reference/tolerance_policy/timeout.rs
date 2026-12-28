//! A killed simulation supplies neither a trace nor `simulationOptions`.
//! Resolve the experiment separately, only after the timed pool has exited.

use super::super::omc_session::{OmcSession, OmcSimSettings};
use super::super::session_pool::{SessionJob, run_session_pool};
use super::super::session_pool_config;
use super::{Args, MslPaths, SimModelResult, Target};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::time::Duration;

#[derive(Clone, Debug, Deserialize, Serialize)]
struct Reply {
    model: String,
    response: String,
}

/// Retain the exact query result. Replaying a saved reference rechecks the
/// interval count and reconstructs the request without inventing a timed solver.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(try_from = "Reply", into = "Reply")]
pub(in super::super) struct TimeoutExperiment {
    reply: Reply,
    settings: OmcSimSettings,
}

impl From<TimeoutExperiment> for Reply {
    fn from(experiment: TimeoutExperiment) -> Self {
        experiment.reply
    }
}

impl TryFrom<Reply> for TimeoutExperiment {
    type Error = anyhow::Error;

    fn try_from(reply: Reply) -> Result<Self> {
        let fields = reply
            .response
            .trim()
            .strip_prefix('(')
            .and_then(|text| text.strip_suffix(')'))
            .context("expected a getSimulationOptions tuple")?;
        let (start, stop, tolerance, intervals, step): (f64, f64, f64, u64, f64) =
            serde_json::from_str(&format!("[{fields}]"))?;
        let span = stop - start;
        ensure!(
            span.is_finite()
                && span > 0.0
                && tolerance > 0.0
                && intervals > 0
                && step > 0.0
                && (span / intervals as f64).to_bits().abs_diff(step.to_bits()) <= 1,
            "invalid or inconsistent OMC experiment grid"
        );
        let settings = OmcSimSettings {
            start_time: Some(start),
            stop_time: Some(stop),
            number_of_intervals: Some(intervals),
            tolerance: Some(tolerance),
            method: None,
            cflags: Some(String::new()),
            simflags: Some(String::new()),
        };
        Ok(Self { reply, settings })
    }
}

impl SimModelResult {
    fn missing_timed_reply(&self) -> bool {
        self.status == "timeout"
            && self.omc_settings.is_none()
            && self
                .omc_wall_seconds
                .is_some_and(|s| s.is_finite() && s > 0.0)
            && self.trace_file.is_none()
            && self.result_file.is_none()
    }

    pub(super) fn has_timeout_experiment(&self, model: &str) -> bool {
        self.missing_timed_reply()
            && self
                .timeout_experiment
                .as_ref()
                .is_some_and(|e| e.reply.model == model)
    }

    pub(in super::super) fn reference_settings(&self) -> Option<&OmcSimSettings> {
        if self.missing_timed_reply() {
            return Some(&self.timeout_experiment.as_ref()?.settings);
        }
        self.omc_settings.as_ref()
    }
}

struct Query;

impl SessionJob for Query {
    type Outcome = Result<TimeoutExperiment>;

    fn run(&self, session: &mut OmcSession, model: &str) -> (Self::Outcome, bool) {
        let expression = format!("getSimulationOptions({model})");
        match session.eval(&expression, Duration::from_secs(30)) {
            Ok(response) => (
                Reply {
                    model: model.to_owned(),
                    response,
                }
                .try_into(),
                false,
            ),
            Err(error) => (Err(anyhow::anyhow!("{error}")), true),
        }
    }

    fn spawn_failed(&self, error: String) -> Self::Outcome {
        Err(anyhow::anyhow!("{error}"))
    }
}

pub(super) fn resolve(
    args: &Args,
    workers: usize,
    paths: &MslPaths,
    targets: &BTreeMap<String, Target>,
    results: &mut BTreeMap<String, SimModelResult>,
) -> Result<()> {
    let mut models = Vec::new();
    for (model, result) in results.iter_mut() {
        // A horizon supplied on the command line need not be the experiment.
        if !args.use_experiment_stop_time
            || !targets
                .get(model)
                .is_some_and(|t| t.integration_after_timeout.is_some())
            || !result.missing_timed_reply()
        {
            result.timeout_experiment = None;
        } else if !result.has_timeout_experiment(model) {
            models.push(model.clone());
        }
    }
    if models.is_empty() {
        return Ok(());
    }
    let config = session_pool_config(args, workers, paths, models.len())?;
    run_session_pool(&models, &config, &Query, |index, reply| {
        let model = &models[index];
        match reply {
            Ok(experiment) => {
                if let Some(result) = results.get_mut(model) {
                    result.timeout_experiment = Some(experiment);
                }
            }
            Err(error) => eprintln!("Could not resolve {model} after the OMC timeout: {error:#}"),
        }
    });
    Ok(())
}
