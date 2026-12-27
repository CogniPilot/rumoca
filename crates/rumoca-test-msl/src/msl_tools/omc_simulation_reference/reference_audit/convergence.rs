//! OMC self-convergence on one observable at the requested output times.
//! No interpolation or choice of event side, and no Rumoca data.

use super::super::omc_session::OmcSimSettings;
use super::super::tight_reference::tight_tolerance;
use super::super::trace_store::{self, TraceStore};
use super::{MslPaths, SimModelResult, Target};
use anyhow::{Context, Result, anyhow, ensure};
use rumoca_sim::sim_trace_compare::SimTrace;
use rumoca_solver::timeline::sample_time_match_with_tol;
use serde::Serialize;
use std::path::Path;

#[derive(Debug, Serialize)]
pub(super) struct Peak {
    pub time: f64,
    pub values: [f64; 3],
    pub absolute_change: f64,
}

#[derive(Debug, Serialize)]
pub(super) struct Evidence {
    pub samples: usize,
    pub ambiguous: usize,
    pub tolerances: [f64; 3],
    pub initial: Peak,
    pub confirmation: Peak,
}

impl Evidence {
    pub(super) fn change_decreased(&self) -> bool {
        self.confirmation.absolute_change < self.initial.absolute_change
    }
}

fn read(paths: &MslPaths, file: &Path, target: &Target) -> Result<SimTrace> {
    let trace = TraceStore::from_trace_json(file, &trace_store::spill_dir(paths))?;
    ensure!(
        trace.model_name.as_deref() == Some(&target.model_name),
        "wrong model in {}",
        file.display()
    );
    trace.project(std::slice::from_ref(&target.channel))
}

/// A duplicate coordinate often represents an event. Record the omission
/// rather than comparing different sides of a discontinuity.
fn sample(trace: &SimTrace, time: f64) -> Result<Option<f64>> {
    let first = trace
        .times
        .partition_point(|t| *t < time && !sample_time_match_with_tol(*t, time));
    let Some(&t) = trace.times.get(first) else {
        anyhow::bail!("no output at {time}");
    };
    ensure!(sample_time_match_with_tol(t, time), "no output at {time}");
    if trace
        .times
        .get(first + 1)
        .is_some_and(|next| sample_time_match_with_tol(*next, time))
    {
        return Ok(None);
    }
    let v = trace.data[0][first]
        .filter(|value| value.is_finite())
        .with_context(|| format!("no finite value at {time}"))?;
    Ok(Some(v))
}

fn peak(current: &mut Option<Peak>, time: f64, values: [f64; 3], i: usize) -> Result<()> {
    let absolute_change = (values[i] - values[i + 1]).abs();
    ensure!(
        absolute_change.is_finite(),
        "non-finite difference at {time}"
    );
    if current
        .as_ref()
        .is_none_or(|found| absolute_change > found.absolute_change)
    {
        *current = Some(Peak {
            time,
            values,
            absolute_change,
        });
    }
    Ok(())
}

pub(super) fn measure(
    settings: &OmcSimSettings,
    tolerances: [f64; 3],
    traces: [SimTrace; 3],
) -> Result<Evidence> {
    let (start, stop) = settings
        .start_time
        .zip(settings.stop_time)
        .context("missing horizon")?;
    let n = settings
        .number_of_intervals
        .context("missing interval count")?;
    ensure!(
        n > 0 && traces.iter().all(|trace| n < trace.times.len() as u64),
        "incomplete grid"
    );
    let (mut initial, mut confirmation) = (None, None);
    let mut samples = 0;
    let mut ambiguous = 0;
    for i in 0..=n {
        let time = if i == n {
            stop
        } else {
            start + (stop - start) * (i as f64 / n as f64)
        };
        let [a, b, c] = traces.each_ref().map(|trace| sample(trace, time));
        let (Some(a), Some(b), Some(c)) = (a?, b?, c?) else {
            ambiguous += 1;
            continue;
        };
        samples += 1;
        peak(&mut initial, time, [a, b, c], 0)?;
        peak(&mut confirmation, time, [a, b, c], 1)?;
    }
    Ok(Evidence {
        samples,
        ambiguous,
        tolerances,
        initial: initial.context("no unambiguous samples")?,
        confirmation: confirmation.context("no unambiguous samples")?,
    })
}

pub(super) fn check(
    paths: &MslPaths,
    result: &SimModelResult,
    target: &Target,
) -> Result<Evidence> {
    let settings = result
        .omc_settings
        .as_ref()
        .context("missing OMC settings")?;
    let normal = settings.tolerance.context("missing tolerance")?;
    let tolerance = target.tolerance.context("no tolerance override")?;
    ensure!(normal > tolerance, "timed run already meets this tolerance");
    let witness = tight_tolerance(result).context("missing confirmation tolerance")?;
    let normal_file = result.trace_file.as_ref().context("missing timed trace")?;
    let selected = result
        .comparison_path(paths, &target.model_name)
        .map_err(|why| anyhow!(why))?;
    let tight = result
        .tight_reference
        .as_ref()
        .context("missing confirmation trace")?
        .path(paths, witness)
        .map_err(|why| anyhow!(why))?;
    let traces = [
        read(paths, &paths.results_dir.join(normal_file), target)?,
        read(paths, &selected, target)?,
        read(paths, &tight, target)?,
    ];
    measure(settings, [normal, tolerance, witness], traces)
}
