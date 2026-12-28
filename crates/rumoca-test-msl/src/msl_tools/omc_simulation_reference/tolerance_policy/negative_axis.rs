//! Evidence for the OMC simplification of atan2(0, x) to zero. The
//! investigation names all three OMC signals. No candidate output enters
//! the decision to request a second compilation.

use super::super::trace_store::{self, TraceStore};
use super::{MslPaths, SimModelResult, Target};
use anyhow::{Context, Result, anyhow, ensure};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub(in super::super) struct Components {
    real: String,
    imaginary: String,
}

#[derive(Default, Serialize)]
pub(in super::super) struct AxisSamples {
    pub negative: usize,
    pub zero_angle: usize,
    pub branch_angle: usize,
}

#[derive(Serialize)]
pub(in super::super) struct AxisEvidence {
    pub timed: AxisSamples,
    pub selected: AxisSamples,
    pub confirmation: AxisSamples,
    pub timed_only: Vec<String>,
    pub selected_only: Vec<String>,
}

impl Components {
    pub(super) fn validate(&self, angle: &str) -> Result<()> {
        ensure!(
            !self.real.trim().is_empty()
                && !self.imaginary.trim().is_empty()
                && self.real != self.imaginary
                && self.real != angle
                && self.imaginary != angle,
            "a negative-axis investigation requires three distinct OMC channels"
        );
        Ok(())
    }

    fn inspect(&self, trace: &TraceStore, target: &Target) -> Result<AxisSamples> {
        ensure!(
            trace.model_name.as_ref() == Some(&target.model_name),
            "OMC angle evidence belongs to another model"
        );
        let signals = trace.project(&[
            self.real.clone(),
            self.imaginary.clone(),
            target.channel.clone(),
        ])?;
        let mut counts = AxisSamples::default();
        for row in 0..signals.times.len() {
            let sample = |index: usize| {
                signals.data[index]
                    .get(row)
                    .copied()
                    .flatten()
                    .filter(|v| v.is_finite())
                    .context("missing OMC phase or component")
            };
            let (x, y, angle) = (sample(0)?, sample(1)?, sample(2)?);
            if x < 0.0 && y == 0.0 {
                counts.negative += 1;
                counts.zero_angle += usize::from(angle == 0.0);
                counts.branch_angle += usize::from(angle.abs() == std::f64::consts::PI);
            }
        }
        Ok(counts)
    }

    pub(super) fn timed_channels(
        &self,
        paths: &MslPaths,
        result: &SimModelResult,
        target: &Target,
    ) -> Result<Option<Vec<String>>> {
        let path = result
            .timed_path(paths, &target.model_name)
            .map_err(|why| anyhow!(why))?;
        let timed = TraceStore::from_trace_json(&path, &trace_store::spill_dir(paths))?;
        let counts = self.inspect(&timed, target)?;
        Ok((counts.negative > 0 && counts.zero_angle == counts.negative).then_some(timed.names))
    }

    fn verify(&self, trace: &TraceStore, target: &Target) -> Result<()> {
        let counts = self.inspect(trace, target)?;
        ensure!(
            counts.negative > 0 && counts.branch_angle == counts.negative,
            "OMC recompile failed to confirm ±pi on the negative real axis"
        );
        Ok(())
    }

    pub(in super::super) fn evidence(
        &self,
        paths: &MslPaths,
        result: &SimModelResult,
        target: &Target,
    ) -> Result<AxisEvidence> {
        let observe = |path: Result<std::path::PathBuf, String>| -> Result<_> {
            let path = path.map_err(|why| anyhow!(why))?;
            let trace = TraceStore::from_trace_json(&path, &trace_store::spill_dir(paths))?;
            Ok((
                self.inspect(&trace, target)?,
                trace.names.into_iter().collect::<BTreeSet<_>>(),
            ))
        };
        let name = &target.model_name;
        let (timed, before) = observe(result.timed_path(paths, name))?;
        let (selected, after) = observe(result.comparison_path(paths, name))?;
        let (confirmation, _) = observe(super::super::tight_reference::declared_tight_trace(
            paths, result,
        ))?;
        Ok(AxisEvidence {
            timed,
            selected,
            confirmation,
            timed_only: before.difference(&after).cloned().collect(),
            selected_only: after.difference(&before).cloned().collect(),
        })
    }
}

impl SimModelResult {
    /// Recheck the original and the independent evidence on cache replay too.
    pub(in super::super) fn verify_angle_reference(
        &self,
        paths: &MslPaths,
        candidate: &[String],
        selected: &TraceStore,
        tight: Option<&TraceStore>,
    ) -> Result<()> {
        let Some(reference) = &self.comparison_reference else {
            return Ok(());
        };
        let target = &reference.target;
        let Some(axis) = &target.negative_axis else {
            return Ok(());
        };
        let names = axis
            .timed_channels(paths, self, target)?
            .context("original OMC trace has no negative-axis defect")?;
        // Compiler-generated derivatives can differ across OMC builds. The
        // exact comparison set must remain unchanged in both directions.
        let before: BTreeSet<_> = names.iter().collect();
        let after: BTreeSet<_> = selected.names.iter().collect();
        for name in candidate {
            ensure!(
                before.contains(name) == after.contains(name),
                "OMC recompile changed coverage for `{name}`"
            );
        }
        axis.verify(selected, target)?;
        if let Some(tight) = tight {
            ensure!(
                tight.names == selected.names,
                "OMC confirmation changed signal inventory"
            );
            axis.verify(tight, target)?;
        }
        Ok(())
    }
}
