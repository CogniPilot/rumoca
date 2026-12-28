//! Select an independent OMC compilation from the timed OMC evidence.
//! The comparison checks both sets of signals again on every cache hit.

use super::super::trace_store::{self, TraceStore};
use super::{Components, Defect, MslPaths, SimModelResult, Target};
use anyhow::{Context, Result, anyhow, ensure};
use std::collections::BTreeSet;

pub(super) enum Recompilation<'a> {
    Axis(&'a Components),
    InvalidOutput(Defect),
}

impl Target {
    pub(super) fn recompilation(&self) -> Option<Recompilation<'_>> {
        self.negative_axis
            .as_ref()
            .map(Recompilation::Axis)
            .or_else(|| {
                self.legacy_instantiation_for
                    .map(Recompilation::InvalidOutput)
            })
    }
}

impl Recompilation<'_> {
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
        let implicated = match self {
            Self::Axis(axis) => axis.implicated(&timed, target)?,
            Self::InvalidOutput(defect) => defect.implicated(result, &timed, target)?,
        };
        Ok(implicated.then_some(timed.names))
    }

    fn verify_coverage(
        &self,
        paths: &MslPaths,
        result: &SimModelResult,
        target: &Target,
        candidate: &[String],
        selected: &TraceStore,
    ) -> Result<()> {
        let names = self
            .timed_channels(paths, result, target)?
            .context("original OMC trace no longer exhibits the specified defect")?;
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
        Ok(())
    }
}

impl SimModelResult {
    pub(in super::super) fn requires_confirmation(&self) -> bool {
        self.comparison_reference.as_ref().is_some_and(|r| {
            r.target.legacy_instantiation_for.is_some()
                || r.target.integration_after_timeout.is_some()
        })
    }

    fn verify_trajectory(&self, trace: &TraceStore, target: &Target) -> Result<()> {
        if let Some(axis) = &target.negative_axis {
            return axis.verify(trace, target);
        }
        let settings = self.reference_settings().context("missing OMC settings")?;
        ensure!(
            trace.model_name.as_ref() == Some(&target.model_name)
                && trace.names.contains(&target.channel),
            "OMC trajectory does not retain the requested channel and model"
        );
        trace.check_finite_grid(settings)
    }

    pub(in super::super) fn verify_recompilation(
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
        if let Some(check) = target.recompilation() {
            check.verify_coverage(paths, self, target, candidate, selected)?;
        } else if target.integration_after_timeout.is_none() {
            return Ok(());
        }
        self.verify_trajectory(selected, target)?;
        ensure!(
            tight.is_some() || !self.requires_confirmation(),
            "missing independent OMC confirmation of a repaired trajectory"
        );
        if let Some(tight) = tight {
            ensure!(
                tight.names == selected.names,
                "OMC confirmation changed signal inventory"
            );
            self.verify_trajectory(tight, target)?;
        }
        Ok(())
    }
}
