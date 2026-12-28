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

    fn verify(&self, result: &SimModelResult, trace: &TraceStore, target: &Target) -> Result<()> {
        match self {
            Self::Axis(axis) => axis.verify(trace, target),
            Self::InvalidOutput(_) => {
                let settings = result
                    .omc_settings
                    .as_ref()
                    .context("missing OMC settings")?;
                ensure!(
                    trace.model_name.as_ref() == Some(&target.model_name)
                        && trace.names.contains(&target.channel),
                    "OMC trajectory does not retain the requested channel and model"
                );
                trace.check_finite_grid(settings)
            }
        }
    }
}

impl SimModelResult {
    pub(in super::super) fn requires_confirmation(&self) -> bool {
        self.comparison_reference
            .as_ref()
            .is_some_and(|r| r.target.legacy_instantiation_for.is_some())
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
        let Some(check) = target.recompilation() else {
            return Ok(());
        };
        let names = check
            .timed_channels(paths, self, target)?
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
        check.verify(self, selected, target)?;
        ensure!(
            tight.is_some() || !self.requires_confirmation(),
            "missing independent OMC confirmation of a repaired trajectory"
        );
        if let Some(tight) = tight {
            ensure!(
                tight.names == selected.names,
                "OMC confirmation changed signal inventory"
            );
            check.verify(self, tight, target)?;
        }
        Ok(())
    }
}
