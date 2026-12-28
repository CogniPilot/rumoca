//! Class-keyed OMC reference settings. The timed run and the comparison
//! run have distinct identities. Only the latter can be replaced here.

use super::reference_rerun::{
    self, CompilerWorkaround, Control, Initialization, Integration, Jacobian, Purpose,
    ReferenceTrace, Request,
};
use super::{
    Args, MslPaths, SimModelResult, resolve_declared_omc_trace_path, resolve_optional_path,
};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

mod invalid_output;
mod negative_axis;
mod recompilation;
mod timeout;
use invalid_output::Defect;
pub(super) use negative_axis::AxisEvidence;
use negative_axis::Components;
pub(super) use timeout::TimeoutExperiment;
#[cfg(test)]
mod tests;

const POLICY_FILE: &str =
    "crates/rumoca-test-msl/tests/msl_tests/msl_omc_reference_tolerances.json";

#[derive(Debug, Default, Clone, clap::Args)]
pub(super) struct Options {
    /// Override the tracked OMC comparison tolerance policy with a local JSON file.
    #[arg(long, value_name = "JSON")]
    pub(super) reference_tolerances_file: Option<PathBuf>,
    /// Check OMC self-convergence and prepare local upstream issue drafts.
    /// Defaults to the override list and a separate reference-audit directory.
    #[arg(long)]
    pub(super) audit_reference_tolerances: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum Investigation {
    MslExperiment,
    Openmodelica,
    Unresolved,
}

#[derive(Debug, Clone, PartialEq, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub(super) struct Target {
    pub(super) model_name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) tolerance: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) jacobian: Option<Jacobian>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) integration: Option<Integration>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) integration_after_timeout: Option<Integration>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) initialization: Option<Initialization>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) compiler_workaround: Option<CompilerWorkaround>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) legacy_instantiation_for: Option<Defect>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(super) negative_axis: Option<Components>,
    pub(super) channel: String,
    pub(super) investigation: Investigation,
    pub(super) reason: String,
}

pub(super) fn qualified_class(model: &str) -> Result<(&str, &str)> {
    rumoca_core::split_first_top_level(model)
        .filter(|_| rumoca_core::is_plain_class_path(model))
        .with_context(|| format!("expected a qualified MSL class name: {model:?}"))
}

impl Target {
    fn validate(&self) -> Result<()> {
        let model = &self.model_name;
        qualified_class(model)?;
        ensure!(
            self.tolerance
                .is_none_or(|tol| tol.is_finite() && tol > 0.0)
                && (self.tolerance.is_some() || self.control().is_some()),
            "{model}: expected a finite positive reference tolerance"
        );
        ensure!(
            self.control().is_none() || self.investigation == Investigation::Openmodelica,
            "{model}: solver and compiler settings require an OpenModelica investigation"
        );
        let controls = [
            self.jacobian.is_some(),
            self.integration.is_some(),
            self.integration_after_timeout.is_some(),
            self.initialization.is_some(),
            self.compiler_workaround.is_some(),
        ];
        if self.integration_after_timeout.is_some() {
            ensure!(
                self.negative_axis.is_none() && self.legacy_instantiation_for.is_none(),
                "{model}: a timeout has no completed trajectory to diagnose"
            );
        }
        if let Some(defect) = self.legacy_instantiation_for {
            ensure!(
                self.negative_axis.is_none()
                    && self.compiler_workaround.is_none()
                    && self.initialization.is_none()
                    && self.jacobian.is_none()
                    && defect.admits(self.integration, self.tolerance),
                "{model}: incompatible settings for an invalid OMC trajectory"
            );
        }
        if let Some(axis) = &self.negative_axis {
            axis.validate(&self.channel)?;
            ensure!(
                self.initialization.is_none()
                    && self.compiler_workaround.is_none()
                    && self.jacobian.is_none()
                    && (self.integration.is_none() || self.tolerance.is_some()),
                "{model}: a negative-axis investigation only admits an integration control with a tolerance"
            );
        }
        ensure!(
            controls.into_iter().filter(|enabled| *enabled).count() <= 1,
            "{model}: change only one OMC solver setting per investigation"
        );
        ensure!(
            !self.replaces_failure()
                || self.tolerance.is_none()
                || self.control().is_some_and(Control::requires_confirmation),
            "{model}: refining a failed experiment requires an independent confirmation"
        );
        ensure!(
            !self.channel.trim().is_empty() && !self.reason.trim().is_empty(),
            "{model}: reference tolerance needs a channel and a reason"
        );
        Ok(())
    }

    fn control(&self) -> Option<Control> {
        if self.legacy_instantiation_for.is_some() {
            return Some(Control::InvalidOutput(self.integration));
        }
        if self.negative_axis.is_some() {
            return Some(Control::NegativeAxis(self.integration));
        }
        self.compiler_workaround
            .map(Control::Compiler)
            .or_else(|| self.initialization.map(Control::Initialization))
            .or_else(|| self.jacobian.map(Control::Jacobian))
            .or_else(|| self.integration.map(Control::Integration))
            .or_else(|| self.integration_after_timeout.map(Control::AfterTimeout))
    }

    pub(super) fn solver_description(&self) -> Option<String> {
        self.control()?.solver_description()
    }

    fn applies_to(&self, result: &SimModelResult) -> bool {
        if self.integration_after_timeout.is_some() {
            return result.has_timeout_experiment(&self.model_name);
        }
        if let Some(Initialization::ActualFirst) = self.initialization {
            return result.status == "error"
                && result
                    .omc_diagnostics
                    .as_deref()
                    .is_some_and(super::diagnostics::rejected_homotopy_trials);
        }
        self.compiler_workaround.map_or_else(
            || result.status == "success",
            |workaround| workaround.implicated(result),
        )
    }

    fn replaces_failure(&self) -> bool {
        self.compiler_workaround.is_some() || self.initialization.is_some()
    }

    fn verifies_trajectory(&self) -> bool {
        self.recompilation().is_some() || self.control().is_some_and(Control::requires_confirmation)
    }

    fn requested_tolerance(&self, result: &SimModelResult) -> Option<f64> {
        if self.verifies_trajectory() {
            let original = result.reference_settings()?.tolerance?;
            Some(self.tolerance.map_or(original, |t| t.min(original)))
        } else if self.replaces_failure() {
            result.omc_settings.as_ref()?.tolerance
        } else {
            self.tolerance
        }
    }

    pub(super) fn comparison_request(&self, result: &SimModelResult) -> Option<Request> {
        let settings = result.reference_settings()?;
        let tolerance = self.requested_tolerance(result)?;
        if tolerance == settings.tolerance? {
            Request::original_tolerance(settings, self.control()?)
        } else {
            Request::tighter(settings, tolerance, self.control())
        }
    }
}

#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct PolicyFile {
    schema: String,
    overrides: Vec<Target>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub(super) struct ComparisonReference {
    pub(super) target: Target,
    pub(super) outcome: ReferenceTrace,
}

fn parse(text: &str) -> Result<BTreeMap<String, Target>> {
    let policy: PolicyFile = serde_json::from_str(text)?;
    ensure!(
        policy.schema == "msl_omc_reference_tolerances_v1",
        "unknown reference tolerance schema"
    );
    let mut targets = BTreeMap::new();
    for target in policy.overrides {
        let model = target.model_name.clone();
        target.validate()?;
        ensure!(
            targets.insert(model.clone(), target).is_none(),
            "{model}: duplicate reference tolerance"
        );
    }
    Ok(targets)
}

pub(super) struct Policy {
    file: PathBuf,
    targets: BTreeMap<String, Target>,
}

pub(super) fn load(options: &Options, root: &Path) -> Result<Policy> {
    let file = resolve_optional_path(
        root,
        options
            .reference_tolerances_file
            .clone()
            .unwrap_or_else(|| POLICY_FILE.into()),
    );
    std::fs::read_to_string(&file)
        .map_err(anyhow::Error::from)
        .and_then(|text| parse(&text))
        .with_context(|| format!("invalid OMC reference policy '{}'", file.display()))
        .map(|targets| Policy { file, targets })
}

impl SimModelResult {
    pub(super) fn comparison_tolerance(&self) -> Option<f64> {
        self.comparison_reference
            .as_ref()
            .and_then(|r| r.target.requested_tolerance(self))
            .or_else(|| self.omc_settings.as_ref()?.tolerance)
    }

    pub(super) fn rerun_control(&self) -> Option<Control> {
        self.comparison_reference.as_ref()?.target.control()
    }

    pub(super) fn check_comparison_source(&self, model: &str) -> Result<(), String> {
        let eligible = if let Some(reference) = &self.comparison_reference {
            if self
                .rerun_control()
                .is_some_and(Control::requires_clean_start)
                && let ReferenceTrace::Trace { diagnostics, .. } = &reference.outcome
            {
                super::simulation_result::verify_actual_initialization(diagnostics.as_deref())?;
            }
            // A stored comparison can be loaded independently of the policy file.
            reference
                .target
                .validate()
                .map_err(|error| error.to_string())?;
            reference.target.model_name == model && reference.target.applies_to(self)
        } else {
            self.status == "success"
        };
        if !eligible {
            return Err(format!(
                "OMC attempt status `{}` is not successful; stale trace artifacts are ineligible",
                self.status
            ));
        }
        Ok(())
    }

    /// A generic solver footer can be resolved only by recognizing the
    /// full failure log and verifying a clean independent run. Any other
    /// assertion or missing evidence keeps the original failure visible.
    pub(super) fn reference_assertions(&self, paths: &MslPaths, model: &str) -> Vec<String> {
        let Some(error) = self.error.as_deref() else {
            return Vec::new();
        };
        if self
            .rerun_control()
            .is_some_and(Control::requires_clean_start)
            && self.comparison_path(paths, model).is_ok()
            && (!self.requires_confirmation()
                || super::tight_reference::declared_tight_trace(paths, self).is_ok())
        {
            return Vec::new();
        }
        super::omc_assertion_failure_lines(error)
    }

    fn timed_path(&self, paths: &MslPaths, model: &str) -> Result<PathBuf, String> {
        let normal = resolve_declared_omc_trace_path(paths, model, self)
            .ok_or("successful OMC attempt did not declare a trace file")?;
        normal
            .is_file()
            .then_some(normal)
            .ok_or_else(|| "declared OMC trace file does not exist".into())
    }

    pub(super) fn comparison_path(&self, paths: &MslPaths, model: &str) -> Result<PathBuf, String> {
        self.check_comparison_source(model)?;
        let normal = (self.status == "success")
            .then(|| self.timed_path(paths, model))
            .transpose()?;
        if let Some(reference) = &self.comparison_reference
            && let Some(tolerance) = reference.target.requested_tolerance(self)
        {
            return reference
                .outcome
                .profile_path(
                    paths,
                    Purpose::Comparison,
                    model,
                    tolerance,
                    reference.target.control(),
                )
                .map_err(|why| format!("OMC comparison reference unavailable: {why}"));
        }
        if self
            .comparison_reference
            .as_ref()
            .is_some_and(|r| !matches!(r.outcome, ReferenceTrace::Timed))
        {
            return Err("selected comparison rerun lacks a verified tolerance".into());
        }
        normal.ok_or_else(|| "failed timed attempt is ineligible for comparison".into())
    }

    pub(super) fn comparison_diagnostics(&self) -> Option<&str> {
        match &self.comparison_reference {
            None => self.omc_diagnostics.as_deref(),
            Some(reference) => match &reference.outcome {
                ReferenceTrace::Timed => self.omc_diagnostics.as_deref(),
                ReferenceTrace::Trace { diagnostics, .. } => diagnostics.as_deref(),
                ReferenceTrace::Unavailable { .. } => None,
            },
        }
    }

    fn replace_reference(&mut self, reference: Option<ComparisonReference>) {
        if self.comparison_reference.is_some() || reference.is_some() {
            // An excursion must be checked against the selected trace.
            self.tight_reference = None;
        }
        self.comparison_reference = reference;
    }

    fn plan_reference(
        &mut self,
        paths: &MslPaths,
        target: Option<&Target>,
        current: &serde_json::Value,
    ) -> Option<Request> {
        let Some(target) = target.filter(|t| t.applies_to(self)) else {
            self.replace_reference(None);
            return None;
        };
        let channels = if let Some(check) = target.recompilation() {
            match check.timed_channels(paths, self, target) {
                Ok(Some(channels)) => channels,
                Ok(None) => {
                    self.replace_reference(None);
                    return None;
                }
                Err(error) => {
                    self.replace_reference(Some(ComparisonReference {
                        target: target.clone(),
                        outcome: ReferenceTrace::Unavailable {
                            reason: format!("cannot verify the original OMC trace: {error:#}"),
                            attempted_in: current.clone(),
                        },
                    }));
                    return None;
                }
            }
        } else {
            Vec::new()
        };
        if target.requested_tolerance(self).is_none()
            && !target.replaces_failure()
            && target.recompilation().is_none()
        {
            if !self.comparison_reference.as_ref().is_some_and(|prior| {
                prior.target == *target && matches!(prior.outcome, ReferenceTrace::Timed)
            }) {
                self.replace_reference(Some(ComparisonReference {
                    target: target.clone(),
                    outcome: ReferenceTrace::Timed,
                }));
            }
            return None;
        };
        if !target.verifies_trajectory()
            && let Some(tolerance) = target.tolerance
            && self
                .omc_settings
                .as_ref()
                .and_then(|s| s.tolerance)
                .is_some_and(|t| t > 0.0 && t <= tolerance)
        {
            // A new tool or library may already supply a stricter experiment.
            self.replace_reference(None);
            return None;
        }
        if let Some(prior) = &self.comparison_reference
            && prior.target == *target
            && (prior.outcome.attempted(current)
                || self.comparison_path(paths, &target.model_name).is_ok())
        {
            return None;
        }
        let request = target
            .comparison_request(self)
            .map(|r| r.with_channels(channels));
        self.replace_reference(Some(ComparisonReference {
            target: target.clone(),
            outcome: ReferenceTrace::Unavailable {
                reason: if request.is_some() {
                    "no reply to the requested reference rerun"
                } else {
                    "OMC did not report compatible experiment and solver settings"
                }
                .into(),
                attempted_in: current.clone(),
            },
        }));
        request
    }
}

impl Policy {
    pub(super) fn select(&self, args: &Args, paths: &MslPaths) -> Result<super::ModelSelection> {
        if args.reference_policy.audit_reference_tolerances
            && args.target_models_file.is_none()
            && args.balance_results_file.is_none()
        {
            ensure!(
                !self.targets.is_empty(),
                "no tolerance overrides to audit, supply --target-models-file"
            );
            return Ok(super::ModelSelection {
                names: self.targets.keys().cloned().collect(),
                source_file: self.file.clone(),
                rule: "OMC reference tolerance audit".into(),
                selection_seconds: 0.0,
            });
        }
        super::select_models(args, paths)
    }

    /// Keep reruns out of both the measured run and calibration. A confirmation
    /// always uses the selected reference as the baseline for its tolerance.
    pub(super) fn prepare(
        &self,
        args: &Args,
        workers: usize,
        paths: &MslPaths,
        version: &str,
        results: &mut BTreeMap<String, SimModelResult>,
        exclusions: &BTreeMap<String, String>,
    ) -> Result<()> {
        self.apply(args, workers, paths, results)?;
        super::tight_reference::simulate_tight_references(
            args, workers, paths, results, exclusions,
        )?;
        if args.reference_policy.audit_reference_tolerances {
            super::reference_audit::write(args, paths, version, results, &self.targets)?;
        }
        Ok(())
    }

    fn apply(
        &self,
        args: &Args,
        workers: usize,
        paths: &MslPaths,
        results: &mut BTreeMap<String, SimModelResult>,
    ) -> Result<()> {
        let run = super::output::run_provenance();
        timeout::resolve(args, workers, paths, &self.targets, results)?;
        let requests = results
            .iter_mut()
            .filter_map(|(model, result)| {
                let request = result.plan_reference(paths, self.targets.get(model), &run)?;
                Some((model.clone(), request))
            })
            .collect();
        for (model, outcome) in
            reference_rerun::simulate(args, workers, paths, Purpose::Comparison, requests)?
        {
            let reference = results
                .get_mut(&model)
                .and_then(|result| result.comparison_reference.as_mut())
                .context("OMC rerun without a selected comparison reference")?;
            reference.outcome = outcome;
        }
        Ok(())
    }
}
