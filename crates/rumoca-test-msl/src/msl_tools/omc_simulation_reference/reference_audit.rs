//! Reproducible upstream triage. The observation that a tolerance came
//! from MSL and the assessment of where a fix belongs are independent.

mod convergence;
mod output_grid;
mod report;
mod source;
#[cfg(test)]
mod tests;

use super::omc_session::{OmcSimSettings, OutputFormat, simulation_options};
use super::reference_rerun::{Purpose, ReferenceTrace, Request};
use super::tolerance_policy::{AxisEvidence, Investigation, Target};
use super::{Args, MSL_VERSION, MslPaths, SimModelResult, msl_load_lines, write_pretty_json};
use anyhow::{Context, Result};
use convergence::Evidence;
use serde::Serialize;
use source::Origin;
use std::collections::BTreeMap;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
enum Destination {
    MslExperiment,
    OmcInternalError,
    OmcInvestigation,
    OmcOutputGrid,
    Unresolved,
}

/// A timer, a missing annotation, or a solver-sensitive channel alone
/// cannot establish a compiler defect.
fn destination(
    target: Option<&Target>,
    origin: &Origin,
    result: &SimModelResult,
    evidence: Option<&Evidence>,
) -> Destination {
    if result.status == "error"
        && result.omc_diagnostics.as_deref().is_some_and(|message| {
            message
                .lines()
                .any(|line| line.trim_start().starts_with("Error: Internal error"))
        })
    {
        return Destination::OmcInternalError;
    }
    if result.rerun_control().is_some() {
        // Varying a solver control confounds an experiment-only study.
        return Destination::OmcInvestigation;
    }
    let Some(evidence) = evidence.filter(|e| e.change_decreased()) else {
        return Destination::Unresolved;
    };
    match (target.map(|t| t.investigation), origin) {
        (Some(Investigation::MslExperiment), Origin::MslAnnotation { tolerance, .. })
            if *tolerance == evidence.tolerances[0] =>
        {
            Destination::MslExperiment
        }
        (Some(Investigation::Openmodelica), _) => Destination::OmcInvestigation,
        _ => Destination::Unresolved,
    }
}

#[derive(Serialize)]
struct Case<'a> {
    model_name: &'a str,
    destination: Destination,
    origin: Origin,
    target: Option<&'a Target>,
    timed_settings: Option<&'a OmcSimSettings>,
    timed_status: &'a str,
    diagnostics: Option<&'a str>,
    confirmation: Option<&'a ReferenceTrace>,
    commands: Vec<String>,
    evidence: Option<Evidence>,
    #[serde(skip_serializing_if = "Option::is_none")]
    negative_axis: Option<AxisEvidence>,
    #[serde(skip_serializing_if = "Option::is_none")]
    output_grid: Option<output_grid::GridFailure>,
    incomplete: Option<String>,
}

fn commands(args: &Args, model: &str, result: &SimModelResult) -> Vec<String> {
    let options = simulation_options(args.stop_time, args.use_experiment_stop_time);
    let mut lines = vec![OutputFormat::Csv.expression(model, &options, model)];
    let (Some(selected), Some(settings)) =
        (&result.comparison_reference, result.reference_settings())
    else {
        return lines;
    };
    if selected.target.integration_after_timeout.is_some() {
        lines.push(format!("getSimulationOptions({model})"));
    }
    if let Some(command) = result
        .rerun_control()
        .and_then(|setting| setting.compiler_command())
    {
        lines.push(command.to_owned());
    }
    let mut controls = Vec::new();
    // Keep a same-tolerance control on the second compiler as well.
    // The timed run alone cannot distinguish the effects of its compiler
    // from those of a different solver and tighter tolerance.
    if result.requires_confirmation()
        && selected.target.tolerance.is_some()
        && let Some(control) = result.rerun_control()
        && let Some(base) = Request::original_tolerance(settings, control)
    {
        let prefix = format!("{model}_original_tolerance");
        controls.push(
            base.output_format()
                .expression(model, base.options(), &prefix),
        );
        if let Some(default) = base.with_original_solver(settings) {
            controls.push(default.output_format().expression(
                model,
                default.options(),
                &format!("{prefix}_default"),
            ));
        }
    }
    for (purpose, request) in [
        (
            Purpose::Comparison,
            selected.target.comparison_request(result),
        ),
        (
            Purpose::Tight,
            super::tight_reference::tight_request(result),
        ),
    ] {
        let Some(request) = request else { continue };
        let prefix = purpose.prefix(model);
        lines.push(
            request
                .output_format()
                .expression(model, request.options(), &prefix),
        );
        if let Some(control) = request.with_original_solver(settings) {
            controls.push(control.output_format().expression(
                model,
                control.options(),
                &format!("{prefix}_default"),
            ));
        }
    }
    // A control may stall on the affected OMC version. Emit it after the
    // successful alternative so a reproducer can retain both traces.
    lines.extend(controls);
    lines
}

fn investigate<'a>(
    args: &Args,
    paths: &MslPaths,
    model: &'a str,
    result: &'a SimModelResult,
    target: Option<&'a Target>,
) -> Case<'a> {
    let origin = Origin::inspect(paths, model);
    let study = target
        .filter(|t| {
            result.status == "success"
                && t.tolerance.is_some()
                && t.legacy_instantiation_for.is_none()
        })
        .map(|target| convergence::check(paths, result, target))
        .transpose();
    let (evidence, mut incomplete, output_grid) = match study {
        Ok(data) => (data, None, None),
        Err(reason) => (
            None,
            Some(format!("{reason:#}")),
            reason.downcast::<output_grid::GridFailure>().ok(),
        ),
    };
    let angle = result.comparison_reference.as_ref().and_then(|reference| {
        let target = &reference.target;
        Some(
            target
                .negative_axis
                .as_ref()?
                .evidence(paths, result, target),
        )
    });
    let negative_axis = match angle.transpose() {
        Ok(evidence) => evidence,
        Err(error) => {
            incomplete = Some(format!(
                "Could not verify the negative real axis. {error:#}"
            ));
            None
        }
    };
    let destination = if output_grid.is_some() {
        Destination::OmcOutputGrid
    } else {
        destination(target, &origin, result, evidence.as_ref())
    };
    Case {
        model_name: model,
        negative_axis,
        output_grid,
        destination,
        origin,
        target,
        timed_settings: result.omc_settings.as_ref(),
        timed_status: &result.status,
        diagnostics: (result.status != "success" || result.requires_confirmation())
            .then(|| {
                result
                    .omc_diagnostics
                    .as_deref()
                    .or(result.error.as_deref())
            })
            .flatten(),
        confirmation: result.tight_reference.as_ref(),
        commands: commands(args, model, result),
        evidence,
        incomplete,
    }
}

#[derive(Serialize)]
struct Audit<'a> {
    msl_version: &'static str,
    omc_version: &'a str,
    library_loads: Vec<String>,
    cases: Vec<Case<'a>>,
}

pub(super) fn write(
    args: &Args,
    paths: &MslPaths,
    omc_version: &str,
    results: &BTreeMap<String, SimModelResult>,
    policy: &BTreeMap<String, Target>,
) -> Result<()> {
    let cases = results
        .iter()
        .filter_map(|(model, result)| {
            let target = policy.get(model);
            (target.is_some() || matches!(result.status.as_str(), "error" | "timeout"))
                .then(|| investigate(args, paths, model, result, target))
        })
        .collect();
    // Use paths relative to the shared MSL / ModelicaServices cache. The
    // draft must be runnable on a second checkout without local usernames.
    let cache = paths.msl_dir.parent().context("MSL cache root")?;
    let prefix = format!("{}/", cache.display());
    let library_loads = msl_load_lines(paths)?
        .into_iter()
        .map(|line| line.replace(&prefix, ""))
        .collect();
    let audit = Audit {
        msl_version: MSL_VERSION,
        omc_version,
        library_loads,
        cases,
    };
    let dir = paths.results_dir.join("omc_reference_audit");
    std::fs::create_dir_all(&dir)?;
    write_pretty_json(&dir.join("audit.json"), &audit)?;
    report::write(&dir, &audit)?;
    println!(
        "OMC reference audit: {} case(s) in {}",
        audit.cases.len(),
        dir.display()
    );
    Ok(())
}
