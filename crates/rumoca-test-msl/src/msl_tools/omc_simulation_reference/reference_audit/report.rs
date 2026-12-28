use super::{Audit, AxisEvidence, Case, Destination, Evidence, Origin};
use anyhow::Result;
use std::fmt::Write;
use std::path::Path;

fn source(origin: &Origin) -> String {
    match origin {
        Origin::MslAnnotation {
            file,
            line,
            tolerance,
        } => format!("MSL sets `Tolerance={tolerance:e}` at `{file}:{line}`."),
        Origin::NoDirectTolerance { file, line } => format!(
            "The class at `{file}:{line}` leaves `Tolerance` unspecified. Check inherited settings and the tool default."
        ),
        Origin::MslExpression { file, line } => format!(
            "MSL sets a nonliteral `Tolerance` at `{file}:{line}`. Verify its value before attribution."
        ),
        Origin::Unknown { reason } => format!("Could not verify the annotation. {reason}"),
    }
}

fn numbers(out: &mut String, evidence: &Evidence) -> std::fmt::Result {
    let [a, b, c] = evidence.tolerances;
    writeln!(
        out,
        "The pointwise comparison uses {} grid times with one distinct channel value in each run. Repeated values must agree exactly. It omits {} times with differing event values and does not interpolate.\n",
        evidence.samples, evidence.ambiguous
    )?;
    if evidence.ambiguous != 0 {
        writeln!(
            out,
            "Across the full grid, including every event side, the maximum absolute change is at least {:.6e} from original to proposed and at most {:.6e} from proposed to confirmation.\n",
            evidence.all_samples.initial_lower, evidence.all_samples.confirmation_upper
        )?;
    }
    writeln!(
        out,
        "| Largest absolute change | Time (s) | `{a:e}` | `{b:e}` | `{c:e}` | Change |"
    )?;
    writeln!(out, "|---|---:|---:|---:|---:|---:|")?;
    for (label, peak) in [
        ("Original to proposed", &evidence.initial),
        ("Proposed to confirmation", &evidence.confirmation),
    ] {
        let [x, y, z] = peak.values;
        writeln!(
            out,
            "| {label} | {:.12} | {x:.10e} | {y:.10e} | {z:.10e} | {:.6e} |",
            peak.time, peak.absolute_change
        )?;
    }
    writeln!(out)
}

fn output_times(out: &mut String, grid: &super::output_grid::GridFailure) -> std::fmt::Result {
    writeln!(
        out,
        "| Tolerance | Missing outputs | First gap (s) | Last gap (s) |"
    )?;
    writeln!(out, "|---:|---:|---:|---:|")?;
    for (tolerance, missing) in grid.tolerances.into_iter().zip(&grid.gaps) {
        if let (Some(first), Some(last)) = (missing.first, missing.last) {
            writeln!(
                out,
                "| {tolerance:.6e} | {} | {first:.9e} | {last:.9e} |",
                missing.count
            )?;
        } else {
            writeln!(out, "| {tolerance:.6e} | 0 | — | — |")?;
        }
    }
    writeln!(out)?;
    if let Some(pair) = &grid.complete_pair {
        writeln!(
            out,
            "Both refined runs emitted the complete grid. Across {} unambiguous times the maximum absolute change was {:.6e} at {} s ({:.10e} to {:.10e}).\n",
            pair.samples, pair.absolute_change, pair.time, pair.values[0], pair.values[1]
        )?;
    }
    Ok(())
}

fn solver_control(out: &mut String, case: &Case<'_>, method: &str) -> std::fmt::Result {
    use super::ReferenceTrace;
    if case
        .target
        .is_some_and(|target| target.integration_after_timeout.is_some())
    {
        writeln!(
            out,
            "The original simulation timed out. Reproduce it with a time limit, then use a fresh session with the same libraries to query the experiment and run {method}. The comparison and confirmation retain the reported grid. Their timings are excluded from speed comparisons.\n"
        )?;
    } else if case
        .target
        .is_some_and(|target| target.legacy_instantiation_for.is_some())
    {
        writeln!(
            out,
            "The timed run used OMC’s original settings. The independent compilation uses legacy instantiation and {method}. Compare the `_original_tolerance` run with the tighter runs, then check the `_default` controls with DASSL. Run controls separately with a timeout on affected versions.\n"
        )?;
    } else {
        writeln!(
            out,
            "The timed run used OMC’s original settings. Untimed reruns request {method}. Use the timed run as the control at the original tolerance. At tighter tolerances, run the `_default` controls separately with a timeout on affected versions. Changing solver settings prevents drawing an MSL conclusion from this study.\n"
        )?;
    }
    match case.confirmation {
        Some(ReferenceTrace::Trace { tolerance, .. }) => {
            writeln!(
                out,
                "OMC returned the independent confirmation at `tolerance={tolerance:e}`.\n"
            )
        }
        Some(ReferenceTrace::Unavailable { reason, .. }) => {
            writeln!(out, "The confirmation was unavailable. {reason}\n")
        }
        _ => writeln!(out, "No independent confirmation was recorded.\n"),
    }
}

fn axis_samples(out: &mut String, evidence: &AxisEvidence) -> std::fmt::Result {
    writeln!(
        out,
        "For a strictly negative real part and zero imaginary part, `atan2` must give +π or −π. The second compilation disables replacement of evaluated parameters and writes MAT so that aliases of parameters remain visible.\n"
    )?;
    writeln!(
        out,
        "| OMC run | Negative real axis | Zero angle | Angle ±π |\n| --- | ---: | ---: | ---: |"
    )?;
    for (name, count) in [
        ("Timed", &evidence.timed),
        ("Comparison", &evidence.selected),
        ("Confirmation", &evidence.confirmation),
    ] {
        writeln!(
            out,
            "| {name} | {} | {} | {} |",
            count.negative, count.zero_angle, count.branch_angle
        )?;
    }
    writeln!(out)?;
    for (label, names) in [
        ("Timed compilation only", &evidence.timed_only),
        ("Independent compilation only", &evidence.selected_only),
    ] {
        if !names.is_empty() {
            writeln!(out, "{label}  \n`{}`\n", names.join("`, `"))?;
        }
    }
    Ok(())
}

fn body(out: &mut String, audit: &Audit<'_>, case: &Case<'_>) -> std::fmt::Result {
    let subject = match case.destination {
        Destination::MslExperiment => "Review the experiment tolerance",
        Destination::OmcInternalError => "Investigate an internal compiler error",
        Destination::OmcInvestigation if case.negative_axis.is_some() => {
            "Check the negative real axis"
        }
        Destination::OmcInvestigation
            if case
                .target
                .is_some_and(|t| t.legacy_instantiation_for.is_some()) =>
        {
            "Investigate invalid output after a success report"
        }
        Destination::OmcInvestigation => "Investigate solver sensitivity",
        Destination::OmcOutputGrid => "Reproduce missing OMC output times",
        Destination::Unresolved => "Collect more evidence",
    };
    writeln!(out, "## {subject} in `{}`\n", case.model_name)?;
    writeln!(
        out,
        "Reproduced with OpenModelica `{}` and MSL `{}`. {}\n",
        audit.omc_version,
        audit.msl_version,
        source(&case.origin)
    )?;
    if let Some(settings) = case.timed_settings
        && let Some(tol) = settings.tolerance
    {
        writeln!(
            out,
            "The original `{}` run reported `tolerance={tol:e}` and status `{}`.\n",
            settings.method.as_deref().unwrap_or("OMC"),
            case.timed_status
        )?;
    }
    if let Some(target) = case.target {
        writeln!(
            out,
            "Observed channel `{}`. {}\n",
            target.channel, target.reason
        )?;
        if let Some(method) = target.solver_description() {
            solver_control(out, case, &method)?;
        }
        if case.destination == Destination::MslExperiment
            && let Some(tolerance) = target.tolerance
        {
            writeln!(
                out,
                "Please consider setting `Tolerance={:e}` in the experiment annotation. Keep the equations, interval and horizon unchanged. The check below measures one output in one tool. Please confirm the accuracy and cost in other tools.\n",
                tolerance
            )?;
        }
    }
    if let Some(evidence) = &case.negative_axis {
        axis_samples(out, evidence)?;
    }
    if let Some(evidence) = &case.evidence {
        numbers(out, evidence)?;
    }
    if let Some(grid) = &case.output_grid {
        output_times(out, grid)?;
    }
    if let Some(reason) = &case.incomplete {
        writeln!(out, "The convergence check is incomplete. {reason}\n")?;
    }
    if case.destination == Destination::OmcInternalError {
        writeln!(
            out,
            "Expected OMC to process this example without an internal error. Please check the diagnostic even if the simulation also produces a result file.\n"
        )?;
    }
    if let Some(message) = case.diagnostics {
        writeln!(
            out,
            "### Observed diagnostics\n\n```text\n{}\n```\n",
            message.trim()
        )?;
    }
    writeln!(
        out,
        "### Reproduction\n\nRun this script with `omc` from the directory containing the pinned library folders. Check each call's diagnostics before using its output.\n\n```modelica\ngetVersion();"
    )?;
    for load in &audit.library_loads {
        writeln!(out, "{load}")?;
    }
    writeln!(out, "getErrorString();")?;
    for cmd in &case.commands {
        writeln!(out, "{cmd};\ngetErrorString();")?;
    }
    writeln!(out, "```\n")
}

pub(super) fn write(dir: &Path, audit: &Audit<'_>) -> Result<()> {
    for (file, title, destinations) in [
        (
            "msl.md",
            "MSL experiment proposals",
            &[Destination::MslExperiment][..],
        ),
        (
            "openmodelica.md",
            "OpenModelica issue drafts",
            &[
                Destination::OmcInternalError,
                Destination::OmcInvestigation,
                Destination::OmcOutputGrid,
            ][..],
        ),
        (
            "unresolved.md",
            "Cases needing more evidence",
            &[Destination::Unresolved][..],
        ),
    ] {
        let mut out = format!("# {title}\n\n");
        for case in &audit.cases {
            if destinations.contains(&case.destination) {
                body(&mut out, audit, case)?;
            }
        }
        std::fs::write(dir.join(file), out)?;
    }
    Ok(())
}
