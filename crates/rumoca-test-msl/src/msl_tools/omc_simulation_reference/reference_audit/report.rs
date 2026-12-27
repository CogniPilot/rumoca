use super::{Audit, Case, Destination, Evidence, Origin};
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
        "OMC supplied {} unambiguous grid samples in all three runs. The audit omitted {} grid points with multiple event samples. It did not interpolate.\n",
        evidence.samples, evidence.ambiguous
    )?;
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

fn body(out: &mut String, audit: &Audit<'_>, case: &Case<'_>) -> std::fmt::Result {
    let subject = match case.destination {
        Destination::MslExperiment => "Review the experiment tolerance",
        Destination::OmcInternalError => "Investigate an internal compiler error",
        Destination::OmcInvestigation => "Investigate solver sensitivity",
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
        if case.destination == Destination::MslExperiment {
            writeln!(
                out,
                "Please consider setting `Tolerance={:e}` in the experiment annotation. Keep the equations, interval and horizon unchanged. The check below measures one output in one tool. Please confirm the accuracy and cost in other tools.\n",
                target.tolerance
            )?;
        }
    }
    if let Some(evidence) = &case.evidence {
        numbers(out, evidence)?;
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
        "### Reproduction\n\nRun this script with `omc` from the directory containing the pinned library folders. Check each call's diagnostics before using its CSV.\n\n```modelica\ngetVersion();"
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
            &[Destination::OmcInternalError, Destination::OmcInvestigation][..],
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
