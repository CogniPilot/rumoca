//! DASSL returns IRES = -1 when a generated linear solve throws. Its
//! generic assertion footer alone cannot establish the cause.

use super::super::omc_session::OmcSimSettings;
use super::{INITIALIZED, advisory, diagnostic, failed_system};
use std::ops::Range;

pub(in super::super) fn initial_linear_failure(text: &str, settings: &OmcSimSettings) -> bool {
    if settings.method.as_deref() != Some("dassl") {
        return false;
    }
    let Ok(mut grid) = settings.output_grid(usize::MAX) else {
        return false;
    };
    let Some((start, first)) = grid.next().zip(grid.next()) else {
        return false;
    };
    let mut lines = text.lines().map(str::trim).filter(|line| !advisory(line));
    parse(&mut lines, start..first).is_some() && lines.next().is_none()
}

fn warning(line: &str) -> Option<&str> {
    match diagnostic(line)? {
        ("LOG_STDOUT", "warning", message) => Some(message),
        _ => None,
    }
}

fn at_start(value: &str, start: f64) -> Option<()> {
    (value.parse::<f64>().ok()? == start).then_some(())
}

fn trial_time(value: &str, step: &Range<f64>) -> Option<()> {
    let t = value.parse::<f64>().ok()?;
    (step.start < t && t < step.end).then_some(())
}

fn parse<'a>(lines: &mut impl Iterator<Item = &'a str>, step: Range<f64>) -> Option<()> {
    let fallback = warning(lines.next()?)?
        .strip_prefix("The default linear solver fails, the fallback solver with total pivoting is started at time ")?
        .strip_suffix(". That might raise performance issues, for more information use -lv LOG_LS.")?;
    at_start(fallback, step.start)?;
    if diagnostic(lines.next()?)? != INITIALIZED {
        return None;
    }

    // Bind every retry to the same numbered system. An unrelated assertion,
    // a different failure stream or an incomplete log invalidates the proof.
    let (system, mut last) = attempt(lines.next()?, lines, &step)?;
    let mut rejected = false;
    while let Some(line) = lines.next() {
        if line == "DASKR--  AT T (=R1) AND STEPSIZE H (=R2) THE" {
            residual_failure(lines, &step)?;
            rejected = true;
        } else if let Some(("LOG_STDOUT", "info", message)) = diagnostic(line) {
            let time = message
                .strip_prefix("model terminate | Simulation terminated by an assert at time: ")?;
            return (rejected && time == last).then_some(());
        } else if warning(line)
            == Some("Integrator attempt to handle a problem with a called assert.")
        {
            if !rejected {
                return None;
            }
            rejected = false;
        } else {
            let (id, time) = attempt(line, lines, &step)?;
            if id != system {
                return None;
            }
            last = time;
        }
    }
    None
}

fn attempt<'a>(
    first: &str,
    lines: &mut impl Iterator<Item = &'a str>,
    step: &Range<f64>,
) -> Option<(&'a str, &'a str)> {
    let (system, start) = warning(first)?
        .strip_prefix("Error solving linear system of equations (no. ")?
        .strip_suffix('.')?
        .split_once(") at time ")?;
    at_start(start, step.start)?;
    let (id, time) = warning(lines.next()?)?
        .strip_prefix("Solving linear system ")?
        .strip_suffix(". For more information use -lv LOG_LS.")?
        .split_once(" fails at time ")?;
    let (failed, exact) = failed_system(lines.next()?, "Solving linear system ")?;
    trial_time(time, step)?;
    trial_time(exact, step)?;
    let info = lines.next()?.trim_start_matches(['|', ' ', '\t']);
    (id == system && failed == system && info == "For more information please use -lv LOG_LS.")
        .then_some((id, time))
}

fn residual_failure<'a>(
    lines: &mut impl Iterator<Item = &'a str>,
    step: &Range<f64>,
) -> Option<()> {
    let (time, h) = lines
        .next()?
        .strip_prefix("In above,  R1 =")?
        .split_once("R2 =")?;
    trial_time(time.trim(), step)?;
    let h = h.trim().parse::<f64>().ok()?;
    if !h.is_finite()
        || h <= 0.0
        || lines.next()? != "DASKR--  NONLINEAR SYSTEM SOLVER COULD NOT CONVERGE"
        || lines.next()? != "DASKR--  BECAUSE IRES WAS EQUAL TO MINUS ONE"
        || warning(lines.next()?)?
            != "A Modelica assert prevents the integrator to continue. For more information use -lv LOG_SOLVER"
    {
        return None;
    }
    at_start(
        warning(lines.next()?)?.strip_prefix("can't continue. time = ")?,
        step.start,
    )
}
