//! Classify OMC solver failures from the complete log before shortening it.

mod linear;

pub(super) use linear::initial_linear_failure;

pub(super) fn diagnostic(line: &str) -> Option<(&str, &str, &str)> {
    let mut fields = line.splitn(3, '|').map(str::trim);
    Some((fields.next()?, fields.next()?, fields.next()?))
}

const REJECTED_TRIAL: (&str, &str, &str) = (
    "LOG_STDOUT",
    "warning",
    "While solving non-linear system an assertion failed during initialization.",
);

/// The hybrid solver reports a rejected residual evaluation from its catch
/// handler. This alone cannot distinguish a model assertion from a trial
/// outside the domain of the simplified equations. Retain the failure until
/// an independent solve of the actual equations has finished cleanly.
pub(super) fn rejected_homotopy_trials(text: &str) -> bool {
    rejected_system(text).is_some()
}

fn rejected_system(text: &str) -> Option<&str> {
    let mut lines = text.lines().map(str::trim).filter(|line| !advisory(line));
    let (REJECTED_TRIAL, REJECTED_TRIAL) = (diagnostic(lines.next()?)?, diagnostic(lines.next()?)?)
    else {
        return None;
    };
    let (id, "0") = failed_system(lines.next()?, "Solving non-linear system ")? else {
        return None;
    };
    termination(lines)?;
    Some(id)
}

fn failed_system<'a>(line: &'a str, prefix: &str) -> Option<(&'a str, &'a str)> {
    let ("LOG_ASSERT", "debug", message) = diagnostic(line)? else {
        return None;
    };
    let (id, time) = message
        .strip_prefix(prefix)?
        .strip_suffix('.')?
        .split_once(" failed at time=")?;
    (!id.is_empty() && id.bytes().all(|byte| byte.is_ascii_digit())).then_some((id, time))
}

/// A failed nonlinear solve *after* initialization can depend on the tearing
/// order too. Match the whole log so a separate assertion remains visible.
pub(super) fn integration_failure_time(text: &str) -> Option<f64> {
    let mut lines = text.lines().map(str::trim).filter(|line| !advisory(line));
    if diagnostic(lines.next()?)? != INITIALIZED {
        return None;
    }
    let (_, time) = failed_system(lines.next()?, "Solving non-linear system ")?;
    let time: f64 = time.parse().ok()?;
    (time.is_finite() && lines.next().is_none()).then_some(time)
}

const INITIALIZED: (&str, &str, &str) = (
    "LOG_SUCCESS",
    "info",
    "The initialization finished successfully without homotopy method.",
);

/// OMC's solver_main.c emits a generic assertion footer on *any* exception
/// escaping initialization. Attribute it to the solver only when the entire
/// failure is accounted for by a single nonfinite residual at time zero.
pub(super) struct HomotopyFailure<'a> {
    iterate: &'a str,
    termination: &'a str,
}

impl<'a> HomotopyFailure<'a> {
    pub(super) fn parse(text: &'a str) -> Option<Self> {
        let mut lines = text.lines().map(str::trim).filter(|line| !advisory(line));
        let iterate = lines.next()?;
        let ("LOG_NLS", "error", message) = diagnostic(iterate)? else {
            return None;
        };
        let id = nonfinite_iteration_variable(message)?;
        let residual = format!("residualFunc{id} failed at time=0.");
        let system = format!("Solving non-linear system {id} failed at time=0.");
        let before = [
            ("LOG_ASSERT", "debug", residual.as_str()),
            REJECTED_TRIAL,
            ("LOG_ASSERT", "debug", system.as_str()),
        ];
        for expected in before {
            if diagnostic(lines.next()?)? != expected {
                return None;
            }
        }
        Some(Self {
            iterate,
            termination: termination(lines)?,
        })
    }

    pub(super) fn summary(&self) -> String {
        format!("{}\n{}", self.iterate, self.termination)
    }
}

fn termination<'a>(mut lines: impl Iterator<Item = &'a str>) -> Option<&'a str> {
    let termination = lines.next()?;
    let (
        "LOG_ASSERT",
        "error",
        "Failed to solve the initialization problem with global homotopy with equidistant step size.",
    ) = diagnostic(termination)?
    else {
        return None;
    };
    let ("LOG_ASSERT", "debug", "Unable to solve initialization problem.") =
        diagnostic(lines.next()?)?
    else {
        return None;
    };
    let ("LOG_ASSERT", "info", "simulation terminated by an assertion at initialization") =
        diagnostic(lines.next()?)?
    else {
        return None;
    };
    lines.next().is_none().then_some(termination)
}

fn nonfinite_iteration_variable(message: &str) -> Option<&str> {
    let (id, tail) = message
        .strip_prefix("residualFunc")?
        .split_once(": Iteration variable `")?;
    let name = tail.strip_suffix("` is inf or nan.")?;
    (!id.is_empty()
        && id.bytes().all(|b| b.is_ascii_digit())
        && !name.is_empty()
        && !name.contains('`'))
    .then_some(id)
}

fn advisory(line: &str) -> bool {
    if line.starts_with("Warning: ") || line.starts_with("Simulation execution failed for model: ")
    {
        return !line.to_ascii_lowercase().contains("assert");
    }
    matches!(
        line.trim_start_matches(['|', ' ', '\t']),
        "" | "OMC simulation returned no result file"
            | "For more information please use -lv LOG_NLS."
            | "The non-linear solver tries to solve the problem that could take some time."
            | "It could help to provide better start-values for the iteration variables."
            | "For more information simulate with -lv LOG_NLS_V"
    )
}
