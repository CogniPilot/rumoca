//! Same-request OMC simulation evidence, before reference trace admission.

use std::io;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

use rumoca_sim::sim_trace_compare::{TraceExperiment, TraceTermination};

use super::super::common::has_fatal_omc_error;
use super::diagnostics::HomotopyFailure;
use super::{
    OmcSimOutcome, SimModelResult, TraceExitKind, TraceExitRecord, TraceStore, empty_omc_result,
    omc_assertion_failure_lines,
};
use super::{round3, summarize_omc_error_with_assertions};

mod external_warnings;
#[cfg(test)]
mod tests;

#[derive(Debug, PartialEq)]
pub(super) struct FileRevision {
    bytes: u64,
    modified: SystemTime,
}

/// Issued only for the expected owned result changed by this simulation request.
#[derive(Debug, Clone)]
pub(super) struct FreshResultFile {
    path: PathBuf,
    declared: String,
    reply: String,
    messages: String,
    error: String,
}

impl FreshResultFile {
    pub(super) fn snapshot(path: &Path) -> io::Result<Option<FileRevision>> {
        match std::fs::symlink_metadata(path) {
            Ok(metadata) if metadata.is_file() => Ok(Some(FileRevision {
                bytes: metadata.len(),
                modified: metadata.modified()?,
            })),
            Ok(_) => Err(io::Error::other("OMC result is not a regular file")),
            Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
            Err(error) => Err(error),
        }
    }

    pub(super) fn from_request(
        expected: &Path,
        prior: io::Result<Option<FileRevision>>,
        reply: &str,
        error: String,
    ) -> OmcSimOutcome {
        let mut outcome = super::omc_session::parse_sim_record(reply, error);
        outcome.fresh_result = Self::issue(expected, prior, &outcome);
        outcome
    }

    fn issue(
        expected: &Path,
        prior: io::Result<Option<FileRevision>>,
        outcome: &OmcSimOutcome,
    ) -> Option<Self> {
        if !outcome
            .raw_reply
            .trim()
            .strip_prefix("record SimulationResult")
            .is_some_and(|rest| rest.starts_with(char::is_whitespace))
            || !outcome.raw_reply.trim().ends_with("end SimulationResult;")
        {
            return None;
        }
        let declared = Path::new(outcome.result_file.as_deref()?);
        let current = Self::snapshot(expected).ok()??;
        let expected = std::fs::canonicalize(expected).ok()?;
        if std::fs::canonicalize(declared).ok()? != expected
            || !simulation_finished(&outcome.messages)
        {
            return None;
        }
        (current.bytes > 0 && prior.ok()? != Some(current)).then_some(Self {
            path: expected,
            declared: outcome.result_file.clone()?,
            reply: outcome.raw_reply.clone(),
            messages: outcome.messages.clone(),
            error: outcome.error.clone(),
        })
    }

    fn matches(&self, outcome: &OmcSimOutcome) -> bool {
        outcome
            .result_file
            .as_deref()
            .and_then(|path| std::fs::canonicalize(path).ok())
            .as_ref()
            == Some(&self.path)
            && outcome.result_file.as_deref() == Some(self.declared.as_str())
            && outcome.raw_reply == self.reply
            && outcome.messages == self.messages
            && outcome.error == self.error
    }
}

const INIT_SUCCESS: &str = "The initialization finished successfully";
const SIM_SUCCESS: &str = "The simulation finished successfully";

fn reports_success(line: &str, message: &str) -> bool {
    line.starts_with("LOG_SUCCESS") && line.contains(message)
}

fn termination_success(line: &str, message: &str) -> bool {
    let mut fields = line.splitn(3, '|').map(str::trim);
    if fields.next() != Some("LOG_SUCCESS") || fields.next() != Some("info") {
        return false;
    }
    let text = fields.next().unwrap_or_default();
    let text = text.strip_suffix('.').unwrap_or(text);
    if text == message {
        return true;
    }
    message == INIT_SUCCESS
        && text.strip_prefix(message).is_some_and(|suffix| {
            suffix == " without homotopy method"
                || suffix
                    .strip_prefix(" with ")
                    .and_then(|s| s.strip_suffix(" homotopy steps"))
                    .is_some_and(|s| s.parse::<u32>().is_ok())
        })
}

pub(super) fn verify_actual_initialization(text: Option<&str>) -> Result<(), String> {
    let Some(text) = text else {
        return Err("OMC did not report initialization".into());
    };
    let mut inits = text
        .lines()
        .filter(|line| termination_success(line, INIT_SUCCESS));
    let actual = "The initialization finished successfully without homotopy method";
    if !inits
        .next()
        .is_some_and(|line| termination_success(line, actual))
        || inits.next().is_some()
        || !text
            .lines()
            .any(|line| termination_success(line, SIM_SUCCESS))
        || !omc_assertion_failure_lines(text).is_empty()
    {
        return Err("OMC did not confirm clean initialization without homotopy".into());
    }
    Ok(())
}

fn simulation_finished(messages: &str) -> bool {
    [INIT_SUCCESS, SIM_SUCCESS]
        .iter()
        .all(|message| messages.lines().any(|line| reports_success(line, message)))
}

pub(super) fn build_session_model_result(outcome: &OmcSimOutcome, elapsed: f64) -> SimModelResult {
    let mut diagnostics = outcome.error.clone();
    if !diagnostics.is_empty() && !outcome.messages.is_empty() {
        diagnostics.push('\n');
    }
    diagnostics.push_str(&outcome.messages);
    let missing_result = outcome
        .result_file
        .as_deref()
        .is_none_or(|path| path.trim().is_empty());
    let fresh = outcome
        .fresh_result
        .as_ref()
        .is_some_and(|proof| proof.matches(outcome));
    let messages_failed = outcome.messages.contains("Simulation Failed")
        || outcome.messages.contains("Simulation execution failed")
        || outcome.messages.contains("does not exist")
        || outcome
            .messages
            .to_ascii_lowercase()
            .contains("simulation terminated")
        || has_fatal_omc_error(&outcome.messages)
        || outcome.messages.lines().any(|line| {
            line.starts_with("LOG_")
                && line
                    .split('|')
                    .nth(1)
                    .is_some_and(|level| level.trim() == "error")
        });
    let assertion_failures = simulation_assertion_failures(
        &outcome.error,
        &outcome.messages,
        outcome.library_root.as_deref(),
    );
    let fatal = missing_result
        || !fresh
        || messages_failed
        || !assertion_failures.is_empty()
        || (has_fatal_omc_error(&outcome.error)
            && !recovered_sparse_pattern_errors(&outcome.error));
    if missing_result {
        diagnostics.push_str("\nOMC simulation returned no result file");
    } else if !fresh {
        diagnostics.push_str("\nOMC simulation returned no fresh same-request result");
    }
    SimModelResult {
        status: if fatal { "error" } else { "success" }.into(),
        error: fatal.then(|| {
            HomotopyFailure::parse(&diagnostics).map_or_else(
                || summarize_omc_error_with_assertions(&diagnostics, &assertion_failures),
                |failure| failure.summary(),
            )
        }),
        omc_diagnostics: (!diagnostics.is_empty()).then_some(diagnostics),
        sim_system_seconds: outcome.timing.simulation,
        total_system_seconds: outcome.timing.total,
        omc_phases: Some(outcome.timing.clone()),
        omc_settings: Some(outcome.settings.clone()),
        omc_wall_seconds: Some(round3(elapsed)),
        result_file: outcome.result_file.clone(),
        ..empty_omc_result()
    }
}

/// The requested span and both independently observed MLS §8.3.8 endpoints.
#[derive(Debug, Clone, serde::Serialize)]
pub(super) struct MatchedTermination {
    requested: TraceExperiment,
    rumoca: TraceTermination,
    omc_time: f64,
}

/// CSV references do not carry a requested span. Use the OMC run settings
/// even when there is no termination evidence on the candidate side.
pub(super) fn bind_experiment(
    model_name: &str,
    result: &SimModelResult,
    candidate: &TraceStore,
    reference: &mut TraceStore,
) -> Result<Option<MatchedTermination>, TraceExitRecord> {
    // Only the OMC log may attest a reference termination. Never take it
    // from a saved result file, even when the request metadata is missing.
    let supplied_termination = reference.termination.take().is_some();
    let Some((start_time, stop_time)) = result
        .reference_settings()
        .and_then(|settings| settings.start_time.zip(settings.stop_time))
    else {
        return Ok(None);
    };
    let request = TraceExperiment {
        start_time,
        stop_time,
    };
    if reference
        .experiment
        .is_some_and(|saved| !saved.matches(request))
    {
        return Err(TraceExitRecord::new(
            TraceExitKind::OmcTraceMissing,
            "OMC trace experiment conflicts with the simulation request",
        ));
    }
    reference.experiment = Some(request);
    if supplied_termination {
        return Ok(None);
    }
    Ok(bind_termination(model_name, result, candidate, reference))
}

/// The saved traces keep the requested interval. Only a pair of independent
/// termination witnesses can shorten the interval used for comparison.
fn bind_termination(
    model_name: &str,
    result: &SimModelResult,
    candidate: &TraceStore,
    reference: &mut TraceStore,
) -> Option<MatchedTermination> {
    let event = candidate.termination.as_ref()?;
    let omc = model_termination(result.comparison_diagnostics()?)?;
    let requested = candidate.experiment?;
    let omc_requested = reference.experiment?;
    let omc_time = *reference.times.last()?;
    if result.status != "success"
        || result.error.is_some()
        || result.trace_error.is_some()
        || result.rumoca_status.as_deref() != Some("sim_ok")
        || result.rumoca_trace_error.is_some()
        || candidate.model_name.as_deref() != Some(model_name)
        || reference.model_name.as_deref() != Some(model_name)
        || !requested.matches(omc_requested)
        || candidate.times.last().copied() != Some(event.time)
        || omc.message != event.message
        || format!("{omc_time:.6}").parse::<f64>().ok()? != omc.time
    {
        return None;
    }
    let actual = TraceExperiment {
        stop_time: event.time,
        ..requested
    };
    let omc_actual = TraceExperiment {
        stop_time: omc_time,
        ..omc_requested
    };
    if event.time <= requested.start_time
        || event.time >= requested.stop_time
        || omc_time <= omc_requested.start_time
        || omc_time >= omc_requested.stop_time
        || !actual.matches(omc_actual)
    {
        return None;
    }
    // The shared comparator owns endpoint selection. Give it the actual
    // sample time while preserving both original experiment intervals.
    reference.termination = Some(TraceTermination {
        time: omc_time,
        ..omc
    });
    Some(MatchedTermination {
        requested,
        rumoca: event.clone(),
        omc_time,
    })
}

/// OMC prints the event time to six decimal places. Use the unrounded CSV
/// coordinate only if it reproduces the successful termination record.
pub(super) fn model_termination(diagnostics: &str) -> Option<TraceTermination> {
    let entries = log_entries(diagnostics);
    let mut events = entries.iter().enumerate().filter_map(|(index, entry)| {
        let mut fields = entry[0].splitn(3, '|').map(str::trim);
        if fields.next()? != "LOG_STDOUT" || fields.next()? != "info" {
            return None;
        }
        let stamp = fields
            .next()?
            .strip_prefix("Simulation call terminate() at time ")?;
        Some((index, stamp, entry.as_slice()))
    });
    let Some((index, stamp, [_, body])) = events.next() else {
        return None;
    };
    let mut fields = body.splitn(5, '|');
    let valid = events.next().is_none()
        && fields.by_ref().take(4).all(|field| field.trim().is_empty())
        && entries[..index]
            .iter()
            .any(|entry| termination_success(entry[0], INIT_SUCCESS))
        && entries[index + 1..]
            .iter()
            .any(|entry| termination_success(entry[0], SIM_SUCCESS));
    let message = fields.next()?.trim_start().strip_prefix("Message : ")?;
    let time = stamp.parse::<f64>().ok()?;
    (valid && time.is_finite() && stamp == format!("{time:.6}")).then(|| TraceTermination {
        time,
        message: message.to_owned(),
    })
}

fn simulation_assertion_failures(error: &str, messages: &str, root: Option<&Path>) -> Vec<String> {
    let mut warnings = external_warnings::SourceWarnings::new(root);
    let mut failures = omc_assertion_failure_lines(error);
    let finished = simulation_finished(messages);
    for entry in log_entries(messages) {
        // Only an OMC `LOG_` entry has a severity level; any other line is
        // read for assertion text whatever its fields say.
        let level = entry[0]
            .starts_with("LOG_")
            .then(|| entry[0].split('|').nth(1).map(str::trim))
            .flatten();
        // A warning is not a failure; neither is OMC's info-level notice of a
        // declared min/max bound in a run it reports finished (MLS 3.7 4.9.1
        // states the bound as an assertion; OMC only notes it and continues).
        if level == Some("warning")
            || (finished && (min_max_notice(&entry, level) || warnings.proves_warning(&entry)))
        {
            continue;
        }
        for line in entry {
            failures.extend(omc_assertion_failure_lines(line));
        }
    }
    failures
}

/// The OMC log split into entries: a `LOG_` line with the `|` continuation
/// lines that follow it, or one other line on its own.
fn log_entries(messages: &str) -> Vec<Vec<&str>> {
    let mut entries: Vec<Vec<&str>> = Vec::new();
    for line in messages.lines().map(str::trim_start) {
        match entries.last_mut() {
            Some(entry) if line.starts_with('|') && entry[0].starts_with("LOG_") => {
                entry.push(line);
            }
            _ => entries.push(vec![line]),
        }
    }
    entries
}

/// An info-level `LOG_ASSERT` entry that only reports variables outside their
/// declared `min`/`max`: it states at least one assertion (`cond --> "text"`),
/// and the text of every assertion it states opens with that notice, in any of
/// OMC's three spellings (`min/max`, or `min` or `max` alone for a one-sided
/// bound), followed by its colon. A model's own assertion that merely quotes
/// the phrase is not one.
/// The openings of OMC's declared-bound notices (`min`, `max` and `min/max`).
const BOUND_NOTICES: [&str; 3] = [
    "Variable violating min/max constraint:",
    "Variable violating min constraint:",
    "Variable violating max constraint:",
];

fn min_max_notice(entry: &[&str], level: Option<&str>) -> bool {
    let mut assertions = entry
        .iter()
        .filter_map(|line| line.split_once("-->"))
        .peekable();
    entry[0].starts_with("LOG_ASSERT")
        && level == Some("info")
        && assertions.peek().is_some()
        && assertions.all(|(_, text)| {
            let text =
                text.trim_start_matches(|c: char| c.is_whitespace() || c == '\\' || c == '"');
            BOUND_NOTICES.iter().any(|notice| text.starts_with(notice))
        })
}

/// OMC explicitly recovered this optional optimization. Every error must belong
/// to its known backend stack, and the recovery must follow the entire stack.
fn recovered_sparse_pattern_errors(diagnostics: &str) -> bool {
    const RECOVERY: &str = "Warning: The optimization module detectJacobianSparsePattern failed. This module will be skipped and the transformation process continued.";
    const STACK: &[&str] = &[
        "Error: Internal error BackendDAETransform.analyseStrongComponentBlock failed",
        "Error: Internal error function analyseStrongComponentBlock failed",
        "Error: Internal error function analyseStrongComponentScalar failed",
        "Error: Internal error function strongComponentsScalar failed (sorting strong components)",
        "Error: Internal error Transformation module sort components failed",
    ];
    let mut saw_error = false;
    let mut recovered = false;
    for line in diagnostics.lines() {
        if has_fatal_omc_error(line) {
            let error = line
                .split_once("Error:")
                .map_or("", |(_, text)| text.trim());
            let known = STACK.iter().any(|message| {
                error == message.trim_start_matches("Error: ")
                    || error == format!(
                        "{} (Purely discrete algebraic loops cannot be solved by iterative processes. Try to break them open using the delay() operator.)",
                        message.trim_start_matches("Error: ")
                    )
            });
            if recovered || !known {
                return false;
            }
            saw_error = true;
        } else if line.trim() == RECOVERY {
            recovered = saw_error;
        }
    }
    recovered
}
