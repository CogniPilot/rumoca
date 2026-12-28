//! Untimed OMC runs. One request owns the settings checked on the reply,
//! the output prefix and the trace declaration, independently of speed data.

use super::omc_session::{OmcSession, OmcSimSettings};
use super::session_pool::{SessionJob, run_session_pool};
use super::simulation_result::build_session_model_result;
use super::trace_store::{self, TraceStore};
use super::{Args, MslPaths, SimModelResult, resolve_result_file_path, session_pool_config};
use anyhow::Result;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::collections::BTreeMap;
use std::path::PathBuf;
use std::time::Duration;

#[cfg(test)]
mod tests;

/// Supported DASSL controls for untimed reruns. The policy contains no
/// free-form flags. Refuse to replace any existing simulator options.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum Jacobian {
    InternalNumerical,
}

impl Jacobian {
    pub(super) fn method(self) -> &'static str {
        match self {
            Self::InternalNumerical => "internalNumerical",
        }
    }
}

/// Only finite, positive seconds can reach OMC or an artifact name.
#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
#[serde(try_from = "f64")]
pub(super) struct MaxStep(f64);

impl TryFrom<f64> for MaxStep {
    type Error = &'static str;

    fn try_from(seconds: f64) -> Result<Self, Self::Error> {
        if seconds.is_finite() && seconds > 0.0 {
            Ok(Self(seconds))
        } else {
            Err("maximum integration step must be finite and positive")
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum Integration {
    MaxStepSeconds(MaxStep),
    DasslHybrid,
    DasslHybridMaxStepSeconds(MaxStep),
    Gbode,
    GbodeMaxStepSeconds(MaxStep),
}

/// A compiler change is eligible only for its recorded failure mode.
/// A successful timed run always keeps the installed compiler's defaults.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum CompilerWorkaround {
    DisableSimplifyIfEquations,
    LegacyInstantiation,
    OmcTearing,
}

impl CompilerWorkaround {
    pub(super) fn implicated(self, result: &SimModelResult) -> bool {
        result.status == "error"
            && result
                .omc_diagnostics
                .as_deref()
                .is_some_and(|text| self.matches_diagnostic(text))
    }

    fn matches_diagnostic(self, text: &str) -> bool {
        match self {
            Self::DisableSimplifyIfEquations => text.lines().any(|line| line.trim().starts_with(
                "Error: Internal error - BackendDAEOptimize.makeEquationToResidualExp failed to transform equation:",
            )),
            Self::LegacyInstantiation => text.lines().any(event_iteration_limit),
            Self::OmcTearing => nonfinite_initialization(text),
        }
    }

    pub(super) fn command(self) -> &'static str {
        match self {
            Self::DisableSimplifyIfEquations => {
                r#"setCommandLineOptions("--preOptModules-=simplifyIfEquations")"#
            }
            Self::LegacyInstantiation => r#"setCommandLineOptions("-d=-newInst")"#,
            Self::OmcTearing => r#"setCommandLineOptions("--tearingMethod=omcTearing")"#,
        }
    }
}

fn diagnostic(line: &str) -> Option<(&str, &str, &str)> {
    let mut fields = line.splitn(3, '|').map(str::trim);
    Some((fields.next()?, fields.next()?, fields.next()?))
}

fn event_iteration_limit(line: &str) -> bool {
    let Some(("LOG_ASSERT", "debug" | "error", message)) = diagnostic(line) else {
        return false;
    };
    message
        .strip_prefix("Simulation terminated due to too many, i.e. ")
        .and_then(|text| text.strip_suffix(", event iterations."))
        .is_some_and(|limit| limit.parse::<std::num::NonZeroUsize>().is_ok())
}

// A trial iterate can be nonfinite even when initialization eventually
// succeeds. Require the terminal initialization failure in the same run.
fn nonfinite_initialization(text: &str) -> bool {
    let mut entries = text.lines().filter_map(diagnostic);
    entries.any(|(stream, level, message)| {
        stream == "LOG_NLS" && level == "error" && nonfinite_iteration_variable(message)
    }) && entries.any(|(stream, level, message)| {
        stream == "LOG_ASSERT"
            && level == "error"
            && message == "Failed to solve the initialization problem with global homotopy with equidistant step size."
    })
}

fn nonfinite_iteration_variable(message: &str) -> bool {
    let Some((id, tail)) = message
        .strip_prefix("residualFunc")
        .and_then(|s| s.split_once(": Iteration variable `"))
    else {
        return false;
    };
    !id.is_empty()
        && id.bytes().all(|b| b.is_ascii_digit())
        && tail
            .strip_suffix("` is inf or nan.")
            .is_some_and(|name| !name.is_empty() && !name.contains('`'))
}

#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum Control {
    Jacobian(Jacobian),
    Integration(Integration),
    Compiler(CompilerWorkaround),
}

impl Control {
    fn suffix(self) -> String {
        match self {
            Self::Jacobian(method) => method.method().into(),
            Self::Integration(Integration::MaxStepSeconds(MaxStep(step))) => {
                format!("maxStep{step:e}")
            }
            Self::Integration(Integration::DasslHybrid) => "dasslHybrid".into(),
            Self::Integration(Integration::DasslHybridMaxStepSeconds(MaxStep(step))) => {
                format!("dasslHybridMaxStep{step:e}")
            }
            Self::Integration(Integration::Gbode) => "gbode".into(),
            Self::Integration(Integration::GbodeMaxStepSeconds(MaxStep(step))) => {
                format!("gbodeMaxStep{step:e}")
            }
            Self::Compiler(CompilerWorkaround::DisableSimplifyIfEquations) => {
                "withoutSimplifyIfEquations".into()
            }
            Self::Compiler(CompilerWorkaround::LegacyInstantiation) => "legacyInstantiation".into(),
            Self::Compiler(CompilerWorkaround::OmcTearing) => "omcTearing".into(),
        }
    }

    fn solver_option(self) -> Option<SolverOption> {
        match self {
            Self::Jacobian(method) => Some(SolverOption::Dassl(format!(
                "-jacobian={}",
                method.method()
            ))),
            Self::Integration(Integration::MaxStepSeconds(step)) => {
                Some(SolverOption::Dassl(step.flag()))
            }
            Self::Integration(Integration::DasslHybrid) => Some(SolverOption::hybrid(None)),
            Self::Integration(Integration::DasslHybridMaxStepSeconds(step)) => {
                Some(SolverOption::hybrid(Some(step)))
            }
            Self::Integration(Integration::Gbode) => Some(SolverOption::Gbode(None)),
            Self::Integration(Integration::GbodeMaxStepSeconds(step)) => {
                Some(SolverOption::Gbode(Some(step)))
            }
            Self::Compiler(_) => None,
        }
    }

    pub(super) fn solver_description(self) -> Option<String> {
        self.solver_option().map(|setting| match setting {
            SolverOption::Dassl(flag) => format!("DASSL with `{flag}`"),
            SolverOption::Gbode(None) => "OMC's `gbode` integrator".into(),
            SolverOption::Gbode(Some(step)) => format!("GBODE with `{}`", step.flag()),
        })
    }
}

impl MaxStep {
    fn flag(self) -> String {
        format!("-maxStepSize={:e}", self.0)
    }
}

enum SolverOption {
    Dassl(String),
    Gbode(Option<MaxStep>),
}

impl SolverOption {
    fn hybrid(step: Option<MaxStep>) -> Self {
        let mut flags = String::from("-nls=hybrid");
        if let Some(step) = step {
            flags.push(' ');
            flags.push_str(&step.flag());
        }
        Self::Dassl(flags)
    }

    fn apply(self, settings: &mut OmcSimSettings, options: &mut String) -> Option<()> {
        if settings.method.as_deref() != Some("dassl") || settings.simflags.as_deref() != Some("") {
            return None;
        }
        let flags = match self {
            Self::Dassl(flag) => Some(flag),
            Self::Gbode(step) => {
                options.push_str(", method=\"gbode\"");
                settings.method = Some("gbode".into());
                step.map(MaxStep::flag)
            }
        };
        if let Some(flags) = flags {
            options.push_str(&format!(", simflags=\"{flags}\""));
            settings.simflags = Some(flags);
        }
        Some(())
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Purpose {
    Comparison,
    Tight,
}

impl Purpose {
    fn suffix(self) -> &'static str {
        match self {
            Self::Comparison => "reference",
            Self::Tight => "tight",
        }
    }

    pub(super) fn prefix(self, model: &str) -> String {
        format!("{model}_{}", self.suffix())
    }

    /// A different tolerance must not overwrite the trace named by the last
    /// completed manifest if this process stops before publishing its own.
    pub(super) fn relative(self, model: &str, tolerance: f64, control: Option<Control>) -> PathBuf {
        let profile = control.map_or_else(String::new, |c| format!(".{}", c.suffix()));
        PathBuf::from("sim_traces/omc").join(format!(
            "{model}.{}.{tolerance:e}{profile}.json",
            self.suffix()
        ))
    }
}

/// A separate artifact. Only the matching simulation may attest termination.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(tag = "state", rename_all = "snake_case")]
pub(super) enum ReferenceTrace {
    /// The measured run remains the comparison reference. Only the
    /// independent confirmation has a solver setting to override.
    Timed,
    Trace {
        file: String,
        tolerance: f64,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        diagnostics: Option<String>,
    },
    Unavailable {
        reason: String,
        #[serde(default)]
        attempted_in: Value,
    },
}

impl ReferenceTrace {
    pub(super) fn attempted(&self, current: &Value) -> bool {
        matches!(self, Self::Unavailable { attempted_in, .. } if !current.is_null() && attempted_in == current)
    }

    pub(super) fn path(&self, paths: &MslPaths, expected: f64) -> Result<PathBuf, String> {
        match self {
            Self::Timed => Err("a timed trace cannot stand in for an independent rerun".into()),
            Self::Unavailable { reason, .. } => Err(reason.clone()),
            Self::Trace { tolerance, .. } if *tolerance != expected => Err(format!(
                "the declared reference was simulated at tolerance {tolerance:e}, not the required {expected:e}"
            )),
            Self::Trace { file, .. } => {
                let path = paths.results_dir.join(file);
                path.is_file()
                    .then_some(path)
                    .ok_or_else(|| format!("the declared reference '{file}' does not exist"))
            }
        }
    }
}

#[derive(Debug, Clone)]
pub(super) struct Request {
    settings: OmcSimSettings,
    options: String,
    control: Option<Control>,
}

impl Request {
    /// Recover the exact requested grid from the timed experiment. Never
    /// infer its interval count from event-augmented CSV coordinates.
    pub(super) fn tighter(
        settings: &OmcSimSettings,
        tolerance: f64,
        control: Option<Control>,
    ) -> Option<Self> {
        if tolerance >= settings.tolerance? {
            return None;
        }
        Self::on_grid(settings, tolerance, control)
    }

    pub(super) fn recompile(
        settings: &OmcSimSettings,
        workaround: CompilerWorkaround,
    ) -> Option<Self> {
        Self::on_grid(
            settings,
            settings.tolerance?,
            Some(Control::Compiler(workaround)),
        )
    }

    fn on_grid(
        settings: &OmcSimSettings,
        tolerance: f64,
        control: Option<Control>,
    ) -> Option<Self> {
        let base = settings.tolerance?;
        let intervals = settings.number_of_intervals?;
        let (start, stop) = (settings.start_time?, settings.stop_time?);
        if !(base.is_finite()
            && 0.0 < tolerance
            && tolerance <= base
            && start.is_finite()
            && stop.is_finite()
            && start < stop
            && intervals > 0)
        {
            return None;
        }
        let mut settings = OmcSimSettings {
            tolerance: Some(tolerance),
            ..settings.clone()
        };
        let mut options = format!(
            ", tolerance={tolerance:e}, startTime={start}, stopTime={stop}, numberOfIntervals={intervals}"
        );
        if let Some(setting) = control.and_then(Control::solver_option) {
            setting.apply(&mut settings, &mut options)?;
        }
        Some(Self {
            settings,
            options,
            control,
        })
    }

    pub(super) fn with_original_solver(&self, original: &OmcSimSettings) -> Option<Self> {
        if matches!(self.control, None | Some(Control::Compiler(_))) {
            return None;
        }
        Self::tighter(original, self.settings.tolerance?, None)
    }

    pub(super) fn options(&self) -> &str {
        &self.options
    }

    fn validate(&self, actual: Option<&OmcSimSettings>) -> Result<f64, String> {
        let expected = &self.settings;
        // OMC prints a decimal tolerance. A quotient such as 1e-9/100
        // may differ from the re-parsed decimal by one floating-point step.
        let mut reported = actual.cloned();
        if let Some(reply) = &mut reported
            && let (Some(observed), Some(required)) = (reply.tolerance, expected.tolerance)
            && observed > 0.0
            && observed.is_finite()
            && observed.to_bits().abs_diff(required.to_bits()) <= 1
        {
            reply.tolerance = expected.tolerance;
        }
        if reported.as_ref() != Some(expected) {
            return Err(format!(
                "OMC rerun settings differ from request: expected {expected:?}, got {actual:?}"
            ));
        }
        expected
            .tolerance
            .ok_or_else(|| "missing reference tolerance".into())
    }
}

struct Simulation<'a> {
    paths: &'a MslPaths,
    run: Value,
    purpose: Purpose,
    stop_starting_after: Option<u64>,
    requests: BTreeMap<String, Request>,
    sim_timeout: Duration,
}

impl SessionJob for Simulation<'_> {
    type Outcome = ReferenceTrace;

    fn run(&self, session: &mut OmcSession, model: &str) -> (ReferenceTrace, bool) {
        if let Some(late) = super::seconds_past_now(self.stop_starting_after) {
            return (self.unavailable(super::not_started_reason(late)), false);
        }
        let Some(request) = self.requests.get(model) else {
            return (self.unavailable("missing rerun request".into()), false);
        };
        // OMC options persist for the lifetime of a session. Never send a
        // subsequent job to a process whose compiler flags were changed.
        let retire = if let Some(Control::Compiler(workaround)) = request.control {
            match session.eval(workaround.command(), self.sim_timeout) {
                Ok(response) if response.trim() == "true" => true,
                other => {
                    return (
                        self.unavailable(format!("cannot set OMC compiler option: {other:?}")),
                        true,
                    );
                }
            }
        } else {
            false
        };
        match session.simulate_with_options(
            model,
            request.options(),
            &self.purpose.prefix(model),
            self.sim_timeout,
        ) {
            Ok(outcome) => {
                let result = build_session_model_result(&outcome, 0.0);
                (
                    self.declare(model, request, result)
                        .unwrap_or_else(|reason| self.unavailable(reason)),
                    retire,
                )
            }
            Err(error) => (self.unavailable(format!("{error:?}")), true),
        }
    }

    fn spawn_failed(&self, error: String) -> ReferenceTrace {
        self.unavailable(error)
    }
}

impl Simulation<'_> {
    fn unavailable(&self, reason: String) -> ReferenceTrace {
        ReferenceTrace::Unavailable {
            reason,
            attempted_in: self.run.clone(),
        }
    }

    fn declare(
        &self,
        model: &str,
        request: &Request,
        result: SimModelResult,
    ) -> Result<ReferenceTrace, String> {
        if result.status != "success" {
            return Err(result
                .error
                .unwrap_or_else(|| "the rerun did not succeed".to_string()));
        }
        let tolerance = request.validate(result.omc_settings.as_ref())?;
        let csv = resolve_result_file_path(self.paths, model, result.result_file.as_deref())
            .ok_or("the rerun declared no result file")?;
        let relative = self.purpose.relative(model, tolerance, request.control);
        TraceStore::from_omc_csv(model, &csv, &trace_store::spill_dir(self.paths))
            .and_then(|trace| trace.write_trace_json(&self.paths.results_dir.join(&relative)))
            .map_err(|error| format!("failed to write the rerun trace: {error:#}"))?;
        Ok(ReferenceTrace::Trace {
            file: relative.to_string_lossy().replace('\\', "/"),
            tolerance,
            diagnostics: (self.purpose == Purpose::Comparison)
                .then_some(result.omc_diagnostics)
                .flatten(),
        })
    }
}

pub(super) fn simulate(
    args: &Args,
    workers: usize,
    paths: &MslPaths,
    purpose: Purpose,
    requests: BTreeMap<String, Request>,
) -> Result<BTreeMap<String, ReferenceTrace>> {
    let models = requests.keys().cloned().collect::<Vec<_>>();
    let mut declared = BTreeMap::new();
    if models.is_empty() {
        return Ok(declared);
    }
    println!(
        "OMC {} reruns after timing: {} model(s)",
        purpose.suffix(),
        models.len()
    );
    let config = session_pool_config(args, workers, paths, models.len())?;
    let job = Simulation {
        paths,
        run: super::output::run_provenance(),
        purpose,
        stop_starting_after: args.stop_starting_after,
        requests,
        sim_timeout: Duration::from_secs(args.batch_timeout_seconds.max(1)),
    };
    run_session_pool(&models, &config, &job, |index, reference| {
        let model = &models[index];
        if let ReferenceTrace::Unavailable { reason, .. } = &reference {
            println!(
                "OMC {} rerun unavailable for {model}: {reason}",
                purpose.suffix()
            );
        }
        declared.insert(model.clone(), reference);
    });
    Ok(declared)
}
