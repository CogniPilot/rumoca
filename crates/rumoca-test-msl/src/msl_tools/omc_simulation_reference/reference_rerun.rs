//! Untimed OMC runs. One request owns the settings checked on the reply,
//! the output prefix and the trace declaration, independently of speed data.

use super::diagnostics::{
    HomotopyFailure, diagnostic, initial_linear_failure, integration_failure_time,
};
use super::omc_session::{OmcSession, OmcSimSettings, OutputFormat};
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

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum Initialization {
    ActualFirst,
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
    GbodeRadau3Defect,
}

/// A compiler change is eligible only for its recorded failure mode.
/// A successful timed run always keeps the installed compiler's defaults.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub(super) enum CompilerWorkaround {
    DisableSimplifyIfEquations,
    LegacyInstantiation,
    OmcTearing,
    RealAsscBeforeAliasElimination,
}

impl CompilerWorkaround {
    pub(super) fn implicated(self, result: &SimModelResult) -> bool {
        let ("error", Some(text)) = (result.status.as_str(), result.omc_diagnostics.as_deref())
        else {
            return false;
        };
        match self {
            Self::DisableSimplifyIfEquations => text.lines().any(|line| line.trim().starts_with(
                "Error: Internal error - BackendDAEOptimize.makeEquationToResidualExp failed to transform equation:",
            )),
            Self::LegacyInstantiation => text.lines().any(event_iteration_limit),
            Self::RealAsscBeforeAliasElimination => result.omc_settings.as_ref()
                .is_some_and(|settings| initial_linear_failure(text, settings)),
            Self::OmcTearing => {
                HomotopyFailure::parse(text).is_some()
                    || integration_failure_time(text)
                        .zip(result.omc_settings.as_ref())
                        .is_some_and(|(t, settings)| {
                            settings.start_time.zip(settings.stop_time)
                                .is_some_and(|(start, stop)| start < t && t <= stop)
                        })
            }
        }
    }

    pub(super) fn command(self) -> &'static str {
        match self {
            Self::DisableSimplifyIfEquations => {
                r#"setCommandLineOptions("--preOptModules-=simplifyIfEquations")"#
            }
            Self::LegacyInstantiation => r#"setCommandLineOptions("-d=-newInst")"#,
            Self::OmcTearing => r#"setCommandLineOptions("--tearingMethod=omcTearing")"#,
            // Preserve the constraint rows and expose the constant coefficients
            // to OMC's analytical-to-structural singularity conversion.
            Self::RealAsscBeforeAliasElimination => {
                r#"setCommandLineOptions("--preOptModules-=removeSimpleEquations --evaluateProtectedParameters=true --realASSC")"#
            }
        }
    }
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

#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum Control {
    Initialization(Initialization),
    Jacobian(Jacobian),
    Integration(Integration),
    AfterTimeout(Integration),
    Compiler(CompilerWorkaround),
    NegativeAxis(Option<Integration>),
    InvalidOutput(Option<Integration>),
}

impl Control {
    pub(super) fn requires_confirmation(self) -> bool {
        matches!(
            self,
            Self::InvalidOutput(_)
                | Self::AfterTimeout(_)
                | Self::Compiler(CompilerWorkaround::RealAsscBeforeAliasElimination)
        )
    }

    pub(super) fn requires_clean_start(self) -> bool {
        matches!(
            self,
            Self::Initialization(Initialization::ActualFirst)
                | Self::Compiler(CompilerWorkaround::RealAsscBeforeAliasElimination)
        )
    }

    pub(super) fn compiler_command(self) -> Option<&'static str> {
        match self {
            Self::Compiler(setting) => Some(setting.command()),
            Self::InvalidOutput(_) => Some(CompilerWorkaround::LegacyInstantiation.command()),
            Self::NegativeAxis(_) => {
                Some(r#"setCommandLineOptions("--replaceEvaluatedParameters=false")"#)
            }
            _ => None,
        }
    }

    fn suffix(self) -> String {
        match self {
            Self::AfterTimeout(integration) => Self::profile("afterTimeout", Some(integration)),
            Self::Initialization(Initialization::ActualFirst) => "actualFirst".into(),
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
            Self::Integration(Integration::GbodeRadau3Defect) => "gbodeRadau3Defect".into(),
            Self::Compiler(CompilerWorkaround::DisableSimplifyIfEquations) => {
                "withoutSimplifyIfEquations".into()
            }
            Self::Compiler(CompilerWorkaround::LegacyInstantiation) => "legacyInstantiation".into(),
            Self::Compiler(CompilerWorkaround::OmcTearing) => "omcTearing".into(),
            Self::Compiler(CompilerWorkaround::RealAsscBeforeAliasElimination) => {
                "realAsscBeforeAliasElimination".into()
            }
            Self::NegativeAxis(setting) => Self::profile("preserveParameters", setting),
            Self::InvalidOutput(setting) => Self::profile("legacyTrace", setting),
        }
    }

    fn profile(prefix: &str, setting: Option<Integration>) -> String {
        let mut name = String::from(prefix);
        if let Some(setting) = setting {
            name.push_str(&Self::Integration(setting).suffix());
        }
        name
    }

    fn solver_option(self) -> Option<SolverOption> {
        match self {
            Self::AfterTimeout(integration) => Self::Integration(integration).solver_option(),
            Self::Initialization(Initialization::ActualFirst) => {
                Some(SolverOption::Dassl("-noHomotopyOnFirstTry".into()))
            }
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
                Some(SolverOption::Gbode(Some(step.flag())))
            }
            Self::Integration(Integration::GbodeRadau3Defect) => Some(SolverOption::Gbode(Some(
                "-gbm=radauIIA3 -gbint=hermite_errctrl -gberr=contractive_defect".into(),
            ))),
            Self::NegativeAxis(integration) | Self::InvalidOutput(integration) => {
                integration.and_then(|setting| Self::Integration(setting).solver_option())
            }
            Self::Compiler(_) => None,
        }
    }

    pub(super) fn solver_description(self) -> Option<String> {
        self.solver_option().map(|setting| match setting {
            SolverOption::Dassl(flag) => format!("DASSL with `{flag}`"),
            SolverOption::Gbode(None) => "OMC's `gbode` integrator".into(),
            SolverOption::Gbode(Some(flags)) => format!("GBODE with `{flags}`"),
        })
    }

    fn apply_solver(self, settings: &mut OmcSimSettings, options: &mut String) -> Option<()> {
        let Some(solver) = self.solver_option() else {
            return Some(());
        };
        // Only a timeout experiment has no solver reply. The replacement
        // must name a method even when that method is DASSL.
        let original = match self {
            Self::AfterTimeout(_) => None,
            _ => Some("dassl"),
        };
        if settings.method.as_deref() != original || settings.simflags.as_deref() != Some("") {
            return None;
        }
        let (method, flags) = match solver {
            SolverOption::Dassl(flag) => ("dassl", Some(flag)),
            SolverOption::Gbode(flags) => ("gbode", flags),
        };
        if Some(method) != original {
            options.push_str(&format!(", method=\"{method}\""));
            settings.method = Some(method.into());
        }
        if let Some(flags) = flags {
            options.push_str(&format!(", simflags=\"{flags}\""));
            settings.simflags = Some(flags);
        }
        Some(())
    }
}

impl MaxStep {
    fn flag(self) -> String {
        format!("-maxStepSize={:e}", self.0)
    }
}

enum SolverOption {
    Dassl(String),
    Gbode(Option<String>),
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
    pub(super) fn profile_path(
        &self,
        paths: &MslPaths,
        purpose: Purpose,
        model: &str,
        tolerance: f64,
        control: Option<Control>,
    ) -> Result<PathBuf, String> {
        let path = self.path(paths, tolerance)?;
        let expected = purpose.relative(model, tolerance, control);
        if path != paths.results_dir.join(expected) {
            return Err("declared trace belongs to another reference profile".into());
        }
        Ok(path)
    }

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
    channels: Vec<String>,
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

    pub(super) fn original_tolerance(settings: &OmcSimSettings, control: Control) -> Option<Self> {
        Self::on_grid(settings, settings.tolerance?, Some(control))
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
        if let Some(control) = control {
            control.apply_solver(&mut settings, &mut options)?;
        }
        Some(Self {
            settings,
            options,
            control,
            channels: Vec::new(),
        })
    }

    pub(super) fn with_original_solver(&self, original: &OmcSimSettings) -> Option<Self> {
        let control = self.control?;
        control.solver_option()?;
        let compiler = match control {
            Control::AfterTimeout(_) => return None,
            Control::NegativeAxis(_) => Some(Control::NegativeAxis(None)),
            Control::InvalidOutput(_) => Some(Control::InvalidOutput(None)),
            _ => None,
        };
        let tolerance = self.settings.tolerance?;
        if compiler.is_some() {
            Self::on_grid(original, tolerance, compiler)
        } else {
            Self::tighter(original, tolerance, None)
        }
    }

    pub(super) fn output_format(&self) -> OutputFormat {
        match self.control {
            Some(Control::NegativeAxis(_)) => OutputFormat::Mat,
            _ => OutputFormat::Csv,
        }
    }

    pub(super) fn with_channels(mut self, channels: Vec<String>) -> Self {
        self.channels = channels;
        self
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
        let retire = if let Some(command) = request.control.and_then(Control::compiler_command) {
            match session.eval(command, self.sim_timeout) {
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
            request.output_format(),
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
        if request.control.is_some_and(Control::requires_clean_start) {
            super::simulation_result::verify_actual_initialization(
                result.omc_diagnostics.as_deref(),
            )?;
        }
        let file = resolve_result_file_path(self.paths, model, result.result_file.as_deref())
            .ok_or("the rerun declared no result file")?;
        let relative = self.purpose.relative(model, tolerance, request.control);
        let spill = trace_store::spill_dir(self.paths);
        match request.output_format() {
            OutputFormat::Csv => TraceStore::from_omc_csv(model, &file, &spill),
            OutputFormat::Mat => TraceStore::from_omc_mat(model, &file, &request.channels, &spill),
        }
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
