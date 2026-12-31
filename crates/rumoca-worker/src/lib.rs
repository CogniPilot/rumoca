use std::io::{BufRead, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::{OnceLock, mpsc};
use std::time::{Duration, Instant};

use rumoca_compile::compile::FailedPhase;
use serde::{Deserialize, Serialize, de::DeserializeOwned};

mod diagnostic_codes;
mod failure_classification;
mod failure_row;
mod memory_limit;
pub mod subnormal_flush;
pub use diagnostic_codes::{embedded_diagnostic_code, sim_error_diagnostic_code};
pub use failure_classification::{
    ModelFailureBucket, ModelFailureClassification, ModelFailureOwner,
    compile_failure_progress_phase,
};
pub use failure_row::strict_compile_failure_row;
pub use memory_limit::{
    WorkerMemoryLimitEnforcement, WorkerMemoryLimitStartError, start_worker_memory_limit,
};

/// Per-model wall timeout (seconds) for one MSL-parity simulation. Shared so the
/// rumoca sim worker and the OMC reference run use the *same* budget (a model is
/// only fairly comparable when both tools are given identical time to simulate).
pub const MSL_SIM_TIMEOUT_SECS: f64 = 12.0;
/// Uniform output intervals used by the MSL parity oracle when a model has no
/// explicit `experiment(Interval=...)` annotation.
///
/// The OMC side uses an unqualified `simulate(...)` call whose default is 500
/// intervals. Solver event instants remain additional output points.
pub const MSL_SIM_OUTPUT_INTERVALS: usize = 500;

/// The number of output intervals of an MSL simulation, by the rule OMC's
/// `simulate` applies: a valid experiment `Interval` gives the span divided
/// by it, rounded to the nearest count, and a model without one takes
/// `default_intervals`. N intervals are N + 1 grid points; event instants are
/// additional points on both tools.
pub fn msl_output_intervals(
    t_start: f64,
    t_end: f64,
    experiment_interval: Option<f64>,
    default_intervals: usize,
) -> Option<usize> {
    let span = (t_end - t_start).abs();
    let intervals = match experiment_interval.filter(|value| value.is_finite() && *value > 0.0) {
        Some(interval) => (span / interval).round(),
        None => default_intervals as f64,
    };
    (intervals.is_finite() && intervals >= 1.0 && span > 0.0).then_some(intervals as usize)
}

/// Select the observation interval for an MSL simulation: the span divided
/// into [`msl_output_intervals`] equal intervals, as OMC divides it, so the
/// grid is scale invariant and matches OMC's point for point.
pub fn msl_sim_output_dt(
    t_start: f64,
    t_end: f64,
    experiment_interval: Option<f64>,
    default_intervals: usize,
) -> Option<f64> {
    let intervals = msl_output_intervals(t_start, t_end, experiment_interval, default_intervals)?;
    let dt = (t_end - t_start).abs() / intervals as f64;
    (dt.is_finite() && dt > 0.0).then_some(dt)
}

pub const MODEL_WORKER_PROTOCOL_VERSION: u32 = 6;
pub const MODEL_WORKER_RESULT_FILE: &str = "result.json";
pub const MODEL_WORKER_PARTIAL_RESULT_FILE: &str = "partial_result.json";
/// Resident-plus-swap ceiling for one persistent MSL model worker.
///
/// The largest known successful compile is just under 5 GiB. Six GiB preserves
/// that workload while bounding pathological Solve allocations.
pub const MODEL_WORKER_MEMORY_LIMIT_MB_DEFAULT: usize = 6 * 1024;
pub const MODEL_WORKER_MEMORY_LIMIT_EXIT_CODE: i32 = 70;
pub const MODEL_WORKER_MEMORY_LIMIT_EXCEEDED_CLASSIFICATION: &str = "worker_memory_limit_exceeded";
pub const MODEL_WORKER_PARENT_DISCONNECTED_EXIT_CODE: i32 = 71;
pub const MODEL_WORKER_MEMORY_LIMIT_UNAVAILABLE_EXIT_CODE: i32 = 72;
pub const MODEL_WORKER_MEMORY_LIMIT_UNAVAILABLE_CLASSIFICATION: &str =
    "worker_memory_limit_enforcement_unavailable";
const MODEL_WORKER_POLL_MILLIS: u64 = 20;
static MODEL_WORKER_EXE: OnceLock<Result<PathBuf, String>> = OnceLock::new();

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct ModelWorkerRequest {
    pub protocol_version: u32,
    pub model_name: String,
    pub run_simulation: bool,
    pub selected_for_simulation: bool,
    pub explicit_sim_target: bool,
    /// The caller's decision that this model is a root example (an MSL
    /// `Modelica.*.Examples` model, or an included library's example or
    /// validation model, outside support packages). A root example simulates
    /// when it is standalone; the caller owns the rule because it knows which
    /// libraries the run includes.
    #[serde(default)]
    pub root_example: bool,
    /// Per-model solver wall budget. `None` selects
    /// [`MSL_SIM_TIMEOUT_SECS`]; workers clamp explicit values to that floor so
    /// callers can only raise the parity budget.
    #[serde(default)]
    pub sim_timeout_secs: Option<f64>,
    /// Emit the machine-exact IR JSON (`ir-*.json`) for each stage. Off by
    /// default for interactive debugging (the readable `ir-*.mo` Modelica dumps
    /// are preferred); enable when exact op/index or span detail is needed.
    pub emit_json: bool,
    /// Enable NaN/non-finite runtime tracing (a first-class debug flag rather
    /// than an env var) — see `rumoca_eval_solve::nan_trace`.
    #[serde(default)]
    pub nan_trace: bool,
    /// Emit human-readable Modelica reconstructions of each IR stage
    /// (`<model>_<stage>.mo`) so transforms can be diffed stage-to-stage.
    #[serde(default)]
    pub emit_modelica: bool,
    /// Time the simulation only: the run writes no trace and no IR artifact,
    /// and its result carries its status, steps and timings. The only kind of
    /// request a subnormal flush (`subnormal_flush`) is accepted for.
    #[serde(default)]
    pub timing_only: bool,
    pub source_root_path: PathBuf,
    pub output_dir: PathBuf,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "command", rename_all = "snake_case")]
pub enum ModelWorkerCommand {
    Run { request: ModelWorkerRequest },
    Shutdown,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(tag = "event", rename_all = "snake_case")]
pub enum ModelWorkerControlMessage {
    Ready {
        protocol_version: u32,
    },
    Result {
        response: Box<ModelWorkerResponse>,
    },
    Error {
        protocol_version: u32,
        message: String,
    },
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModelWorkerResponse {
    pub protocol_version: u32,
    pub elapsed_secs: f64,
    pub result: WorkerModelResult,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorkerProgressEvent {
    pub model_name: String,
    pub phase: WorkerProgressPhase,
    pub event: WorkerProgressEventKind,
    pub elapsed_secs: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub memory: Option<WorkerMemorySnapshot>,
    /// A state selection reducer that started (`started selection=… reducer=…
    /// cause=…`) or finished (its `selection_trace` line), written as it
    /// happens so a killed worker still shows where it was. Carried on a
    /// `Snapshot` event, which no phase tracking reads.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub selection: Option<String>,
}

/// The prefix of a progress `selection` line for a reducer that started.
pub const SELECTION_STARTED_PREFIX: &str = "started ";

/// The `selection_trace` of a worker that sent no row (killed by a timeout or
/// a memory limit), from the `selection` lines of its progress log: every
/// reducer that finished, then the one still running, if any, as
/// `outcome=unfinished` with its seconds up to `ended_secs` (or up to the last
/// event, when the end is not known).
#[must_use]
pub fn selection_trace_from_progress(
    progress_jsonl: &Path,
    ended_secs: Option<f64>,
) -> Vec<String> {
    let Ok(raw) = std::fs::read_to_string(progress_jsonl) else {
        return Vec::new();
    };
    let mut lines = Vec::new();
    let mut running: Option<(String, f64)> = None;
    let mut last_secs = 0.0_f64;
    for event in raw
        .lines()
        .filter_map(|line| serde_json::from_str::<WorkerProgressEvent>(line).ok())
    {
        last_secs = last_secs.max(event.elapsed_secs);
        let Some(selection) = event.selection else {
            continue;
        };
        match selection.strip_prefix(SELECTION_STARTED_PREFIX) {
            Some(started) => running = Some((started.to_owned(), event.elapsed_secs)),
            None => {
                running = None;
                lines.push(selection);
            }
        }
    }
    if let Some((started, at)) = running {
        let end = ended_secs.unwrap_or(last_secs).max(at);
        lines.push(format!(
            "{started} outcome=unfinished seconds={:.3}",
            end - at
        ));
    }
    lines
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum WorkerProgressPhase {
    SourceRootLoad,
    Compile,
    Instantiate,
    Typecheck,
    Flatten,
    ToDae,
    Solve,
    SimBuild,
    IC,
    Sim,
    ArtifactWrite,
    Memory,
}

impl From<FailedPhase> for WorkerProgressPhase {
    fn from(value: FailedPhase) -> Self {
        match value {
            FailedPhase::Instantiate => Self::Instantiate,
            FailedPhase::Typecheck => Self::Typecheck,
            FailedPhase::Flatten => Self::Flatten,
            FailedPhase::ToDae => Self::ToDae,
        }
    }
}

impl std::fmt::Display for WorkerProgressPhase {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::SourceRootLoad => write!(f, "SourceRootLoad"),
            Self::Compile => write!(f, "Compile"),
            Self::Instantiate => write!(f, "Instantiate"),
            Self::Typecheck => write!(f, "Typecheck"),
            Self::Flatten => write!(f, "Flatten"),
            Self::ToDae => write!(f, "ToDae"),
            Self::Solve => write!(f, "Solve"),
            Self::SimBuild => write!(f, "SimBuild"),
            Self::IC => write!(f, "IC"),
            Self::Sim => write!(f, "Sim"),
            Self::ArtifactWrite => write!(f, "ArtifactWrite"),
            Self::Memory => write!(f, "Memory"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum WorkerProgressEventKind {
    Started,
    Completed,
    Failed,
    Snapshot,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorkerMemorySnapshot {
    pub label: String,
    pub rss_kb: Option<u64>,
    pub pss_kb: Option<u64>,
    pub private_clean_kb: Option<u64>,
    pub private_dirty_kb: Option<u64>,
    pub shared_clean_kb: Option<u64>,
    pub shared_dirty_kb: Option<u64>,
    pub anonymous_kb: Option<u64>,
    pub swap_kb: Option<u64>,
}

#[derive(Debug)]
pub struct ModelWorkerPhaseMonitor {
    active_phase: Option<WorkerProgressPhase>,
    active_since: Instant,
    seen_progress: bool,
}

impl ModelWorkerPhaseMonitor {
    pub fn new() -> Self {
        Self {
            active_phase: None,
            active_since: Instant::now(),
            seen_progress: false,
        }
    }

    pub fn update(&mut self, progress_jsonl: &Path) -> Option<WorkerProgressPhase> {
        let state = worker_progress_state(progress_jsonl);
        self.seen_progress = state.seen_progress;
        let active_phase = state.active_phase;
        if active_phase != self.active_phase {
            self.active_phase = active_phase;
            self.active_since = Instant::now();
        }
        self.active_phase
    }

    pub fn phase_elapsed(&self) -> Duration {
        self.active_since.elapsed()
    }

    pub fn has_seen_progress(&self) -> bool {
        self.seen_progress
    }
}

impl Default for ModelWorkerPhaseMonitor {
    fn default() -> Self {
        Self::new()
    }
}

pub enum ModelWorkerRunOutcome {
    Completed(Box<ModelWorkerResponse>),
    TimedOut {
        elapsed_secs: f64,
        active_phase: Option<WorkerProgressPhase>,
        phase_timeout_secs: f64,
    },
    MemoryLimitExceeded {
        elapsed_secs: f64,
        active_phase: Option<WorkerProgressPhase>,
        memory_limit_mb: usize,
    },
    Failed(String),
}

/// Parent-watchdog budgets for one persistent model-worker request.
///
/// Simulation can require a small process-orchestration allowance beyond its
/// own solver budget. Keeping that allowance separate prevents it from
/// weakening the compiler-phase timeout gate.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ModelWorkerPhaseTimeouts {
    default_secs: f64,
    simulation_secs: f64,
    /// One stage whose budget a re-measurement raises; every other stage
    /// keeps its own.
    raised: Option<(WorkerProgressPhase, f64)>,
}

impl ModelWorkerPhaseTimeouts {
    pub const fn new(default_secs: f64, simulation_secs: f64) -> Self {
        Self {
            default_secs,
            simulation_secs,
            raised: None,
        }
    }

    /// These budgets with `phase`'s alone raised to `secs`: the
    /// re-measurement of a stage the watchdog killed, on the same runner. A
    /// value below the stage's own budget is refused: a re-measurement never
    /// gives a stage less time than the run it re-measures.
    pub fn with_raised(self, phase: WorkerProgressPhase, secs: f64) -> Result<Self, String> {
        let own = self.timeout_secs_for(Some(phase));
        if !secs.is_finite() || secs < own {
            return Err(format!(
                "a raised {phase:?} budget of {secs} s is below its own {own} s"
            ));
        }
        Ok(Self {
            raised: Some((phase, secs)),
            ..self
        })
    }

    pub fn timeout_secs_for(self, phase: Option<WorkerProgressPhase>) -> f64 {
        if let (Some((raised, secs)), Some(phase)) = (self.raised, phase)
            && raised == phase
        {
            return secs;
        }
        if matches!(phase, Some(WorkerProgressPhase::Sim)) {
            self.simulation_secs
        } else {
            self.default_secs
        }
    }
}

pub struct ModelWorkerDaemon {
    child: Child,
    stdin: ChildStdin,
    messages: mpsc::Receiver<Result<ModelWorkerControlMessage, String>>,
    memory_limit_mb: usize,
}

/// The daemon's command line. With `flush_subnormals`, the worker runs its
/// timing-only requests with subnormals flushed and refuses every other
/// request (`subnormal_flush`).
fn daemon_command(
    worker_exe: &Path,
    source_root_path: &Path,
    cpu_core_id: Option<usize>,
    memory_limit_mb: usize,
    flush_subnormals: bool,
) -> Command {
    let mut command = Command::new(worker_exe);
    command.arg("--source-root-path").arg(source_root_path);
    command.arg("--jobs").arg("1");
    command
        .arg("--memory-limit-mb")
        .arg(memory_limit_mb.to_string());
    if let Some(cpu_core_id) = cpu_core_id {
        command.arg("--cpu-core-id").arg(cpu_core_id.to_string());
    }
    if flush_subnormals {
        command.arg("--flush-subnormals");
    }
    command
}

impl ModelWorkerDaemon {
    pub fn spawn(
        source_root_path: &Path,
        timeout_secs: f64,
        cpu_core_id: Option<usize>,
        memory_limit_mb: usize,
        flush_subnormals: bool,
    ) -> Result<Self, String> {
        let worker_exe = resolve_model_worker_exe()?;
        let mut command = daemon_command(
            worker_exe,
            source_root_path,
            cpu_core_id,
            memory_limit_mb,
            flush_subnormals,
        );
        // Reserve lazily, but let the allocator reuse freed pages across
        // phases. The worker's resident memory limit still applies.
        let mut child = command
            .env("MIMALLOC_ARENA_EAGER_COMMIT", "0")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .map_err(|error| format!("failed to spawn model worker: {error}"))?;
        let stdin = child
            .stdin
            .take()
            .ok_or_else(|| "failed to open model worker stdin".to_string())?;
        let stdout = child
            .stdout
            .take()
            .ok_or_else(|| "failed to open model worker stdout".to_string())?;
        let messages = spawn_model_worker_message_reader(stdout);
        let mut worker = Self {
            child,
            stdin,
            messages,
            memory_limit_mb,
        };
        match worker.wait_for_ready(timeout_secs) {
            Ok(()) => Ok(worker),
            Err(error) => {
                worker.kill_and_join();
                Err(error)
            }
        }
    }

    pub fn process_id(&self) -> u32 {
        self.child.id()
    }

    pub fn run_request(
        &mut self,
        request: &ModelWorkerRequest,
        phase_timeouts: ModelWorkerPhaseTimeouts,
        progress_jsonl: &Path,
    ) -> ModelWorkerRunOutcome {
        if let Err(error) = self.send_command(&ModelWorkerCommand::Run {
            request: request.clone(),
        }) {
            return ModelWorkerRunOutcome::Failed(error);
        }
        let start = Instant::now();
        let mut phase_monitor = ModelWorkerPhaseMonitor::new();
        loop {
            let active_phase = phase_monitor.update(progress_jsonl);
            let timeout_secs = phase_timeouts.timeout_secs_for(active_phase);
            if let Some(active_phase) = active_phase
                && phase_monitor.phase_elapsed() >= Duration::from_secs_f64(timeout_secs)
            {
                self.kill_and_join();
                return ModelWorkerRunOutcome::TimedOut {
                    elapsed_secs: start.elapsed().as_secs_f64(),
                    active_phase: Some(active_phase),
                    phase_timeout_secs: timeout_secs,
                };
            }
            if active_phase.is_none()
                && !phase_monitor.has_seen_progress()
                && start.elapsed() >= Duration::from_secs_f64(timeout_secs)
            {
                self.kill_and_join();
                return ModelWorkerRunOutcome::TimedOut {
                    elapsed_secs: start.elapsed().as_secs_f64(),
                    active_phase: None,
                    phase_timeout_secs: timeout_secs,
                };
            }
            match self.messages.try_recv() {
                Ok(Ok(ModelWorkerControlMessage::Result { response }))
                    if response.protocol_version == MODEL_WORKER_PROTOCOL_VERSION =>
                {
                    return ModelWorkerRunOutcome::Completed(response);
                }
                Ok(Ok(ModelWorkerControlMessage::Result { response })) => {
                    return ModelWorkerRunOutcome::Failed(format!(
                        "model worker wrote protocol {}, expected {}",
                        response.protocol_version, MODEL_WORKER_PROTOCOL_VERSION
                    ));
                }
                Ok(Ok(ModelWorkerControlMessage::Error { message, .. })) => {
                    return ModelWorkerRunOutcome::Failed(message);
                }
                Ok(Ok(ModelWorkerControlMessage::Ready { .. })) => {}
                Ok(Err(error)) => return ModelWorkerRunOutcome::Failed(error),
                Err(mpsc::TryRecvError::Empty) => {}
                Err(mpsc::TryRecvError::Disconnected) => {
                    // Poll the process status below before classifying this as
                    // a generic transport failure. The memory watchdog closes
                    // stdout immediately before its distinctive exit status is
                    // observable by the parent.
                }
            }
            match self.child.try_wait() {
                Ok(Some(status)) if status.code() == Some(MODEL_WORKER_MEMORY_LIMIT_EXIT_CODE) => {
                    return ModelWorkerRunOutcome::MemoryLimitExceeded {
                        elapsed_secs: start.elapsed().as_secs_f64(),
                        active_phase,
                        memory_limit_mb: self.memory_limit_mb,
                    };
                }
                Ok(Some(status))
                    if status.code() == Some(MODEL_WORKER_MEMORY_LIMIT_UNAVAILABLE_EXIT_CODE) =>
                {
                    return ModelWorkerRunOutcome::Failed(format!(
                        "[{MODEL_WORKER_MEMORY_LIMIT_UNAVAILABLE_CLASSIFICATION}] \
                         model worker lost memory-limit enforcement"
                    ));
                }
                Ok(Some(status)) => {
                    return ModelWorkerRunOutcome::Failed(format!(
                        "model worker exited with status {status}"
                    ));
                }
                Ok(None) => {
                    std::thread::sleep(Duration::from_millis(MODEL_WORKER_POLL_MILLIS));
                }
                Err(error) => {
                    self.kill_and_join();
                    return ModelWorkerRunOutcome::Failed(format!(
                        "failed to poll model worker: {error}"
                    ));
                }
            }
        }
    }

    pub fn shutdown_and_join(&mut self) {
        let _ = self.send_command(&ModelWorkerCommand::Shutdown);
        let _ = self.child.wait();
    }

    fn wait_for_ready(&mut self, timeout_secs: f64) -> Result<(), String> {
        let start = Instant::now();
        let mut stdout_disconnected = false;
        loop {
            match self.messages.try_recv() {
                Ok(Ok(ModelWorkerControlMessage::Ready { protocol_version }))
                    if protocol_version == MODEL_WORKER_PROTOCOL_VERSION =>
                {
                    return Ok(());
                }
                Ok(Ok(ModelWorkerControlMessage::Ready { protocol_version })) => {
                    return Err(format!(
                        "model worker ready protocol {}, expected {}",
                        protocol_version, MODEL_WORKER_PROTOCOL_VERSION
                    ));
                }
                Ok(Ok(ModelWorkerControlMessage::Error { message, .. })) => return Err(message),
                Ok(Ok(ModelWorkerControlMessage::Result { .. })) => {
                    return Err("model worker returned result before ready".to_string());
                }
                Ok(Err(error)) => return Err(error),
                Err(mpsc::TryRecvError::Empty) => {}
                Err(mpsc::TryRecvError::Disconnected) => {
                    stdout_disconnected = true;
                }
            }
            match self.child.try_wait() {
                Ok(Some(status)) if status.code() == Some(MODEL_WORKER_MEMORY_LIMIT_EXIT_CODE) => {
                    return Err(format!(
                        "[{MODEL_WORKER_MEMORY_LIMIT_EXCEEDED_CLASSIFICATION}] \
                         model worker exceeded its memory limit before ready"
                    ));
                }
                Ok(Some(status))
                    if status.code() == Some(MODEL_WORKER_MEMORY_LIMIT_UNAVAILABLE_EXIT_CODE) =>
                {
                    return Err(format!(
                        "[{MODEL_WORKER_MEMORY_LIMIT_UNAVAILABLE_CLASSIFICATION}] \
                         model worker could not establish memory-limit enforcement"
                    ));
                }
                Ok(Some(status)) => {
                    return Err(format!(
                        "model worker exited before ready with status {status}"
                    ));
                }
                Ok(None) => {}
                Err(error) => return Err(format!("failed to poll model worker startup: {error}")),
            }
            if start.elapsed() >= Duration::from_secs_f64(timeout_secs) {
                return Err(startup_timeout_error(stdout_disconnected, timeout_secs));
            }
            std::thread::sleep(Duration::from_millis(MODEL_WORKER_POLL_MILLIS));
        }
    }

    fn send_command(&mut self, command: &ModelWorkerCommand) -> Result<(), String> {
        serde_json::to_writer(&mut self.stdin, command)
            .map_err(|error| format!("failed to write model worker command: {error}"))?;
        writeln!(self.stdin)
            .map_err(|error| format!("failed to flush model worker command: {error}"))
    }

    fn kill_and_join(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn startup_timeout_error(stdout_disconnected: bool, timeout_secs: f64) -> String {
    if stdout_disconnected {
        return "model worker stdout closed before ready".to_string();
    }
    format!(
        "model worker exceeded {:.3}s startup budget in phase SourceRootLoad",
        timeout_secs
    )
}

impl Drop for ModelWorkerDaemon {
    fn drop(&mut self) {
        self.kill_and_join();
    }
}

pub fn available_cpu_core_ids() -> Vec<usize> {
    core_affinity::get_core_ids()
        .unwrap_or_default()
        .into_iter()
        .map(|core| core.id)
        .collect()
}

/// Number of physical CPU cores (ignoring SMT/hyper-threading siblings).
///
/// On Linux this reads `/sys/devices/system/cpu/cpu*/topology` and counts
/// distinct `(physical_package_id, core_id)` pairs. Returns `None` when the
/// topology is unavailable, so callers can fall back to logical parallelism.
/// Used to size warm worker pools so we run one heavyweight worker per real
/// core rather than oversubscribing SMT siblings.
#[cfg(target_os = "linux")]
pub fn physical_cpu_core_count() -> Option<usize> {
    use std::collections::BTreeSet;
    let mut cores = BTreeSet::new();
    for entry in std::fs::read_dir("/sys/devices/system/cpu").ok()? {
        let entry = entry.ok()?;
        let cpu_name = entry.file_name();
        let cpu_name = cpu_name.to_string_lossy();
        let Some(cpu_index) = cpu_name.strip_prefix("cpu") else {
            continue;
        };
        if cpu_index.is_empty() || !cpu_index.bytes().all(|byte| byte.is_ascii_digit()) {
            continue;
        }
        let topology = entry.path().join("topology");
        let package_id = std::fs::read_to_string(topology.join("physical_package_id")).ok()?;
        let core_id = std::fs::read_to_string(topology.join("core_id")).ok()?;
        cores.insert((package_id.trim().to_string(), core_id.trim().to_string()));
    }
    (!cores.is_empty()).then_some(cores.len())
}

#[cfg(not(target_os = "linux"))]
pub fn physical_cpu_core_count() -> Option<usize> {
    None
}

/// Hosts with more than this many logical CPUs reserve cores for headroom so a
/// long warm-worker run does not make the machine unusable for other work.
pub const WARM_WORKER_HEADROOM_THRESHOLD: usize = 16;
/// Cores left free on large hosts (matches the rumoca MSL stage default).
pub const WARM_WORKER_RESERVED_CORES: usize = 2;

/// Recommended size for a pool of heavyweight warm workers (one OS process per
/// worker), mirroring the rumoca MSL stage policy:
///   * `requested == 0` (auto): use physical cores, minus
///     [`WARM_WORKER_RESERVED_CORES`] on hosts with more than
///     [`WARM_WORKER_HEADROOM_THRESHOLD`] logical CPUs, leaving headroom.
///   * `requested != 0`: honor it, but never exceed the physical core count
///     (one heavyweight worker per real core; do not oversubscribe SMT siblings).
pub fn warm_worker_pool_size(requested: usize) -> usize {
    let logical = std::thread::available_parallelism()
        .map(usize::from)
        .unwrap_or(1);
    let physical = physical_cpu_core_count().unwrap_or(logical).max(1);
    if requested != 0 {
        return requested.min(physical).max(1);
    }
    if logical > WARM_WORKER_HEADROOM_THRESHOLD {
        physical.saturating_sub(WARM_WORKER_RESERVED_CORES).max(1)
    } else {
        physical.max(1)
    }
}

pub fn cpu_core_plan(worker_count: usize) -> Vec<Option<usize>> {
    let mut core_ids = available_cpu_core_ids();
    core_ids.sort_unstable();
    core_ids
        .into_iter()
        .map(Some)
        .chain(std::iter::repeat(None))
        .take(worker_count)
        .collect()
}

pub fn pin_current_thread_to_cpu_core(cpu_core_id: usize) -> Result<(), String> {
    let core = core_affinity::get_core_ids()
        .unwrap_or_default()
        .into_iter()
        .find(|core| core.id == cpu_core_id)
        .ok_or_else(|| format!("requested CPU core {cpu_core_id} is not available"))?;
    if core_affinity::set_for_current(core) {
        Ok(())
    } else {
        Err(format!(
            "failed to pin worker thread to CPU core {cpu_core_id}"
        ))
    }
}

pub fn resolve_model_worker_exe() -> Result<&'static Path, String> {
    match MODEL_WORKER_EXE.get_or_init(resolve_model_worker_exe_inner) {
        Ok(path) => Ok(path.as_path()),
        Err(err) => Err(err.clone()),
    }
}

fn resolve_model_worker_exe_inner() -> Result<PathBuf, String> {
    if let Some(compile_time_path) = option_env!("CARGO_BIN_EXE_rumoca-worker") {
        let candidate = PathBuf::from(compile_time_path);
        if candidate.is_file() {
            return Ok(candidate);
        }
    }

    if let Ok(path) = std::env::var("CARGO_BIN_EXE_rumoca-worker") {
        let candidate = PathBuf::from(path);
        if candidate.is_file() {
            return Ok(candidate);
        }
    }

    let current_exe = std::env::current_exe()
        .map_err(|error| format!("failed to get current binary path: {error}"))?;
    let deps_dir = current_exe.parent().ok_or_else(|| {
        format!(
            "failed to get parent directory for current binary: {}",
            current_exe.display()
        )
    })?;
    let profile_dir = deps_dir.parent().ok_or_else(|| {
        format!(
            "failed to get profile directory from binary path: {}",
            current_exe.display()
        )
    })?;
    build_model_worker_exe(profile_dir)?;

    let mut candidates = vec![
        profile_dir.join("rumoca-worker"),
        profile_dir.join("rumoca-worker.exe"),
    ];
    if let Ok(entries) = std::fs::read_dir(deps_dir) {
        for entry in entries.flatten() {
            let path = entry.path();
            if !path.is_file() {
                continue;
            }
            let file_name = entry.file_name();
            let file_name = file_name.to_string_lossy();
            if file_name.starts_with("rumoca-worker-") {
                candidates.push(path);
            }
        }
    }

    if let Some(candidate) = candidates.into_iter().find(|path| path.is_file()) {
        return Ok(candidate);
    }

    Err(format!(
        "failed to locate rumoca-worker binary; expected CARGO_BIN_EXE_rumoca-worker or a binary near {}",
        current_exe.display()
    ))
}

fn build_model_worker_exe(profile_dir: &Path) -> Result<(), String> {
    let cargo = std::env::var_os("CARGO")
        .map(PathBuf::from)
        .unwrap_or_else(|| PathBuf::from("cargo"));
    let mut command = Command::new(cargo);
    command
        .arg("build")
        .arg("-p")
        .arg("rumoca-worker")
        .arg("--bin")
        .arg("rumoca-worker");
    if profile_dir
        .file_name()
        .is_some_and(|name| name == std::ffi::OsStr::new("release"))
    {
        command.arg("--release");
    }
    let status = command
        .status()
        .map_err(|error| format!("failed to build rumoca-worker: {error}"))?;
    if status.success() {
        Ok(())
    } else {
        Err(format!(
            "failed to build rumoca-worker with status {status}"
        ))
    }
}

fn spawn_model_worker_message_reader(
    stdout: std::process::ChildStdout,
) -> mpsc::Receiver<Result<ModelWorkerControlMessage, String>> {
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        let reader = std::io::BufReader::new(stdout);
        for line in reader.lines() {
            let line = match line {
                Ok(line) => line,
                Err(error) => {
                    let _ = tx.send(Err(format!("failed to read model worker stdout: {error}")));
                    return;
                }
            };
            if line.trim().is_empty() {
                continue;
            }
            let message = serde_json::from_str::<ModelWorkerControlMessage>(&line)
                .map_err(|error| format!("failed to parse model worker message: {error}"));
            if tx.send(message).is_err() {
                return;
            }
        }
    });
    rx
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WorkerModelResult {
    pub model_name: String,
    pub phase_reached: String,
    pub error: Option<String>,
    pub error_code: Option<String>,
    pub num_states: Option<usize>,
    pub num_algebraics: Option<usize>,
    pub num_f_x: Option<usize>,
    pub balance: Option<i64>,
    pub is_balanced: Option<bool>,
    pub is_partial: Option<bool>,
    pub class_type: Option<String>,
    pub scalar_equations: Option<usize>,
    pub scalar_unknowns: Option<usize>,
    pub initial_equation_scalars: Option<usize>,
    pub initial_algorithm_scalars: Option<usize>,
    pub initial_balance_deficit_before: Option<i64>,
    pub initial_closure_used: Option<usize>,
    pub initial_balance_deficit_after: Option<i64>,
    pub initial_balance_ok: Option<bool>,
    pub compile_seconds: Option<f64>,
    pub instantiate_seconds: Option<f64>,
    pub typecheck_seconds: Option<f64>,
    pub flatten_seconds: Option<f64>,
    pub dae_seconds: Option<f64>,
    /// Whether this compile started from the source root's strict-compile
    /// resolution plan already constructed in this worker.
    pub strict_plan_warm: Option<bool>,
    /// One-time source-root load and plan construction cost of the worker that
    /// compiled this model, shared by all of that worker's models.
    pub worker_prepare_seconds: Option<f64>,
    /// Why the compiling worker could not build its resolution plan.
    pub strict_plan_error: Option<String>,
    pub compile_perf_profile_file: Option<String>,
    pub ir_ast_file: Option<String>,
    pub ir_flat_file: Option<String>,
    pub sim_status: Option<String>,
    pub sim_error: Option<String>,
    /// Stable SPEC_0008 code for `sim_error` (`EX0xx` for runtime failures,
    /// delegated `EL0xx`/`ES0xx` when the defect came from solve lowering or
    /// structural analysis). `None` for failures that are model behaviour
    /// rather than a compiler defect (timeout, `assert`, `terminate`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub sim_error_code: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub sim_error_span: Option<rumoca_core::Span>,
    pub ic_status: Option<String>,
    pub ic_error: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ic_error_span: Option<rumoca_core::Span>,
    pub ic_seconds: Option<f64>,
    pub sim_seconds: Option<f64>,
    pub sim_build_seconds: Option<f64>,
    pub ir_solve_seconds: Option<f64>,
    pub ir_solve_structural_dae_seconds: Option<f64>,
    pub ir_solve_lower_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tensor_family_bodies: Option<usize>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tensor_preserved_family_bodies: Option<usize>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tensor_scalarized_family_rows: Option<usize>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tensor_preservation_percent: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub tensor_preservation_error: Option<String>,
    pub sim_backend_build_seconds: Option<f64>,
    /// The model's own `terminate`, when it ended the run before the stop
    /// time. Such a run is a success (`sim_ok`); this says how it ended.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub sim_termination: Option<rumoca_sim::sim_trace_compare::TraceTermination>,
    pub sim_run_seconds: Option<f64>,
    pub sim_wall_seconds: Option<f64>,
    pub sim_trace_file: Option<String>,
    pub sim_perf_profile_file: Option<String>,
    pub sim_trace_error: Option<String>,
    /// The worst projection fallback rate of the run's blocks over the
    /// policy rate (SPEC_0044 ME-PROJ-003); absent when none exceeded it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub projection_fallback_rate: Option<f64>,
    /// The run's fallback warnings behind `projection_fallback_rate`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub projection_fallback_detail: Option<String>,
    /// How the simulation integrated: its solver, tolerances, output points,
    /// and the accepted steps and located events it took. Absent when no
    /// simulation completed.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub sim_settings: Option<WorkerSimSettings>,
    /// Single-program sharings whose shared-value proof failed while this
    /// model was simulated (each ran unshared); absent when none failed.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub shared_value_proof_failures: Option<u64>,
    /// Relation settles kept on a coordinate surface (SPEC_0044 ME-EVENT-008),
    /// summed over roots; absent when none.
    pub relation_surface_settles: Option<u64>,
    /// Compile requests the execution backend declined while this model was
    /// prepared and simulated, each with its reason and count; the run took
    /// another path for every one.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub native_declines: Vec<rumoca_sim::SimNativeDecline>,
    /// The start solves repeated because a discrete value had moved, and which
    /// values had; absent when the start was solved once.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub repeated_start_solves: Option<rumoca_sim::RepeatedStartSolves>,
    pub ir_dae_file: Option<String>,
    pub ir_solve_file: Option<String>,
    pub ir_solve_error: Option<String>,
    /// Stable SPEC_0008 code for `ir_solve_error` (`EL0xx`/`ES0xx`). `None` when
    /// the solve stage failed for a non-diagnostic reason such as an artifact
    /// write error.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ir_solve_error_code: Option<String>,
    pub timeout_phase: Option<WorkerProgressPhase>,
    pub timeout_seconds: Option<f64>,
    /// Component breakdown for an unbalanced (ED001) ToDae failure, so the MSL
    /// harness can triage a balance cohort without recompiling.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub balance_detail: Option<Box<rumoca_compile::analysis::BalanceDetail>>,
    /// Pipeline phase the failing attempt stopped in, as a typed enum rather
    /// than the free-form `phase_reached` string. `None` for a successful
    /// attempt.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub failure_phase: Option<WorkerProgressPhase>,
    /// Typed failure family, minted from producer knowledge (the compile phase,
    /// the `SimError` variant, or the `SimFailureStage` the failing path
    /// recorded) — never from the rendered message. `None` for a successful
    /// attempt.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub failure_bucket: Option<ModelFailureBucket>,
    /// Owner of [`Self::failure_bucket`], carried so report tooling can group by
    /// owner without linking this crate.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub owner_category: Option<ModelFailureOwner>,
    /// The SPEC_0008 code that identifies the classified failure, selected from
    /// the stage-specific code fields so consumers have one field to read.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub failure_error_code: Option<String>,
    /// Every reducer the state selections of this model ran, one line each in
    /// the order they ended: which selection, its place in the chain, why it
    /// ran, how it ended, the lane that decided it, its rounds and steps
    /// (`rumoca_phase_solve::SelectionStep`), and its seconds.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub selection_trace: Vec<String>,
}

/// The integration settings and work of one simulation, recorded so a speed
/// report can state what each tool was asked to compute (SPEC_0025).
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct WorkerSimSettings {
    /// The engine admitted by the component that actually ran. Historical
    /// rows without a receipt stay unrecorded; solver choice is not an engine.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub execution: Option<rumoca_sim::SimExecutionReceipt>,
    /// The requested solver family (`auto`, `bdf`, or `rk`).
    pub requested_solver: String,
    /// The integration method that actually ran, including `rk45+bdf`
    /// when Auto used both methods during the run.
    pub integrator: String,
    pub rtol: f64,
    pub atol: f64,
    /// Output grid intervals by the OMC rule ([`msl_output_intervals`]); the
    /// grid has one more point.
    pub output_intervals: Option<usize>,
    /// Recorded output points, including both end points.
    pub output_points: usize,
    /// Accepted integration steps.
    pub steps: u64,
    /// Located state and time events.
    pub events: u64,
}

impl WorkerSimSettings {
    /// The settings `options` asked for and the work `counts` recorded while
    /// producing `result`.
    #[must_use]
    pub fn recorded(
        options: &rumoca_sim::SimOptions,
        result: &rumoca_sim::SimResult,
        counts: rumoca_sim::HotpathStatsSnapshot,
    ) -> Self {
        let solver = match options.solver_mode {
            rumoca_sim::SimSolverMode::Auto => "auto",
            rumoca_sim::SimSolverMode::Bdf => "bdf",
            rumoca_sim::SimSolverMode::RkLike => "rk",
            rumoca_sim::SimSolverMode::VelImplicit => "velimplicit",
            rumoca_sim::SimSolverMode::FixedStep => "fixed-step",
        };
        let span = (options.t_end - options.t_start).abs();
        Self {
            execution: None,
            requested_solver: solver.to_string(),
            integrator: counts.integrator.unwrap_or("not recorded").to_string(),
            output_intervals: options.dt.map(|dt| (span / dt).round() as usize),
            rtol: options.rtol,
            atol: options.atol,
            output_points: result.times.len(),
            steps: counts.solver_steps,
            events: counts.root_hits,
        }
    }
}

impl WorkerModelResult {
    /// Record the run's worst projection fallback rate over the policy rate,
    /// and its warnings, on the row (SPEC_0044 ME-PROJ-003).
    pub fn record_projection_fallbacks(&mut self, report: &rumoca_sim::ProjectionFallbackReport) {
        let mut worst: Option<f64> = None;
        for (_, counts) in report.over_threshold() {
            worst = Some(worst.map_or(counts.rate(), |rate| rate.max(counts.rate())));
        }
        self.projection_fallback_rate = worst;
        let surfaces = report.relation_surface_total();
        self.relation_surface_settles = (surfaces > 0).then_some(surfaces);
        let sliding = report.sliding_mode_total();
        self.projection_fallback_detail =
            (worst.is_some() || surfaces > 0 || sliding > 0).then(|| report.warnings().join("; "));
    }

    pub fn phase_failure(
        model_name: String,
        phase_reached: impl Into<String>,
        error: impl Into<String>,
        error_code: Option<String>,
    ) -> Self {
        Self {
            model_name,
            phase_reached: phase_reached.into(),
            error: Some(error.into()),
            error_code,
            num_states: None,
            num_algebraics: None,
            num_f_x: None,
            balance: None,
            is_balanced: None,
            is_partial: None,
            class_type: None,
            scalar_equations: None,
            scalar_unknowns: None,
            initial_equation_scalars: None,
            initial_algorithm_scalars: None,
            initial_balance_deficit_before: None,
            initial_closure_used: None,
            initial_balance_deficit_after: None,
            initial_balance_ok: None,
            compile_seconds: None,
            instantiate_seconds: None,
            typecheck_seconds: None,
            flatten_seconds: None,
            dae_seconds: None,
            strict_plan_warm: None,
            worker_prepare_seconds: None,
            strict_plan_error: None,
            compile_perf_profile_file: None,
            ir_ast_file: None,
            ir_flat_file: None,
            sim_status: None,
            sim_error: None,
            sim_error_code: None,
            sim_error_span: None,
            ic_status: None,
            ic_error: None,
            ic_error_span: None,
            ic_seconds: None,
            sim_seconds: None,
            sim_build_seconds: None,
            ir_solve_seconds: None,
            ir_solve_structural_dae_seconds: None,
            ir_solve_lower_seconds: None,
            tensor_family_bodies: None,
            tensor_preserved_family_bodies: None,
            tensor_scalarized_family_rows: None,
            tensor_preservation_percent: None,
            tensor_preservation_error: None,
            sim_backend_build_seconds: None,
            sim_termination: None,
            sim_run_seconds: None,
            sim_wall_seconds: None,
            sim_trace_file: None,
            sim_perf_profile_file: None,
            sim_trace_error: None,
            projection_fallback_rate: None,
            projection_fallback_detail: None,
            sim_settings: None,
            shared_value_proof_failures: None,
            relation_surface_settles: None,
            native_declines: Vec::new(),
            repeated_start_solves: None,
            ir_dae_file: None,
            ir_solve_file: None,
            ir_solve_error: None,
            ir_solve_error_code: None,
            timeout_phase: None,
            timeout_seconds: None,
            balance_detail: None,
            failure_phase: None,
            failure_bucket: None,
            owner_category: None,
            failure_error_code: None,
            selection_trace: Vec::new(),
        }
    }

    /// Record the typed classification for this attempt, deriving the owner from
    /// the bucket so the two fields can never disagree.
    pub fn set_failure_classification(
        &mut self,
        classification: ModelFailureClassification,
        error_code: Option<String>,
    ) {
        self.failure_phase = Some(classification.phase);
        self.failure_bucket = Some(classification.bucket);
        self.owner_category = Some(classification.owner_category);
        self.failure_error_code = error_code;
    }
}

pub fn read_model_worker_request_file(
    path: &std::path::Path,
) -> Result<ModelWorkerRequest, String> {
    read_json_file(path)
}

pub fn write_model_worker_request_file(
    path: &std::path::Path,
    request: &ModelWorkerRequest,
) -> Result<(), String> {
    write_json_file(path, request)
}

pub fn read_model_worker_response_file(
    path: &std::path::Path,
) -> Result<ModelWorkerResponse, String> {
    read_json_file(path)
}

pub fn write_model_worker_response_file(
    path: &std::path::Path,
    response: &ModelWorkerResponse,
) -> Result<(), String> {
    write_json_file(path, response)
}

struct WorkerProgressState {
    active_phase: Option<WorkerProgressPhase>,
    seen_progress: bool,
}

fn worker_progress_state(progress_jsonl: &Path) -> WorkerProgressState {
    let Ok(raw) = std::fs::read_to_string(progress_jsonl) else {
        return WorkerProgressState {
            active_phase: None,
            seen_progress: false,
        };
    };
    let mut active = None;
    let mut seen_progress = false;
    for line in raw.lines().filter(|line| !line.trim().is_empty()) {
        let Ok(event) = serde_json::from_str::<WorkerProgressEvent>(line) else {
            continue;
        };
        seen_progress = true;
        match event.event {
            WorkerProgressEventKind::Started => active = Some(event.phase),
            WorkerProgressEventKind::Completed => active = None,
            WorkerProgressEventKind::Failed => active = Some(event.phase),
            WorkerProgressEventKind::Snapshot => {}
        }
    }
    WorkerProgressState {
        active_phase: active,
        seen_progress,
    }
}

fn read_json_file<T: DeserializeOwned>(path: &std::path::Path) -> Result<T, String> {
    let file = std::fs::File::open(path)
        .map_err(|error| format!("failed to open JSON file '{}': {error}", path.display()))?;
    serde_json::from_reader(file)
        .map_err(|error| format!("failed to parse JSON file '{}': {error}", path.display()))
}

fn write_json_file<T: Serialize>(path: &std::path::Path, value: &T) -> Result<(), String> {
    if let Some(parent) = path.parent() {
        std::fs::create_dir_all(parent).map_err(|error| {
            format!(
                "failed to create JSON parent directory '{}': {error}",
                parent.display()
            )
        })?;
    }
    let file = std::fs::File::create(path)
        .map_err(|error| format!("failed to create JSON file '{}': {error}", path.display()))?;
    serde_json::to_writer_pretty(file, value)
        .map_err(|error| format!("failed to write JSON file '{}': {error}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A progress log as a worker killed inside its second reducer leaves it.
    fn killed_in_second_reducer(path: &Path) {
        let event = |elapsed_secs, phase, event, selection: Option<&str>| WorkerProgressEvent {
            model_name: "M".to_owned(),
            phase,
            event,
            elapsed_secs,
            memory: None,
            selection: selection.map(str::to_owned),
        };
        let snapshot = WorkerProgressEventKind::Snapshot;
        let events = [
            event(
                0.5,
                WorkerProgressPhase::Solve,
                WorkerProgressEventKind::Started,
                None,
            ),
            event(
                1.0,
                WorkerProgressPhase::Solve,
                snapshot,
                Some("started selection=1 reducer=1 cause=source"),
            ),
            event(
                3.0,
                WorkerProgressPhase::Solve,
                snapshot,
                Some(
                    "selection=1 reducer=1 cause=source outcome=singular lane=holonomic \
                     direct_rounds=3 direct_steps=2 holonomic_rounds=1 holonomic_steps=0 \
                     seconds=2.000",
                ),
            ),
            event(
                3.5,
                WorkerProgressPhase::Solve,
                snapshot,
                Some("started selection=1 reducer=2 cause=inert_states_demoted"),
            ),
            event(4.0, WorkerProgressPhase::Memory, snapshot, None),
        ];
        let text = events
            .iter()
            .map(|event| serde_json::to_string(event).unwrap() + "\n")
            .collect::<String>();
        std::fs::write(path, text).unwrap();
    }

    #[test]
    fn a_killed_worker_shows_the_reducers_it_finished_and_the_one_it_was_in() {
        let dir = std::env::temp_dir().join(format!("rumoca-worker-trace-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join("progress.jsonl");
        killed_in_second_reducer(&path);
        let finished = "selection=1 reducer=1 cause=source outcome=singular lane=holonomic \
                        direct_rounds=3 direct_steps=2 holonomic_rounds=1 holonomic_steps=0 \
                        seconds=2.000";
        assert_eq!(
            selection_trace_from_progress(&path, Some(10.0)),
            [
                finished.to_owned(),
                "selection=1 reducer=2 cause=inert_states_demoted outcome=unfinished \
                 seconds=6.500"
                    .to_owned(),
            ]
        );
        assert_eq!(
            selection_trace_from_progress(&path, None)[1],
            "selection=1 reducer=2 cause=inert_states_demoted outcome=unfinished seconds=0.500",
            "without a known end, the last event ends it"
        );
        // The selection lines are snapshots: phase tracking still sees Solve
        // as the phase the worker was killed in.
        assert_eq!(
            worker_progress_state(&path).active_phase,
            Some(WorkerProgressPhase::Solve)
        );
        std::fs::remove_dir_all(&dir).unwrap();
        assert!(selection_trace_from_progress(&path, Some(1.0)).is_empty());
    }

    #[test]
    fn simulation_settings_preserve_recorded_engine_and_old_missing_metadata() {
        let old = serde_json::json!({
            "requested_solver":"auto", "integrator":"bdf", "rtol":1e-6, "atol":1e-6,
            "output_intervals":500, "output_points":501, "steps":3, "events":0,
        });
        let mut settings: WorkerSimSettings = serde_json::from_value(old).unwrap();
        assert_eq!(settings.execution, None);
        let receipt = rumoca_sim::SimExecutionReceipt::admission(
            rumoca_sim::SimExecutionPolicy::NativeRequired,
            1,
            0,
            rumoca_sim::SimExecutionEngine::Cranelift,
        );
        settings.execution = Some(receipt.clone());
        let wire = serde_json::to_value(&settings).unwrap();
        assert_eq!(wire["execution"]["engine"], "cranelift");
        let recovered: WorkerSimSettings = serde_json::from_value(wire).unwrap();
        assert_eq!(recovered.execution, Some(receipt));
    }

    #[test]
    fn projection_fallbacks_record_the_worst_rate_over_the_policy_rate() {
        let counts = |calls, fallback_calls| rumoca_sim::ProjectionFallbackCounts {
            rows: 3,
            calls,
            fallback_calls,
            fallbacks: [fallback_calls, 0, 0, 0, 0, 0],
            ..Default::default()
        };
        let mut report = rumoca_sim::ProjectionFallbackReport::default();
        report
            .sites
            .insert(rumoca_sim::ProjectionSite::Block(0), counts(40, 2));
        let mut row = WorkerModelResult::phase_failure("M".to_string(), "sim", "", None);
        row.record_projection_fallbacks(&report);
        assert_eq!(row.projection_fallback_rate, None);
        assert_eq!(row.projection_fallback_detail, None);

        report
            .sites
            .insert(rumoca_sim::ProjectionSite::Block(1), counts(40, 10));
        report
            .sites
            .insert(rumoca_sim::ProjectionSite::Block(2), counts(40, 20));
        row.record_projection_fallbacks(&report);
        assert_eq!(row.projection_fallback_rate, Some(0.5));
        let detail = row.projection_fallback_detail.expect("fallback detail");
        assert!(detail.contains("projection block 1 (3 rows)"), "{detail}");
        assert!(detail.contains("projection block 2 (3 rows)"), "{detail}");
        assert!(!detail.contains("projection block 0"), "{detail}");
    }

    #[test]
    fn cpu_core_plan_has_one_entry_per_worker() {
        assert_eq!(cpu_core_plan(0), Vec::<Option<usize>>::new());
        assert_eq!(cpu_core_plan(3).len(), 3);
    }

    #[test]
    fn msl_output_grid_is_invariant_under_time_scaling() {
        let ordinary = msl_sim_output_dt(0.0, 1.0, None, 500).expect("ordinary output grid");
        let short = msl_sim_output_dt(0.0, 1.0e-7, None, 500).expect("short output grid");

        assert!(((short / ordinary) - 1.0e-7).abs() <= 2.0 * f64::EPSILON * 1.0e-7);
        assert!((short - 2.0e-10).abs() <= f64::EPSILON * 2.0e-10);
    }

    #[test]
    fn explicit_experiment_interval_owns_the_msl_output_grid() {
        assert_eq!(
            msl_output_intervals(0.0, 1.0e-7, Some(2.5e-10), 500),
            Some(400)
        );
        let dt = msl_sim_output_dt(0.0, 1.0e-7, Some(2.5e-10), 500).expect("grid");
        assert!((dt - 2.5e-10).abs() <= 4.0 * f64::EPSILON * 2.5e-10);
    }

    /// OMC's rule: an annotated `Interval` divides the span into the nearest
    /// count (a span that is not a float multiple of it still rounds), and an
    /// unannotated model takes 500 intervals, whatever its span.
    #[test]
    fn msl_output_intervals_follow_the_omc_rule() {
        assert_eq!(msl_output_intervals(0.0, 1.5, Some(0.001), 500), Some(1500));
        assert_eq!(msl_output_intervals(0.0, 1.5, None, 500), Some(500));
        assert_eq!(msl_output_intervals(0.0, 0.0, None, 500), None);
    }

    #[test]
    fn model_worker_timeout_grace_is_scoped_to_simulation() {
        let timeouts = ModelWorkerPhaseTimeouts::new(10.0, 14.0);
        assert_eq!(
            timeouts.timeout_secs_for(Some(WorkerProgressPhase::Flatten)),
            10.0
        );
        assert_eq!(
            timeouts.timeout_secs_for(Some(WorkerProgressPhase::Sim)),
            14.0
        );
        assert_eq!(timeouts.timeout_secs_for(None), 10.0);
    }

    /// The daemon is started with the subnormal flush only when asked.
    #[test]
    fn the_daemon_is_started_with_the_flush_only_when_asked() {
        let args = |flush| {
            daemon_command(Path::new("w"), Path::new("root"), None, 512, flush)
                .get_args()
                .map(|arg| arg.to_string_lossy().into_owned())
                .collect::<Vec<_>>()
        };
        assert!(!args(false).iter().any(|arg| arg == "--flush-subnormals"));
        assert_eq!(
            args(true)
                .iter()
                .filter(|arg| *arg == "--flush-subnormals")
                .count(),
            1
        );
    }

    #[test]
    fn a_raised_stage_alone_gets_the_raised_budget() {
        let timeouts = ModelWorkerPhaseTimeouts::new(10.0, 14.0)
            .with_raised(WorkerProgressPhase::Solve, 30.0)
            .unwrap();
        assert_eq!(
            timeouts.timeout_secs_for(Some(WorkerProgressPhase::Solve)),
            30.0
        );
        assert_eq!(
            timeouts.timeout_secs_for(Some(WorkerProgressPhase::Flatten)),
            10.0
        );
        assert_eq!(
            timeouts.timeout_secs_for(Some(WorkerProgressPhase::Sim)),
            14.0
        );
        assert_eq!(timeouts.timeout_secs_for(None), 10.0);
        let sim = ModelWorkerPhaseTimeouts::new(10.0, 14.0)
            .with_raised(WorkerProgressPhase::Sim, 42.0)
            .unwrap();
        assert_eq!(sim.timeout_secs_for(Some(WorkerProgressPhase::Sim)), 42.0);
        assert_eq!(sim.timeout_secs_for(Some(WorkerProgressPhase::Solve)), 10.0);
        // Never below the stage's own budget.
        let base = ModelWorkerPhaseTimeouts::new(10.0, 14.0);
        assert!(base.with_raised(WorkerProgressPhase::Solve, 9.0).is_err());
        assert!(base.with_raised(WorkerProgressPhase::Sim, 13.0).is_err());
        assert!(
            base.with_raised(WorkerProgressPhase::Solve, f64::NAN)
                .is_err()
        );
        assert!(base.with_raised(WorkerProgressPhase::Solve, 10.0).is_ok());
    }
}
