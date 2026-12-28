//! Persistent OMC interactive (ZeroMQ) session.
//!
//! This is the OMC analogue of rumoca's `ModelWorkerDaemon`
//! (`crates/rumoca-worker`): a long-lived `omc` process that loads the MSL
//! once on startup and then services many per-model `simulate(...)` requests
//! over a ZeroMQ REQ/REP channel. A dedicated worker thread owns one session
//! and reuses it across the models it pulls from the shared work queue. When a
//! request exceeds its budget the REQ socket is left in an unusable state, so
//! the caller kills and respawns the session (reloading the MSL) exactly like
//! the rumoca daemon restarts on a hung model.
//!
//! Compared to cold per-model `omc <script.mos>` invocations this amortizes the
//! multi-second MSL parse across every model a worker handles, which is the
//! same win the rumoca warm worker provides.

use anyhow::{Context, Result, anyhow, bail};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

use super::super::common::apply_omc_thread_env;
use super::simulation_result::FreshResultFile;

/// Poll interval while waiting for the OMC ZeroMQ port file to appear.
const PORT_FILE_POLL: Duration = Duration::from_millis(20);

/// Per-model phase seconds self-reported by OMC's `SimulationResult` record
/// (`timeFrontend` ... `timeTotal`). These are OMC's own internal phase timers,
/// so the speed report can compare like with like: compiler work is frontend
/// through templates, `compile` is the C toolchain, `simulation` the run.
#[derive(Debug, Clone, Default, PartialEq, serde::Serialize, serde::Deserialize)]
pub(super) struct OmcPhaseSeconds {
    pub(super) frontend: Option<f64>,
    pub(super) backend: Option<f64>,
    pub(super) sim_code: Option<f64>,
    pub(super) templates: Option<f64>,
    pub(super) compile: Option<f64>,
    pub(super) simulation: Option<f64>,
    pub(super) total: Option<f64>,
}

/// The integration settings OMC reports in `simulationOptions`.
#[derive(Debug, Clone, Default, PartialEq, serde::Serialize, serde::Deserialize)]
pub(super) struct OmcSimSettings {
    #[serde(default)]
    pub(super) cflags: Option<String>,
    #[serde(default)]
    pub(super) simflags: Option<String>,
    pub(super) method: Option<String>,
    pub(super) tolerance: Option<f64>,
    pub(super) number_of_intervals: Option<u64>,
    pub(super) start_time: Option<f64>,
    pub(super) stop_time: Option<f64>,
}

impl OmcSimSettings {
    /// Nominal coordinates of the reported experiment. Event samples do
    /// not contribute to the interval count.
    pub(super) fn output_grid(&self, available: usize) -> Result<impl Iterator<Item = f64>> {
        let (start, stop) = self
            .start_time
            .zip(self.stop_time)
            .context("missing horizon")?;
        let n = self.number_of_intervals.context("missing interval count")?;
        if !start.is_finite() || !stop.is_finite() || start >= stop || !(stop - start).is_finite() {
            bail!("invalid OMC output horizon");
        }
        if n == 0 || n >= available as u64 {
            bail!("insufficient samples for the requested OMC grid");
        }
        Ok((0..=n).map(move |i| {
            if i == n {
                stop
            } else {
                start + (stop - start) * (i as f64 / n as f64)
            }
        }))
    }
}

/// Outcome of a single `simulate(...)` request inside a session.
#[derive(Debug, Clone)]
pub(super) struct OmcSimOutcome {
    pub(super) result_file: Option<String>,
    pub(super) fresh_result: Option<FreshResultFile>,
    pub(super) raw_reply: String,
    pub(super) messages: String,
    pub(super) error: String,
    pub(super) timing: OmcPhaseSeconds,
    pub(super) settings: OmcSimSettings,
}

/// Why an evaluation did not return a usable reply.
#[derive(Debug)]
pub(super) enum OmcEvalError {
    /// The reply did not arrive within the budget; the socket is now unusable
    /// and the session must be killed and respawned.
    Timeout,
    /// Transport-level failure (socket closed, process died, encoding error).
    Io(anyhow::Error),
}

impl std::fmt::Display for OmcEvalError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            OmcEvalError::Timeout => write!(f, "omc request timed out"),
            OmcEvalError::Io(error) => write!(f, "omc request failed: {error}"),
        }
    }
}

/// A warm, reusable OMC interactive session.
pub(super) struct OmcSession {
    child: Child,
    socket: zmq::Socket,
    // The context must outlive the socket; keep it owned by the session.
    _ctx: zmq::Context,
    port_file: PathBuf,
    work_dir: PathBuf,
}

pub(super) fn simulation_options(stop_time: f64, use_experiment_stop_time: bool) -> String {
    if use_experiment_stop_time {
        String::new()
    } else {
        format!(", stopTime={stop_time}")
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum OutputFormat {
    Csv,
    Mat,
}

impl OutputFormat {
    fn extension(self) -> &'static str {
        match self {
            Self::Csv => "csv",
            Self::Mat => "mat",
        }
    }

    pub(super) fn expression(self, model: &str, options: &str, prefix: &str) -> String {
        let format = self.extension();
        format!(r#"simulate({model}{options}, outputFormat="{format}", fileNamePrefix="{prefix}")"#)
    }
}

impl OmcSession {
    /// Spawn an `omc --interactive=zmq` process, connect to it, and load the MSL
    /// once. `msl_load_exprs` are evaluated in order (e.g. `loadFile("...")`);
    /// the session is refused unless its `ModelicaServices` is `services_package`.
    pub(super) fn spawn(
        work_dir: &Path,
        msl_load_exprs: &[String],
        services_package: &Path,
        omc_threads: usize,
        startup_timeout: Duration,
        load_timeout: Duration,
    ) -> Result<Self> {
        let suffix = unique_session_suffix();
        std::fs::create_dir_all(work_dir).with_context(|| {
            format!(
                "failed to create omc session work dir '{}'",
                work_dir.display()
            )
        })?;

        let mut command = Command::new("omc");
        command
            .arg("--interactive=zmq")
            .arg(format!("-z={suffix}"))
            .arg("--locale=C");
        apply_omc_thread_env(&mut command, omc_threads);
        // Keep the port file and any scratch output inside our work dir so
        // concurrent worker sessions never collide on the default $TMPDIR file.
        command
            .env("TMPDIR", work_dir)
            .current_dir(work_dir)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null());
        // Put omc in its own process group so that on kill we can also reap the
        // separate simulation executables `simulate(...)` spawns — otherwise a
        // model whose integration hangs leaves a grandchild pegging a CPU core
        // after we kill the omc parent.
        #[cfg(unix)]
        std::os::unix::process::CommandExt::process_group(&mut command, 0);
        let ctx = zmq::Context::new();
        let socket = ctx
            .socket(zmq::REQ)
            .context("failed to create omc zmq REQ socket")?;
        // LINGER=0 so dropping a hung socket does not block process teardown.
        socket.set_linger(0)?;
        let mut child = command
            .spawn()
            .context("failed to spawn omc interactive session")?;

        let port_file = match connect_port_file(&socket, work_dir, &suffix, startup_timeout) {
            Ok(path) => path,
            Err(error) => {
                kill_omc_process(&mut child);
                if let Some(path) = find_port_file(work_dir, &format!("port.{suffix}")) {
                    let _ = std::fs::remove_file(path);
                }
                return Err(error);
            }
        };

        let mut session = OmcSession {
            child,
            socket,
            _ctx: ctx,
            port_file,
            work_dir: work_dir.to_path_buf(),
        };

        for expr in msl_load_exprs {
            let expr = expr.trim().trim_end_matches(';');
            session.eval(expr, load_timeout).map_err(|error| {
                anyhow!("failed to load MSL into omc session ({expr}): {error}")
            })?;
        }
        let source = session
            .eval("getSourceFile(ModelicaServices)", load_timeout)
            .map_err(|error| {
                anyhow!("failed to query the omc session ModelicaServices: {error}")
            })?;
        require_services_source(&source, services_package)?;
        // Drain any accumulated load-time diagnostics so they do not leak into
        // the first model's error string.
        let _ = session.eval("getErrorString()", load_timeout);
        Ok(session)
    }

    /// Evaluate a single OMC expression, waiting at most `timeout` for the reply.
    pub(super) fn eval(&mut self, expr: &str, timeout: Duration) -> Result<String, OmcEvalError> {
        let millis = i32::try_from(timeout.as_millis().max(1)).unwrap_or(i32::MAX);
        self.socket
            .set_rcvtimeo(millis)
            .map_err(|error| OmcEvalError::Io(anyhow!("set_rcvtimeo failed: {error}")))?;
        self.socket
            .send(expr, 0)
            .map_err(|error| OmcEvalError::Io(anyhow!("send failed: {error}")))?;
        match self.socket.recv_string(0) {
            Ok(Ok(reply)) => Ok(reply),
            Ok(Err(_)) => Err(OmcEvalError::Io(anyhow!("omc reply was not valid utf-8"))),
            Err(zmq::Error::EAGAIN) => Err(OmcEvalError::Timeout),
            Err(error) => Err(OmcEvalError::Io(anyhow!("recv failed: {error}"))),
        }
    }

    /// Simulate one model. Returns the parsed outcome, or `OmcEvalError::Timeout`
    /// if the request exceeded `sim_timeout` (caller should respawn the session).
    pub(super) fn simulate_model(
        &mut self,
        model: &str,
        stop_time: f64,
        use_experiment_stop_time: bool,
        sim_timeout: Duration,
    ) -> Result<OmcSimOutcome, OmcEvalError> {
        let options = simulation_options(stop_time, use_experiment_stop_time);
        self.simulate_with_options(model, &options, model, OutputFormat::Csv, sim_timeout)
    }

    /// Simulate one model with extra `simulate(...)` arguments (`options`,
    /// each with a leading comma). Bind freshness to the requested output.
    pub(super) fn simulate_with_options(
        &mut self,
        model: &str,
        options: &str,
        file_prefix: &str,
        format: OutputFormat,
        sim_timeout: Duration,
    ) -> Result<OmcSimOutcome, OmcEvalError> {
        let expr = format.expression(model, options, file_prefix);
        let expected_result = self
            .work_dir
            .join(format!("{file_prefix}_res.{}", format.extension()));
        let prior_result = FreshResultFile::snapshot(&expected_result);
        let record = self.eval(&expr, sim_timeout)?;
        let error = match self.eval("getErrorString()", Duration::from_secs(10)) {
            Ok(text) => unquote_omc_string(text.trim()),
            Err(OmcEvalError::Timeout) => return Err(OmcEvalError::Timeout),
            Err(other) => return Err(other),
        };
        Ok(FreshResultFile::from_request(
            &expected_result,
            prior_result,
            &record,
            error,
        ))
    }

    /// Kill the underlying process. Used before respawning after a hang.
    pub(super) fn kill(&mut self) {
        kill_omc_process(&mut self.child);
        let _ = std::fs::remove_file(&self.port_file);
    }
}

impl Drop for OmcSession {
    fn drop(&mut self) {
        // Best-effort graceful quit, then ensure the process group is gone
        // (omc + any simulation executables it spawned). A process that
        // answered the quit is given a moment to exit by itself first, so
        // its exit handlers finish before the group is killed; a coverage
        // build writes its profile there, and a kill in the middle of that
        // write leaves a corrupt profile.
        if self.eval("quit()", Duration::from_millis(500)).is_ok() {
            wait_for_exit_without_reaping(&self.child, QUIT_EXIT_GRACE);
        }
        self.kill();
    }
}

/// How long a process that answered `quit()` gets to exit by itself.
const QUIT_EXIT_GRACE: Duration = Duration::from_secs(2);

/// Wait up to `grace` for `child` to exit, leaving it unreaped so its process
/// id (and with it the process group id) cannot be reused before the group is
/// killed.
#[cfg(target_os = "linux")]
fn wait_for_exit_without_reaping(child: &Child, grace: Duration) {
    use nix::sys::wait::{Id, WaitPidFlag, WaitStatus, waitid};
    let Ok(pid) = i32::try_from(child.id()) else {
        return;
    };
    let flags = WaitPidFlag::WEXITED | WaitPidFlag::WNOWAIT | WaitPidFlag::WNOHANG;
    let deadline = Instant::now() + grace;
    while Instant::now() < deadline {
        match waitid(Id::Pid(nix::unistd::Pid::from_raw(pid)), flags) {
            Ok(WaitStatus::StillAlive) => std::thread::sleep(Duration::from_millis(10)),
            _ => return,
        }
    }
}

#[cfg(not(target_os = "linux"))]
fn wait_for_exit_without_reaping(_child: &Child, _grace: Duration) {}

/// The owned child is also the process-group leader, including during startup.
fn kill_omc_process(child: &mut Child) {
    #[cfg(unix)]
    if let Ok(pid) = i32::try_from(child.id()) {
        let _ = nix::sys::signal::killpg(
            nix::unistd::Pid::from_raw(pid),
            nix::sys::signal::Signal::SIGKILL,
        );
    }
    let _ = child.kill();
    let _ = child.wait();
}

fn connect_port_file(
    socket: &zmq::Socket,
    work_dir: &Path,
    suffix: &str,
    timeout: Duration,
) -> Result<PathBuf> {
    let port_file = wait_for_port_file(work_dir, suffix, timeout).ok_or_else(|| {
        anyhow!(
            "omc session port file for suffix '{suffix}' was not populated within {:.1}s",
            timeout.as_secs_f64()
        )
    })?;
    let endpoint = std::fs::read_to_string(&port_file)
        .with_context(|| format!("failed to read omc port file '{}'", port_file.display()))?;
    let endpoint = endpoint.trim();
    socket
        .connect(endpoint)
        .with_context(|| format!("failed to connect to omc endpoint '{endpoint}'"))?;
    Ok(port_file)
}

fn unique_session_suffix() -> String {
    use std::sync::atomic::{AtomicU64, Ordering};
    static COUNTER: AtomicU64 = AtomicU64::new(0);
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_nanos())
        .unwrap_or(0);
    let seq = COUNTER.fetch_add(1, Ordering::Relaxed);
    format!("rumoca_{}_{seq}_{nanos}", std::process::id())
}

/// OMC writes its port file as `openmodelica.<user>.port.<suffix>` in `$TMPDIR`.
/// We point `$TMPDIR` at `work_dir`, so look there and match on the suffix to
/// avoid depending on the resolved user name.
fn wait_for_port_file(work_dir: &Path, suffix: &str, timeout: Duration) -> Option<PathBuf> {
    let deadline = Instant::now() + timeout;
    let needle = format!("port.{suffix}");
    loop {
        // OMC creates this file before fputs/fclose publishes the endpoint.
        // Existence alone can expose the empty file between those operations.
        if let Some(path) = find_port_file(work_dir, &needle)
            && std::fs::metadata(&path).is_ok_and(|metadata| metadata.len() > 0)
        {
            return Some(path);
        }
        if Instant::now() >= deadline {
            return None;
        }
        std::thread::sleep(PORT_FILE_POLL);
    }
}

fn find_port_file(work_dir: &Path, needle: &str) -> Option<PathBuf> {
    let entries = std::fs::read_dir(work_dir).ok()?;
    entries.flatten().find_map(|entry| {
        let name = entry.file_name();
        let name = name.to_string_lossy();
        (name.starts_with("openmodelica.") && name.ends_with(needle)).then(|| entry.path())
    })
}

/// Strip the surrounding quotes OMC puts around string replies and unescape the
/// common `\n`/`\"` sequences.
/// Refuse a session whose `ModelicaServices` (the `getSourceFile` reply) is not
/// the pinned OpenModelica package: other services resolve resources
/// differently, so its references would not be OMC's.
fn require_services_source(reply: &str, services_package: &Path) -> Result<()> {
    let source = unquote_omc_string(reply);
    let expected = std::fs::canonicalize(services_package).with_context(|| {
        format!(
            "pinned ModelicaServices '{}' is not readable",
            services_package.display()
        )
    })?;
    // OMC reports the file it parsed, normalized its own way; compare files.
    if std::fs::canonicalize(&source).ok().as_deref() != Some(expected.as_path()) {
        bail!(
            "omc session loaded ModelicaServices from '{source}', not the pinned '{}'",
            expected.display()
        );
    }
    Ok(())
}

fn unquote_omc_string(text: &str) -> String {
    let trimmed = text.trim();
    let inner = trimmed
        .strip_prefix('"')
        .and_then(|rest| rest.strip_suffix('"'))
        .unwrap_or(trimmed);
    inner.replace("\\n", "\n").replace("\\\"", "\"")
}

pub(super) fn parse_sim_record(record: &str, error: String) -> OmcSimOutcome {
    OmcSimOutcome {
        fresh_result: None,
        raw_reply: record.to_string(),
        result_file: extract_record_string(record, "resultFile").filter(|value| !value.is_empty()),
        messages: extract_record_string(record, "messages").unwrap_or_default(),
        error,
        timing: OmcPhaseSeconds {
            frontend: extract_record_f64(record, "timeFrontend"),
            backend: extract_record_f64(record, "timeBackend"),
            sim_code: extract_record_f64(record, "timeSimCode"),
            templates: extract_record_f64(record, "timeTemplates"),
            compile: extract_record_f64(record, "timeCompile"),
            simulation: extract_record_f64(record, "timeSimulation"),
            total: extract_record_f64(record, "timeTotal"),
        },
        settings: extract_record_string(record, "simulationOptions")
            .map(|options| parse_simulation_options(&options))
            .unwrap_or_default(),
    }
}

/// The settings in OMC's `simulationOptions` string, a comma-separated list of
/// `key = value` pairs whose string values are single-quoted.
fn parse_simulation_options(options: &str) -> OmcSimSettings {
    let mut settings = OmcSimSettings::default();
    let mut rest = options;
    while let Some((key, after)) = rest.split_once('=') {
        let after = after.trim_start();
        let (value, next) = match after.strip_prefix('\'') {
            Some(quoted) => {
                let end = quoted.find('\'').unwrap_or(quoted.len());
                let next = quoted[end..].split_once(',').map_or("", |(_, next)| next);
                (&quoted[..end], next)
            }
            None => after.split_once(',').unwrap_or((after, "")),
        };
        let value = value.trim();
        match key.trim() {
            "method" => settings.method = Some(value.to_string()),
            "cflags" => settings.cflags = Some(value.to_string()),
            "simflags" => settings.simflags = Some(value.to_string()),
            "tolerance" => settings.tolerance = value.parse().ok(),
            "numberOfIntervals" => settings.number_of_intervals = value.parse().ok(),
            "startTime" => settings.start_time = value.parse().ok(),
            "stopTime" => settings.stop_time = value.parse().ok(),
            _ => {}
        }
        rest = next;
    }
    settings
}

/// Extract `field = "<value>"` from an OMC record reply.
fn extract_record_string(record: &str, field: &str) -> Option<String> {
    let key = format!("{field} =");
    let start = record.find(&key)? + key.len();
    let rest = record[start..].trim_start();
    let rest = rest.strip_prefix('"')?;
    let end = find_unescaped_quote(rest)?;
    Some(rest[..end].replace("\\\"", "\"").replace("\\n", "\n"))
}

fn find_unescaped_quote(text: &str) -> Option<usize> {
    let bytes = text.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        match bytes[i] {
            b'\\' => i += 2,
            b'"' => return Some(i),
            _ => i += 1,
        }
    }
    None
}

/// Extract `field = <number>` from an OMC record reply.
fn extract_record_f64(record: &str, field: &str) -> Option<f64> {
    let key = format!("{field} =");
    let start = record.find(&key)? + key.len();
    let rest = record[start..].trim_start();
    let token: String = rest
        .chars()
        .take_while(|c| c.is_ascii_digit() || matches!(c, '.' | '-' | '+' | 'e' | 'E'))
        .collect();
    token.parse::<f64>().ok().filter(|v| v.is_finite())
}

/// A session on a fake `omc`, for tests that drive the session's own
/// transport without OpenModelica: the same ZeroMQ REQ socket, answered by a
/// REP thread that replies to each request with `reply(request)`. A request
/// `reply` answers with `None` is left unanswered, as a hung `omc` leaves it.
/// The session's process is this test binary listing no tests, so the fake
/// runs wherever the tests do. The thread returns every request it received.
#[cfg(test)]
pub(super) fn fake_session(
    work_dir: &Path,
    reply: impl Fn(&str) -> Option<String> + Send + 'static,
) -> (OmcSession, std::thread::JoinHandle<Vec<String>>) {
    std::fs::create_dir_all(work_dir).expect("fake omc work dir");
    let ctx = zmq::Context::new();
    let server = ctx.socket(zmq::REP).expect("fake omc REP socket");
    server.set_linger(0).expect("fake omc linger");
    server
        .set_rcvtimeo(10_000)
        .expect("fake omc receive timeout");
    server.bind("tcp://127.0.0.1:*").expect("bind fake omc");
    let endpoint = server
        .get_last_endpoint()
        .expect("fake omc endpoint")
        .expect("utf-8 fake omc endpoint");
    let socket = ctx.socket(zmq::REQ).expect("fake omc REQ socket");
    socket.set_linger(0).expect("REQ linger");
    socket.connect(&endpoint).expect("connect to fake omc");
    let server = std::thread::spawn(move || {
        let mut requests = Vec::new();
        while let Ok(Ok(request)) = server.recv_string(0) {
            let quit = request == "quit()";
            let answer = if quit {
                Some("true".to_string())
            } else {
                reply(&request)
            };
            requests.push(request);
            let Some(answer) = answer else { break };
            if server.send(answer.as_str(), 0).is_err() || quit {
                break;
            }
        }
        requests
    });
    let child = Command::new(std::env::current_exe().expect("test binary"))
        .args(["--list", "--exact", "no test has this name"])
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .expect("fake omc process");
    let session = OmcSession {
        child,
        socket,
        _ctx: ctx,
        port_file: work_dir.join("openmodelica.fake.port"),
        work_dir: work_dir.to_path_buf(),
    };
    (session, server)
}

/// A fake `omc` reply (see [`fake_session`]) that finishes every
/// `simulate(...)`: it writes the request's `{fileNamePrefix}_res.csv` in
/// `work_dir`, a channel `u` over [0, 1], and replies with the record of a run
/// that finished with that result file. `getErrorString()` is answered with no
/// error, and any other request with `true`.
#[cfg(test)]
pub(super) fn finishing_omc(work_dir: &Path) -> impl Fn(&str) -> Option<String> + Send + 'static {
    let work_dir = work_dir.to_path_buf();
    move |request: &str| {
        if request == "getErrorString()" {
            return Some("\"\"".to_string());
        }
        let Some(prefix) = request
            .strip_prefix("simulate(")
            .and_then(|rest| rest.split("fileNamePrefix=\"").nth(1))
            .and_then(|rest| rest.split('"').next())
        else {
            return Some("true".to_string());
        };
        let tolerance = request
            .split_once(", tolerance=")
            .and_then(|(_, s)| s.split(',').next())
            .unwrap_or("1e-06");
        let result = work_dir.join(format!("{prefix}_res.csv"));
        std::fs::write(&result, "\"time\",\"u\"\n0,0\n0.5,1\n1,0\n").expect("fake result file");
        Some(format!(
            "record SimulationResult\n    resultFile = \"{}\",\n    \
             simulationOptions = \"startTime = 0.0, stopTime = 1.0, numberOfIntervals = 2, \
             tolerance = {tolerance}, method = 'dassl', fileNamePrefix = '{prefix}', options = '', \
             outputFormat = 'csv', variableFilter = '.*', cflags = '', simflags = ''\",\n    \
             messages = \"LOG_SUCCESS | info | The initialization finished successfully without homotopy method.\n\
             LOG_SUCCESS | info | The simulation finished successfully.\n\",\n    \
             timeFrontend = 0.01,\n    timeSimulation = 0.02,\n    timeTotal = 0.5\n\
             end SimulationResult;",
            result.display().to_string().replace('\\', "/")
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The request a session sends for one model is exactly the
    /// `simulate(...)` call with its options and file prefix, and the result
    /// file that same request wrote is the outcome's fresh result.
    #[test]
    fn a_request_reads_the_result_file_that_same_request_wrote() {
        let work = tempfile::tempdir().expect("work dir");
        let (mut session, server) = fake_session(work.path(), finishing_omc(work.path()));
        let outcome = session
            .simulate_with_options(
                "M",
                ", tolerance=1e-8",
                "M_tight",
                OutputFormat::Csv,
                Duration::from_secs(5),
            )
            .expect("the fake omc replies");
        assert!(outcome.fresh_result.is_some(), "{outcome:?}");
        assert!(
            outcome
                .result_file
                .as_deref()
                .is_some_and(|file| file.ends_with("M_tight_res.csv")),
            "{outcome:?}"
        );
        assert_eq!(outcome.settings.tolerance, Some(1e-8));
        drop(session);
        let requests = server.join().expect("fake omc thread");
        assert_eq!(
            requests[..2],
            [
                "simulate(M, tolerance=1e-8, outputFormat=\"csv\", fileNamePrefix=\"M_tight\")"
                    .to_string(),
                "getErrorString()".to_string(),
            ]
        );
        assert_eq!(requests.last().map(String::as_str), Some("quit()"));
    }

    /// A child that is already exiting is waited for and left unreaped: it
    /// ends by itself with its own exit status, and is reaped only afterwards.
    #[cfg(target_os = "linux")]
    #[test]
    fn a_child_that_exits_by_itself_is_waited_for_and_left_unreaped() {
        let mut child = Command::new(std::env::current_exe().expect("test binary"))
            .args(["--list", "--exact", "no test has this name"])
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .spawn()
            .expect("short-lived child");
        wait_for_exit_without_reaping(&child, Duration::from_secs(30));
        let status = child
            .try_wait()
            .expect("the child is still ours to reap")
            .expect("the child had exited");
        assert!(status.success(), "{status:?}");
    }

    /// A child that keeps running is waited for at most the grace period and
    /// is still running afterwards, for the group kill to end.
    #[cfg(target_os = "linux")]
    #[test]
    fn a_child_that_keeps_running_is_waited_for_at_most_the_grace() {
        let mut child = Command::new("sleep")
            .arg("30")
            .spawn()
            .expect("long-running child");
        let start = Instant::now();
        wait_for_exit_without_reaping(&child, Duration::from_millis(200));
        let waited = start.elapsed();
        let still_running = child.try_wait().expect("poll the child").is_none();
        let _ = child.kill();
        let _ = child.wait();
        assert!(still_running);
        assert!(
            waited >= Duration::from_millis(200) && waited < Duration::from_secs(5),
            "{waited:?}"
        );
    }

    /// A request `omc` never answers times out within its budget, which tells
    /// the caller to kill and respawn the session.
    #[test]
    fn an_unanswered_request_times_out() {
        let work = tempfile::tempdir().expect("work dir");
        let (mut session, server) = fake_session(work.path(), |_| None);
        let outcome = session.simulate_with_options(
            "M",
            "",
            "M",
            OutputFormat::Csv,
            Duration::from_millis(200),
        );
        assert!(matches!(outcome, Err(OmcEvalError::Timeout)), "{outcome:?}");
        drop(session);
        assert_eq!(server.join().expect("fake omc thread").len(), 1);
    }

    #[test]
    fn a_session_requires_the_pinned_services_package() {
        let root = tempfile::tempdir().unwrap();
        let package = |dir: &str| {
            let path = root.path().join(dir).join("package.mo");
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, "").unwrap();
            path
        };
        let pinned = package("services/ModelicaServices");
        let generic = package("ModelicaServices 4.1.0");
        // The pinned file named through a `..` detour is the same file.
        let detour = root
            .path()
            .join("ModelicaServices 4.1.0/../services/ModelicaServices/package.mo");
        require_services_source(&format!("\"{}\"\n", detour.display()), &pinned)
            .expect("the pinned package");
        let refused = require_services_source(&format!("\"{}\"", generic.display()), &pinned)
            .expect_err("the generic MSL services are refused");
        assert!(
            refused.to_string().contains("ModelicaServices 4.1.0"),
            "{refused}"
        );
        let missing = require_services_source("\"\"", &pinned).expect_err("no services loaded");
        assert!(missing.to_string().contains("not the pinned"), "{missing}");
    }

    #[test]
    fn empty_port_file_is_not_a_ready_session() {
        let directory = tempfile::tempdir().unwrap();
        let suffix = "empty_endpoint";
        let path = directory
            .path()
            .join(format!("openmodelica.test.port.{suffix}"));
        std::fs::write(&path, "").unwrap();
        assert!(wait_for_port_file(directory.path(), suffix, Duration::ZERO).is_none());
        std::fs::write(&path, "tcp://127.0.0.1:12345").unwrap();
        assert_eq!(
            wait_for_port_file(directory.path(), suffix, Duration::ZERO),
            Some(path)
        );
    }

    #[test]
    fn parse_sim_record_extracts_fields() {
        let record = r#"record SimulationResult
    resultFile = "/tmp/work/First_res.csv",
    simulationOptions = "startTime = 0.0, stopTime = 1.0, numberOfIntervals = 500, tolerance = 1e-06, method = 'dassl', fileNamePrefix = 'First', options = '', outputFormat = 'csv', variableFilter = '.*', cflags = '', simflags = '-s=a,b'",
    messages = "",
    timeFrontend = 0.012,
    timeBackend = 0.034,
    timeSimCode = 0.001,
    timeTemplates = 0.002,
    timeCompile = 0.433,
    timeSimulation = 0.0334,
    timeTotal = 0.5739
end SimulationResult;"#;
        let outcome = parse_sim_record(record, "".to_string());
        assert_eq!(
            outcome.result_file.as_deref(),
            Some("/tmp/work/First_res.csv")
        );
        assert_eq!(
            outcome.timing,
            OmcPhaseSeconds {
                frontend: Some(0.012),
                backend: Some(0.034),
                sim_code: Some(0.001),
                templates: Some(0.002),
                compile: Some(0.433),
                simulation: Some(0.0334),
                total: Some(0.5739),
            }
        );
        assert_eq!(
            outcome.settings,
            OmcSimSettings {
                cflags: Some(String::new()),
                simflags: Some("-s=a,b".to_string()),
                method: Some("dassl".to_string()),
                tolerance: Some(1e-6),
                number_of_intervals: Some(500),
                start_time: Some(0.0),
                stop_time: Some(1.0),
            }
        );
    }

    #[test]
    fn parse_sim_record_handles_failed_empty_result() {
        let record = r#"record SimulationResult
    resultFile = "",
    messages = "Simulation Failed. Model: X does not exist!",
    timeFrontend = 0.0,
    timeTotal = 0.0
end SimulationResult;"#;
        let outcome = parse_sim_record(record, "Error: boom".to_string());
        assert_eq!(outcome.result_file, None);
        assert!(outcome.messages.contains("does not exist"));
        assert_eq!(outcome.error, "Error: boom");
    }

    #[test]
    fn reference_outcome_preserves_runtime_assertion_failure() {
        let record = r#"record SimulationResult
    resultFile = "",
    messages = "Simulation execution failed for model: ResourceUser
LOG_ASSERT | debug | Not possible to open file modelica://Library/data.txt
LOG_ASSERT | info | simulation terminated by an assertion at initialization
",
    timeSimulation = 0.014,
    timeTotal = 0.831
end SimulationResult;"#;
        let outcome = parse_sim_record(
            record,
            "Warning: pure function calls impure function".into(),
        );
        let result = super::super::build_session_model_result(&outcome, 1.0);

        assert_eq!(result.status, "error");
        let error = result.error.expect("runtime failure diagnostic");
        assert!(error.contains("Simulation execution failed"));
        assert!(error.contains("modelica://Library/data.txt"));
        assert_eq!(super::super::omc_assertion_failure_lines(&error).len(), 1);
    }

    #[test]
    fn an_event_iteration_limit_is_an_omc_failure_not_a_model_assertion() {
        let record = r#"record SimulationResult
    resultFile = "",
    messages = "Simulation execution failed for model: ControlledTanks
LOG_ASSERT        | debug   | Simulation terminated due to too many, i.e. 20, event iterations.
",
    timeSimulation = 0.014,
    timeTotal = 0.831
end SimulationResult;"#;
        let outcome = parse_sim_record(record, String::new());
        let result = super::super::build_session_model_result(&outcome, 1.0);

        assert_eq!(result.status, "error");
        let error = result.error.expect("solver failure diagnostic");
        assert!(error.contains("event iterations"));
        assert!(super::super::omc_assertion_failure_lines(&error).is_empty());
    }

    #[test]
    fn reference_outcome_requires_a_result_even_without_diagnostics() {
        let outcome = parse_sim_record(
            "record SimulationResult resultFile = \"\", messages = \"\" end SimulationResult;",
            String::new(),
        );
        let result = super::super::build_session_model_result(&outcome, 1.0);

        assert_eq!(result.status, "error");
        assert!(
            result
                .error
                .expect("missing result diagnostic")
                .contains("result file")
        );
    }

    #[test]
    fn reference_outcome_accepts_result_with_nonfatal_warning() {
        let mut outcome = parse_sim_record(
            r#"record SimulationResult
    resultFile = "result.csv",
    messages = "LOG_SUCCESS | info | The initialization finished successfully without homotopy method.
LOG_ASSERT | warning | [<interactive>:1:68-1:125:writable]
| | | The following assertion has been violated during initialization at time 0.000000
| | | ((x < -1.0)) --> \"expected warning\"
LOG_SUCCESS | info | The simulation finished successfully.
"
end SimulationResult;"#,
            "Warning: harmless diagnostic".into(),
        );
        let directory = tempfile::tempdir().expect("result directory");
        let path = directory.path().join("result.csv");
        std::fs::write(&path, "time,y\n0,1\n").expect("fresh result");
        let reply = outcome
            .raw_reply
            .replace("result.csv", &path.display().to_string());
        outcome = FreshResultFile::from_request(&path, Ok(None), &reply, outcome.error);
        let result = super::super::build_session_model_result(&outcome, 1.0);

        assert_eq!(result.status, "success");
        assert_eq!(result.result_file, outcome.result_file);
        assert_eq!(result.error, None);
    }

    /// The reference status of a run with a fresh result file and `messages`.
    fn reference_status(messages: &str) -> String {
        let record = format!(
            "record SimulationResult\n    resultFile = \"result.csv\",\n    messages = \"{messages}\"\nend SimulationResult;"
        );
        let outcome = parse_sim_record(&record, String::new());
        let directory = tempfile::tempdir().expect("result directory");
        let path = directory.path().join("result.csv");
        std::fs::write(&path, "time,y\n0,1\n").expect("fresh result");
        let reply = outcome
            .raw_reply
            .replace("result.csv", &path.display().to_string());
        let outcome = FreshResultFile::from_request(&path, Ok(None), &reply, outcome.error);
        super::super::build_session_model_result(&outcome, 1.0).status
    }

    /// The MSL `Modelica.Media.Examples.MoistAir` log: a declared bound noted
    /// at info level, then a finished simulation.
    const BOUND_NOTICE: &str = "LOG_ASSERT        | info    | [MoistAir.mo:59:5-60:78:writable]
|                 | |       | The following assertion has been violated at time 0.954000
|                 | |       | ((medium.x_sat >= 0.0 and medium.x_sat <= 1.0)) --> \\\"Variable violating min/max constraint: 0.0 <= medium.x_sat <= 1.0, has value: 1.00869\\\"";

    #[test]
    fn an_info_level_bound_notice_in_a_finished_run_is_a_reference() {
        let messages = format!(
            "LOG_SUCCESS       | info    | The initialization finished successfully without homotopy method.\n{BOUND_NOTICE}\nLOG_SUCCESS       | info    | The simulation finished successfully.\n"
        );
        assert_eq!(reference_status(&messages), "success");
    }

    /// MSL `Modelica.Fluid.Examples.TraceSubstances.RoomCO2WithControls`: OMC
    /// notes a lower bound alone, in the spelling `min constraint`, for a
    /// roundoff-sized negative mass flow, and the simulation finishes.
    const LOWER_BOUND_NOTICE: &str = "LOG_ASSERT        | info    | [Fluid/Interfaces.mo:846:3-846:50:writable]
|                 | |       | The following assertion has been violated at time 172.800000
|                 | |       | ((ductOut.mCs[1,1] >= 0.0)) --> \\\"Variable violating min constraint: 0.0 <= ductOut.mCs[1,1], has value: -5.52997e-17\\\"";

    #[test]
    fn an_info_level_lower_or_upper_bound_notice_in_a_finished_run_is_a_reference() {
        let upper = LOWER_BOUND_NOTICE
            .replace(
                "min constraint: 0.0 <= ductOut.mCs[1,1]",
                "max constraint: ductOut.mCs[1,1] <= 1.0",
            )
            .replace(">= 0.0", "<= 1.0");
        for notice in [LOWER_BOUND_NOTICE.to_string(), upper] {
            let messages = format!(
                "LOG_SUCCESS       | info    | The initialization finished successfully with 3 homotopy steps.\n{notice}\nLOG_SUCCESS       | info    | The simulation finished successfully.\n"
            );
            assert_eq!(reference_status(&messages), "success", "{notice}");
        }
    }

    #[test]
    fn an_assertion_that_only_resembles_a_one_sided_bound_notice_stays_an_error() {
        let messages = "LOG_SUCCESS       | info    | The initialization finished successfully without homotopy method.
LOG_ASSERT        | info    | [Model.mo:3:5-3:40:writable]
|                 | |       | The following assertion has been violated at time 0.500000
|                 | |       | ((x > 0.0)) --> \\\"Variable violating min constraint was the old message; x must stay positive\\\"
LOG_SUCCESS       | info    | The simulation finished successfully.
";
        assert_eq!(reference_status(messages), "error");
    }

    #[test]
    fn a_bound_notice_without_a_finished_run_stays_an_error() {
        let messages = format!(
            "LOG_SUCCESS       | info    | The initialization finished successfully without homotopy method.\n{BOUND_NOTICE}\n"
        );
        assert_eq!(reference_status(&messages), "error");
    }

    #[test]
    fn a_bound_notice_beside_a_real_assertion_stays_an_error() {
        let messages = format!(
            "LOG_SUCCESS       | info    | The initialization finished successfully without homotopy method.
{BOUND_NOTICE}
LOG_ASSERT        | info    | [Model.mo:3:5-3:40:writable]
|                 | |       | The following assertion has been violated at time 0.500000
|                 | |       | ((x < 1.0)) --> \\\"x must stay below 1\\\"
LOG_SUCCESS       | info    | The simulation finished successfully.
"
        );
        assert_eq!(reference_status(&messages), "error");
    }

    #[test]
    fn an_info_level_assertion_that_is_not_a_bound_stays_an_error() {
        let messages = "LOG_SUCCESS       | info    | The initialization finished successfully without homotopy method.
LOG_ASSERT        | info    | [Model.mo:3:5-3:40:writable]
|                 | |       | The following assertion has been violated at time 0.500000
|                 | |       | ((x < 1.0)) --> \\\"x must stay below 1\\\"
LOG_SUCCESS       | info    | The simulation finished successfully.
";
        assert_eq!(reference_status(messages), "error");
    }

    /// One `LOG_ASSERT` entry that carries the bound notice and a second
    /// violated assertion is not a bound notice: every assertion of an
    /// exempt entry must be one.
    #[test]
    fn an_entry_with_a_bound_notice_and_another_assertion_stays_an_error() {
        let messages = format!(
            "LOG_SUCCESS       | info    | The initialization finished successfully without homotopy method.\n{BOUND_NOTICE}\n|                 | |       | The following assertion has been violated at time 0.500000\n|                 | |       | ((x < 1.0)) --> \\\"x must stay below 1\\\"\nLOG_SUCCESS       | info    | The simulation finished successfully.\n"
        );
        assert_eq!(reference_status(&messages), "error");
    }

    /// Only an OMC `LOG_` entry has a severity level: a plain line whose
    /// second field happens to read `warning` is still read for assertions.
    #[test]
    fn a_plain_line_with_a_warning_field_is_still_read_for_assertions() {
        let messages = "LOG_SUCCESS       | info    | The initialization finished successfully without homotopy method.
stdout | warning | assertion violated: x must stay below 1
LOG_SUCCESS       | info    | The simulation finished successfully.
";
        assert_eq!(reference_status(messages), "error");
    }

    /// The notice is OMC's own message: it opens the assertion text. A model
    /// assertion whose message merely quotes the phrase is still a failure.
    #[test]
    fn an_assertion_that_only_quotes_the_bound_notice_stays_an_error() {
        let messages = "LOG_SUCCESS       | info    | The initialization finished successfully without homotopy method.
LOG_ASSERT        | info    | [Model.mo:3:5-3:40:writable]
|                 | |       | The following assertion has been violated at time 0.500000
|                 | |       | ((x < 1.0)) --> \\\"x is too large (not a Variable violating min/max constraint)\\\"
LOG_SUCCESS       | info    | The simulation finished successfully.
";
        assert_eq!(reference_status(messages), "error");
    }

    #[test]
    fn unquote_strips_and_unescapes() {
        assert_eq!(unquote_omc_string("\"hello\\nworld\""), "hello\nworld");
        assert_eq!(unquote_omc_string("\"\""), "");
        assert_eq!(unquote_omc_string("bare"), "bare");
    }
}
