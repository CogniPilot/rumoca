//! The benchmark client owns the child and both ends of its stdio protocol.

#[cfg(test)]
mod tests;

use std::env;
use std::io::{BufRead, BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::thread;
use std::time::{Duration, Instant};

use anyhow::{Context, Result, bail, ensure};
use lsp_types::Url;
use serde_json::{Value, json};

use super::{
    COMPLETION_TIMEOUT, CompletionResponseMetrics, DIAGNOSTICS_TIMEOUT, LspTimingPaths,
    ProbePosition, SHUTDOWN_TIMEOUT, extract_completion_metrics, read_completion_progress,
    short_bool_label,
};

#[derive(Debug)]
enum LspInbound {
    Json(Value),
    Closed,
    ReadError(String),
}

pub(super) struct LspStdioClient {
    child: Child,
    inbound: Receiver<LspInbound>,
    completion_progress_path: Option<PathBuf>,
    next_id: u64,
}

impl Drop for LspStdioClient {
    fn drop(&mut self) {
        if self.child.try_wait().ok().flatten().is_none() {
            let _ = self.child.kill();
            let _ = self.child.wait();
        }
    }
}

impl LspStdioClient {
    pub(super) const OPEN_VERSION: i32 = 1;

    pub(super) fn spawn(
        root: &Path,
        lsp_binary: &Path,
        modelica_paths: &[String],
        timing_paths: &LspTimingPaths,
    ) -> Result<Self> {
        let mut command = Command::new(lsp_binary);
        command
            .arg("--stdio")
            .current_dir(root)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit());
        if let Some(path) = &timing_paths.completion {
            command.arg("--completion-timing-file").arg(path);
        }
        if let Some(path) = &timing_paths.startup {
            command.arg("--startup-timing-file").arg(path);
        }
        if let Some(path) = &timing_paths.completion_progress {
            command.arg("--completion-progress-file").arg(path);
        }
        if let Some(path) = &timing_paths.diagnostics {
            command.arg("--diagnostics-timing-file").arg(path);
        }
        if let Some(path) = &timing_paths.navigation {
            command.arg("--navigation-timing-file").arg(path);
        }
        if let Ok(modelica_path_env) = env::join_paths(modelica_paths.iter().map(PathBuf::from)) {
            command.env("MODELICAPATH", modelica_path_env);
        }
        let mut child = command
            .spawn()
            .with_context(|| format!("failed to spawn {}", lsp_binary.display()))?;
        ensure!(child.stdin.is_some(), "missing rumoca-lsp stdin");
        let stdout = child.stdout.take().context("missing rumoca-lsp stdout")?;
        let (tx, inbound) = mpsc::channel();
        thread::spawn(move || forward_lsp_messages(stdout, tx));
        Ok(Self {
            child,
            inbound,
            completion_progress_path: timing_paths.completion_progress.clone(),
            next_id: 1,
        })
    }

    pub(super) fn initialize_params(
        workspace_uri: &Url,
        modelica_paths: &[String],
        workspace_name: &str,
    ) -> Value {
        json!({
            "processId": std::process::id(),
            "rootUri": workspace_uri,
            "capabilities": {"textDocument":{"publishDiagnostics":{"versionSupport":true}}},
            "workspaceFolders": [{
                "uri": workspace_uri,
                "name": workspace_name,
            }],
            "initializationOptions": {
                "sourceRootPaths": modelica_paths,
            }
        })
    }

    pub(super) fn initialize(
        &mut self,
        workspace_uri: &Url,
        modelica_paths: &[String],
    ) -> Result<Value> {
        let params = Self::initialize_params(workspace_uri, modelica_paths, "full-msl-benchmark");
        let response = self.request("initialize", params, COMPLETION_TIMEOUT)?;
        self.notify("initialized", json!({}))
            .context("failed to send initialized notification")?;
        Ok(response)
    }

    /// Notifications have no response ID. Require our negotiated content version
    /// and serialize mutations, including repeated saves of the same version.
    fn notify_for_diagnostics(
        &mut self,
        document_uri: &Url,
        expected_version: i32,
        method: &str,
        params: impl FnOnce() -> Value,
    ) -> Result<(u64, Value)> {
        let started = Instant::now();
        self.notify(method, params())?;
        let diagnostics = self.recv_matching(DIAGNOSTICS_TIMEOUT, |message| {
            message.get("method").and_then(Value::as_str) == Some("textDocument/publishDiagnostics")
                && message["params"]["uri"] == document_uri.as_str()
                && message["params"]["version"] == expected_version
                && message["params"]["diagnostics"].is_array()
        })?;
        Ok((started.elapsed().as_millis() as u64, diagnostics))
    }

    pub(super) fn open_and_wait(&mut self, document_uri: &Url, text: &str) -> Result<(u64, Value)> {
        self.notify_for_diagnostics(
            document_uri,
            Self::OPEN_VERSION,
            "textDocument/didOpen",
            || {
                json!({
                    "textDocument": {
                        "uri": document_uri,
                        "languageId": "modelica",
                        "version": Self::OPEN_VERSION,
                        "text": text,
                    }
                })
            },
        )
    }

    pub(super) fn change_and_wait(
        &mut self,
        document_uri: &Url,
        version: i32,
        text: &str,
    ) -> Result<(u64, Value)> {
        self.notify_for_diagnostics(document_uri, version, "textDocument/didChange", || {
            json!({
                "textDocument": {
                    "uri": document_uri,
                    "version": version,
                },
                "contentChanges": [{ "text": text }],
            })
        })
    }

    pub(super) fn save_and_wait(
        &mut self,
        document_uri: &Url,
        version: i32,
        text: &str,
    ) -> Result<(u64, Value)> {
        self.notify_for_diagnostics(document_uri, version, "textDocument/didSave", || {
            json!({
                "textDocument": { "uri": document_uri },
                "text": text,
            })
        })
    }

    pub(super) fn did_close(&mut self, document_uri: &Url) -> Result<()> {
        self.notify(
            "textDocument/didClose",
            json!({
                "textDocument": { "uri": document_uri },
            }),
        )
    }

    pub(super) fn request_timed(
        &mut self,
        method: &str,
        params: Value,
        timeout: Duration,
    ) -> Result<(u64, Value)> {
        let started = Instant::now();
        let response = self.request(method, params, timeout)?;
        Ok((started.elapsed().as_millis() as u64, response))
    }

    pub(super) fn completion(
        &mut self,
        document_uri: &Url,
        position: ProbePosition,
        expected_label: &str,
    ) -> Result<CompletionResponseMetrics> {
        let started = Instant::now();
        let response = self.request(
            "textDocument/completion",
            json!({
                "textDocument": { "uri": document_uri },
                "position": {
                    "line": position.line,
                    "character": position.character,
                },
                "context": { "triggerKind": 1 }
            }),
            COMPLETION_TIMEOUT,
        )?;
        let client_ms = started.elapsed().as_millis() as u64;
        let result = response.get("result").unwrap_or(&Value::Null);
        let (completion_count, expected_completion_present) =
            extract_completion_metrics(result, expected_label);
        Ok(CompletionResponseMetrics {
            client_ms,
            completion_count,
            expected_completion_present,
        })
    }

    /// Measure the shutdown request alone. The process exit has its own deadline.
    pub(super) fn shutdown(mut self, timeout: Duration) -> Result<u64> {
        let (elapsed_ms, _) = self.request_timed("shutdown", Value::Null, timeout)?;
        self.notify("exit", Value::Null)?;
        drop(self.child.stdin.take());
        wait_for_exit(&mut self.child, SHUTDOWN_TIMEOUT)?;
        Ok(elapsed_ms)
    }

    fn request(&mut self, method: &str, params: Value, timeout: Duration) -> Result<Value> {
        let id = self.next_id;
        self.next_id += 1;
        self.send(method, Some(id), params)?;
        let response = match self.recv_matching(timeout, |message| {
            message.get("id").and_then(Value::as_u64) == Some(id)
        }) {
            Ok(response) => response,
            Err(error) => {
                // Name the request that stalled: a bare timeout message cannot
                // be traced back to a method once the report is partial.
                let error = error.context(format!(
                    "rumoca-lsp request `{method}` (id {id}) produced no response within {}s",
                    timeout.as_secs()
                ));
                if method == "textDocument/completion"
                    && let Some(detail) = self.latest_completion_progress_detail()
                {
                    return Err(error.context(detail));
                }
                return Err(error);
            }
        };
        if let Some(error) = response.get("error") {
            bail!(
                "rumoca-lsp request `{method}` failed: {}",
                serde_json::to_string_pretty(error)
                    .unwrap_or_else(|_| String::from("<unserializable lsp error>"))
            );
        }
        Ok(response)
    }

    pub(super) fn notify(&mut self, method: &str, params: Value) -> Result<()> {
        self.send(method, None, params)
    }

    fn send(&mut self, method: &str, id: Option<u64>, params: Value) -> Result<()> {
        let stdin = self
            .child
            .stdin
            .as_mut()
            .context("rumoca-lsp stdin already closed")?;
        write_lsp_frame(stdin, method, id, params)
    }

    fn recv_matching<F>(&mut self, timeout: Duration, mut predicate: F) -> Result<Value>
    where
        F: FnMut(&Value) -> bool,
    {
        let deadline = Instant::now() + timeout;
        loop {
            let now = Instant::now();
            let remaining = deadline.saturating_duration_since(now);
            if remaining.is_zero() {
                bail!("timed out waiting for rumoca-lsp response");
            }
            let inbound = match self.inbound.recv_timeout(remaining) {
                Ok(inbound) => inbound,
                Err(RecvTimeoutError::Timeout) => {
                    bail!("timed out waiting for rumoca-lsp response");
                }
                Err(RecvTimeoutError::Disconnected) => {
                    bail!("rumoca-lsp output channel disconnected unexpectedly");
                }
            };
            match inbound {
                LspInbound::Json(message) if predicate(&message) => return Ok(message),
                LspInbound::Json(_) => continue,
                LspInbound::Closed => bail!("rumoca-lsp closed stdout unexpectedly"),
                LspInbound::ReadError(error) => bail!("rumoca-lsp read failed: {error}"),
            }
        }
    }

    fn latest_completion_progress_detail(&self) -> Option<String> {
        let path = self.completion_progress_path.as_ref()?;
        let entries = read_completion_progress(path).ok()?;
        let latest = entries.last()?;
        let latest_with_detail = entries.iter().rev().find(|entry| entry.detail.is_some());
        let mut detail = format!(
            "last completion checkpoint: stage={} status={} elapsedMs={} prefix={} needsResolved={} queryFastPath={}",
            latest.stage,
            latest.status,
            latest.elapsed_ms,
            latest.completion_prefix.as_deref().unwrap_or("-"),
            latest
                .needs_resolved_session
                .map(short_bool_label)
                .unwrap_or("-"),
            latest
                .query_fast_path_matched
                .map(short_bool_label)
                .unwrap_or("-"),
        );
        if let Some(entry) = latest_with_detail
            && let Some(extra) = &entry.detail
        {
            detail.push_str(&format!(
                "; last detail: stage={} status={} {}",
                entry.stage, entry.status, extra
            ));
        }
        Some(detail)
    }
}

fn write_lsp_frame(
    writer: &mut impl Write,
    method: &str,
    id: Option<u64>,
    params: Value,
) -> Result<()> {
    let mut payload = json!({"jsonrpc": "2.0", "method": method});
    if let Some(id) = id {
        payload["id"] = id.into();
    }
    // Parameterless LSP methods omit params. An explicit null can be rejected.
    if !params.is_null() {
        payload["params"] = params;
    }
    let bytes = serde_json::to_vec(&payload).context("failed to encode LSP payload")?;
    write!(writer, "Content-Length: {}\r\n\r\n", bytes.len())
        .context("failed to write LSP frame header")?;
    writer
        .write_all(&bytes)
        .context("failed to write LSP frame body")?;
    writer.flush().context("failed to flush LSP stdin")
}

fn forward_lsp_messages(stdout: impl Read, tx: mpsc::Sender<LspInbound>) {
    let mut reader = BufReader::new(stdout);
    loop {
        let inbound = match read_lsp_frame(&mut reader) {
            Ok(Some(message)) => LspInbound::Json(message),
            Ok(None) => LspInbound::Closed,
            Err(error) => LspInbound::ReadError(format!("{error:#}")),
        };
        let done = !matches!(inbound, LspInbound::Json(_));
        if tx.send(inbound).is_err() || done {
            return;
        }
    }
}

fn read_lsp_frame(reader: &mut impl BufRead) -> Result<Option<Value>> {
    let mut content_length = None;
    loop {
        let mut line = String::new();
        let read = reader
            .read_line(&mut line)
            .context("failed to read LSP header line")?;
        if read == 0 {
            return Ok(None);
        }
        let trimmed = line.trim_end_matches(['\r', '\n']);
        if trimmed.is_empty() {
            break;
        }
        let lower = trimmed.to_ascii_lowercase();
        if let Some((_, value)) = lower.split_once("content-length:") {
            content_length = Some(
                value
                    .trim()
                    .parse::<usize>()
                    .context("invalid Content-Length header")?,
            );
        }
    }
    let length = content_length.context("missing Content-Length header")?;
    let mut body = vec![0_u8; length];
    reader
        .read_exact(&mut body)
        .context("failed to read LSP body")?;
    serde_json::from_slice(&body).context("failed to decode LSP JSON body")
}

fn wait_for_exit(child: &mut Child, timeout: Duration) -> Result<()> {
    let deadline = Instant::now() + timeout;
    loop {
        if let Some(status) = child
            .try_wait()
            .context("failed to query rumoca-lsp exit")?
        {
            ensure!(status.success(), "rumoca-lsp exited with status {status}");
            return Ok(());
        }
        if Instant::now() >= deadline {
            bail!("timed out waiting for rumoca-lsp to exit");
        }
        thread::sleep(Duration::from_millis(50));
    }
}
