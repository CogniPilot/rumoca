//! The model worker in daemon mode, driven over its control protocol: a
//! daemon started with `--flush-subnormals` refuses any request that is not
//! timing-only, and keeps serving after the refusal.

use rumoca_worker::{
    MODEL_WORKER_PROTOCOL_VERSION, ModelWorkerCommand, ModelWorkerControlMessage,
    ModelWorkerRequest,
};
use std::io::{BufRead, BufReader, Write};
use std::process::{Child, Command, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

/// How long the test waits for any one control message or for the exit: a
/// hung worker fails the test instead of hanging the run.
const PATIENCE: Duration = Duration::from_secs(60);

/// The spawned worker, killed and reaped when the test ends however it ends,
/// so a failing assertion or a timeout never leaves a worker running.
struct Worker(Child);

impl Drop for Worker {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

#[test]
fn a_flushing_daemon_refuses_a_request_that_is_not_timing_only() {
    let root = std::env::temp_dir().join(format!("rumoca-worker-daemon-{}", std::process::id()));
    std::fs::create_dir_all(&root).unwrap();
    std::fs::write(
        root.join("package.mo"),
        "package P\n  model M\n    Real x(start = 1, fixed = true);\n  equation\n    der(x) = -x;\n  end M;\nend P;\n",
    )
    .unwrap();
    let mut worker = Worker(
        Command::new(env!("CARGO_BIN_EXE_rumoca-worker"))
            .arg("--source-root-path")
            .arg(&root)
            .arg("--flush-subnormals")
            // No memory limit: enforcing one is supported on Linux only, and
            // elsewhere the worker refuses to start under its default limit.
            .arg("--memory-limit-mb")
            .arg("0")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("spawn the worker"),
    );
    let mut stdin = worker.0.stdin.take().unwrap();
    let stdout = worker.0.stdout.take().unwrap();
    let (lines_tx, lines) = mpsc::channel();
    std::thread::spawn(move || {
        for line in BufReader::new(stdout).lines() {
            if lines_tx.send(line).is_err() {
                break;
            }
        }
    });
    let next = || -> ModelWorkerControlMessage {
        match lines.recv_timeout(PATIENCE) {
            Ok(Ok(line)) => {
                serde_json::from_str(&line).unwrap_or_else(|error| panic!("{error}: {line}"))
            }
            Ok(Err(error)) => panic!("reading the worker: {error}"),
            Err(_) => panic!("no control message from the worker in time"),
        }
    };
    match next() {
        ModelWorkerControlMessage::Ready { .. } => {}
        other => panic!("expected Ready first, got {other:?}"),
    }
    let request = ModelWorkerRequest {
        protocol_version: MODEL_WORKER_PROTOCOL_VERSION,
        model_name: "P.M".to_string(),
        run_simulation: true,
        selected_for_simulation: true,
        explicit_sim_target: true,
        root_example: false,
        sim_timeout_secs: None,
        emit_json: false,
        nan_trace: false,
        emit_modelica: false,
        timing_only: false,
        source_root_path: root.clone(),
        output_dir: root.join("out"),
    };
    let mut send = |command: &ModelWorkerCommand| {
        writeln!(stdin, "{}", serde_json::to_string(command).unwrap()).unwrap();
        stdin.flush().unwrap();
    };
    send(&ModelWorkerCommand::Run { request });
    match next() {
        ModelWorkerControlMessage::Error { message, .. } => assert!(
            message.contains("accepted only for a timing-only request"),
            "{message}"
        ),
        other => panic!("expected the refusal, got {other:?}"),
    }
    send(&ModelWorkerCommand::Shutdown);
    let started = Instant::now();
    let status = loop {
        if let Some(status) = worker.0.try_wait().unwrap() {
            break status;
        }
        assert!(
            started.elapsed() < PATIENCE,
            "the worker did not exit after Shutdown"
        );
        std::thread::sleep(Duration::from_millis(50));
    };
    assert!(status.success(), "{status}");
    let _ = std::fs::remove_dir_all(&root);
}
