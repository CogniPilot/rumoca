//! `rumoca sim --serve-stdio` drives one session from JSON-lines commands.

use std::io::{self, BufRead, BufReader, Write};
use std::process::{Child, ChildStdin, ChildStdout, Command, ExitStatus, Stdio};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::thread;
use std::time::{Duration, Instant};

use rumoca_sim::{SessionCommand, SessionEvent};
use rumoca_solver::SimExecutionEngine;
use serde_json::{Value, json};
use tempfile::{TempDir, tempdir};

const PLANT: &str = "model Plant
  input Real u;
  Real y(start = 0, fixed = true);
equation
  der(y) = -2 * y + 4 * u;
end Plant;
";

struct Served {
    _dir: TempDir,
    child: Child,
    stdin: Option<ChildStdin>,
    stdout: BufReader<ChildStdout>,
}

impl Served {
    fn spawn() -> Self {
        Self::spawn_source(
            PLANT,
            "Plant",
            &[
                "--solver", "bdf", "--atol", "1e-10", "--rtol", "1e-10", "--input", "u=0",
            ],
        )
    }

    fn spawn_source(source: &str, model: &str, options: &[&str]) -> Self {
        let dir = tempdir().unwrap();
        let file = dir.path().join(format!("{model}.mo"));
        std::fs::write(&file, source).unwrap();
        let mut cmd = Command::new(env!("CARGO_BIN_EXE_rumoca"));
        cmd.arg("sim")
            .arg("--serve-stdio")
            .arg(&file)
            .args(["-m", model])
            .args(options)
            .arg("--cache-dir")
            .arg(dir.path().join("cache"));
        Self::with_command(dir, &mut cmd)
    }

    fn with_command(dir: TempDir, cmd: &mut Command) -> Self {
        let mut child = cmd
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .unwrap_or_else(|err| panic!("spawn rumoca sim --serve-stdio: {err}"));
        let stdin = child.stdin.take();
        let stdout = BufReader::new(child.stdout.take().unwrap());
        let mut served = Self {
            _dir: dir,
            child,
            stdin,
            stdout,
        };
        let hello = served.read();
        assert_eq!(hello["event"], "hello");
        assert_eq!(hello["protocol_version"], 1);
        assert!(hello["engine"]["engine"].is_string(), "{hello}");
        assert!(hello["engine"].get("refusal").is_some(), "{hello}");
        served
    }

    fn read(&mut self) -> Value {
        let mut line = String::new();
        self.stdout.read_line(&mut line).unwrap();
        serde_json::from_str(&line).unwrap_or_else(|err| panic!("event line {line:?}: {err}"))
    }

    fn send(&mut self, command: &Value) {
        let stdin = self.stdin.as_mut().expect("stdin is open");
        writeln!(stdin, "{command}").unwrap();
        stdin.flush().unwrap();
    }

    fn call(&mut self, command: Value) -> Value {
        self.send(&command);
        self.read()
    }

    fn command(&mut self, command: SessionCommand) -> SessionEvent {
        serde_json::from_value(self.call(serde_json::to_value(command).unwrap())).unwrap()
    }

    fn y(&mut self) -> f64 {
        self.call(json!({"command": "get", "name": "y"}))["value"]
            .as_f64()
            .unwrap()
    }
}

fn wait_for_exit(child: &mut Child) -> io::Result<ExitStatus> {
    let deadline = Instant::now() + Duration::from_secs(10);
    let failure = loop {
        match child.try_wait() {
            Ok(Some(status)) => return Ok(status),
            Err(error) => break error,
            Ok(None) => {}
        }
        if Instant::now() >= deadline {
            break io::Error::new(
                io::ErrorKind::TimedOut,
                "stdio child did not exit within 10 seconds",
            );
        }
        thread::sleep(Duration::from_millis(10));
    };
    let _ = child.kill();
    child.wait()?;
    Err(failure)
}

fn keep_writing_state(
    mut stdin: ChildStdin,
    stop: Receiver<()>,
) -> (ChildStdin, Option<io::Error>) {
    let command = json!({"command": "state"});
    loop {
        if let Err(error) = writeln!(stdin, "{command}").and_then(|()| stdin.flush()) {
            // Keep stdin alive until the parent has observed the child's exit.
            return (stdin, Some(error));
        }
        match stop.recv_timeout(Duration::from_millis(10)) {
            Ok(()) | Err(RecvTimeoutError::Disconnected) => return (stdin, None),
            Err(RecvTimeoutError::Timeout) => {}
        }
    }
}

#[test]
fn issue_422_release_cli_runs_original_u4_without_native_fallback() {
    let source = include_str!(
        "../../../rumoca-compile/src/session/tests/fixtures/reported_bugs/issue_422.mo"
    );
    let mut served = Served::spawn_source(
        source,
        "U4",
        &[
            "--solver", "rk-like", "--t-end", "1", "--dt", "0.1", "--atol", "1e-9", "--rtol",
            "1e-9",
        ],
    );
    for sample in 0..=10 {
        let time = f64::from(sample) / 10.0;
        if sample != 0 {
            assert_eq!(
                served.command(SessionCommand::AdvanceTo { time }),
                SessionEvent::Ok { time }
            );
        }
        let SessionEvent::State {
            time: actual_time,
            values,
        } = served.command(SessionCommand::State)
        else {
            panic!("original U4 must return its state");
        };
        assert_eq!(actual_time, time);
        let actual = values["y"];
        let expected = (-time).exp();
        let bound = 20.0 * (1e-9 + 1e-9 * expected.abs());
        assert!(
            actual.is_finite() && (actual - expected).abs() <= bound,
            "original U4/{sample}: y={actual}, expected {expected}, bound {bound}"
        );
        let SessionEvent::Hello { engine, .. } = served.command(SessionCommand::Hello {
            protocol_version: 1,
        }) else {
            panic!("original U4 must return its execution receipt");
        };
        assert_eq!(engine.engine, SimExecutionEngine::Cranelift, "{engine:?}");
        assert_eq!(engine.refusal, None, "{engine:?}");
        assert!(engine.declined.is_empty(), "{engine:?}");
        eprintln!("original U4 release CLI/{sample} time={time} y={actual}: {engine:?}");
    }
    assert_eq!(
        served.command(SessionCommand::Close),
        SessionEvent::Closed { time: 1.0 }
    );
    drop(served.stdin.take());
    assert!(wait_for_exit(&mut served.child).unwrap().success());
}

/// Exact sampled-data solution of `y' = -2y + 4u` under `u = 0.8 (1 - y)` held
/// for `dt` at each step: `y_{k+1} = rho y_k + 1.6 (1 - exp(-2 dt))` with
/// `rho = 2.6 exp(-2 dt) - 1.6`, so `y_n = 8/13 (1 - rho^n)`. At `dt = 0.1`,
/// `n = 10` this is 0.614334 (the steady state is 8/13 = 0.615385).
fn closed_loop_analytic(dt: f64, steps: i32) -> f64 {
    let rho = 2.6 * (-2.0 * dt).exp() - 1.6;
    8.0 / 13.0 * (1.0 - rho.powi(steps))
}

#[test]
fn an_external_proportional_controller_closes_the_loop() {
    let mut served = Served::spawn();
    let (setpoint, dt) = (1.0, 0.1);
    for _ in 0..10 {
        let y = served.y();
        let reply = served
            .call(json!({"command": "set_input", "name": "u", "value": 0.8 * (setpoint - y)}));
        assert_eq!(reply["event"], "ok");
        assert_eq!(
            served.call(json!({"command": "step", "dt": dt}))["event"],
            "ok"
        );
    }
    let state = served.call(json!({"command": "state"}));
    assert_eq!(state["event"], "state");
    assert!((state["time"].as_f64().unwrap() - 1.0).abs() < 1e-12);
    let y = state["values"]["y"].as_f64().unwrap();
    let expected = closed_loop_analytic(dt, 10);
    assert!((expected - 0.614334).abs() < 1e-6, "{expected}");
    assert!(
        (y - expected).abs() < 1e-7,
        "y(1.0) = {y}, expected {expected}"
    );
    assert_eq!(served.call(json!({"command": "close"}))["event"], "closed");
    drop(served.stdin.take());
    assert!(wait_for_exit(&mut served.child).unwrap().success());
}

#[test]
fn prepared_batch_keeps_instance_defaults_and_fails_before_publication() {
    let dir = tempdir().unwrap();
    let file = dir.path().join("Targets.mo");
    std::fs::write(
        &file,
        r#"
        model Base
            parameter Real y0=1;
            Real y(start=y0,fixed=true);
        equation
            der(y) = -y;
        end Base;
        model Other extends Base(y0=3); end Other;
    "#,
    )
    .unwrap();
    let mut builder = Command::new(env!("CARGO_BIN_EXE_rumoca"));
    builder.current_dir(dir.path()).args([
        "sim",
        "prepare",
        "Targets.mo",
        "-m",
        "Base",
        "-o",
        "base.rumsim",
        "--also",
        "Other=other.rumsim",
    ]);
    let base = dir.path().join("base.rumsim");
    let other = dir.path().join("other.rumsim");
    let mut failure = Command::new(builder.get_program());
    let rejected = failure
        .current_dir(dir.path())
        .args(builder.get_args())
        .args(["--also", "Missing=missing.rumsim"])
        .output()
        .unwrap();
    assert!(!rejected.status.success());
    assert!(!base.exists() && !other.exists());
    let ok = builder.output().unwrap();
    assert!(
        ok.status.success(),
        "{}",
        String::from_utf8_lossy(&ok.stderr)
    );
    for (image, expected) in [(base, 1.), (other, 3.)] {
        let mut command = Command::new(env!("CARGO_BIN_EXE_rumoca"));
        let mut served = Served::with_command(
            tempdir().unwrap(),
            command.args(["sim", "serve"]).arg(image),
        );
        assert_eq!(served.y(), expected);
        assert_eq!(served.call(json!({"command":"close"}))["event"], "closed");
    }
}

#[test]
fn prepared_plant_uses_the_live_protocol_without_source() {
    let dir = tempdir().unwrap();
    let model = dir.path().join("Plant.mo");
    let image = dir.path().join("Plant.rumsim");
    std::fs::write(&model, PLANT.replace("Real u;", "Real u = 0;")).unwrap();
    let mut builder = Command::new(env!("CARGO_BIN_EXE_rumoca"));
    builder
        .args(["sim", "prepare"])
        .arg(&model)
        .args(["-m", "Plant", "-o"])
        .arg(&image);
    let output = builder.output().unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let original = std::fs::read(&image).unwrap();
    assert!(!builder.output().unwrap().status.success());
    assert_eq!(std::fs::read(&image).unwrap(), original);
    std::fs::remove_file(model).unwrap();

    let mut command = Command::new(env!("CARGO_BIN_EXE_rumoca"));
    let mut served = Served::with_command(dir, command.args(["sim", "serve"]).arg(&image));
    assert_eq!(served.y(), 0.);
    assert_eq!(
        served.call(json!({"command":"set_inputs", "inputs":[["u",1.0]]}))["event"],
        "ok"
    );
    assert_eq!(
        served.call(json!({"command":"step", "dt":0.1}))["time"],
        0.1
    );
    assert!((served.y() - 2. * (1. - (-0.2_f64).exp())).abs() < 1e-5);
    assert_eq!(served.call(json!({"command":"close"}))["event"], "closed");
    assert!(wait_for_exit(&mut served.child).unwrap().success());
}

#[test]
fn a_bad_line_is_a_typed_error_and_the_session_continues() {
    let mut served = Served::spawn();
    let stdin = served.stdin.as_mut().unwrap();
    writeln!(stdin, "{{\"command\":\"warp\"}}").unwrap();
    let error = served.read();
    assert_eq!(error["event"], "error");
    assert_eq!(error["code"], "EX011");
    let names = served.call(json!({"command": "input_names"}));
    assert_eq!(names, json!({"event": "input_names", "names": ["u"]}));
    let batch = served.call(json!({"command": "set_inputs", "inputs": [["u", 1.0]]}));
    assert_eq!(batch["event"], "ok");
    let advanced = served.call(json!({"command": "advance_to", "time": 0.5}));
    assert!((advanced["time"].as_f64().unwrap() - 0.5).abs() < 1e-12);
}

#[test]
fn an_unsupported_protocol_version_ends_the_session_with_status_72() {
    let mut served = Served::spawn();
    let reply = served.call(json!({"command": "hello", "protocol_version": 99}));
    assert_eq!(reply["event"], "error");
    assert_eq!(reply["code"], "EX010");
    assert_eq!(wait_for_exit(&mut served.child).unwrap().code(), Some(72));
}

#[test]
fn closing_stdin_without_close_exits_with_the_disconnect_status() {
    let mut served = Served::spawn();
    assert_eq!(
        served.call(json!({"command": "step", "dt": 0.1}))["event"],
        "ok"
    );
    drop(served.stdin.take());
    assert_eq!(wait_for_exit(&mut served.child).unwrap().code(), Some(71));
}

#[test]
fn serve_stdio_excludes_batch_outputs() {
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .args(["sim", "--serve-stdio", "Plant.mo", "--inspect", "structure"])
        .output()
        .unwrap();
    assert!(!output.status.success());
    assert!(String::from_utf8_lossy(&output.stderr).contains("cannot be used with"));
}

#[test]
fn initial_inputs_are_required_and_checked() {
    let dir = tempdir().unwrap();
    let file = dir.path().join("Plant.mo");
    std::fs::write(&file, PLANT).unwrap();
    let serve = |extra: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_rumoca"))
            .args(["sim", "--serve-stdio"])
            .arg(&file)
            .args(["-m", "Plant", "--cache-dir"])
            .arg(dir.path().join("cache"))
            .args(extra)
            .stdin(Stdio::null())
            .output()
            .unwrap()
    };
    let missing = serve(&[]);
    assert!(!missing.status.success());
    assert!(
        missing.stdout.is_empty(),
        "stdout carries only protocol events"
    );
    let stderr = String::from_utf8_lossy(&missing.stderr);
    assert!(
        stderr.contains("[EX002]") && stderr.contains("input `u`"),
        "{stderr}"
    );
    let malformed = serve(&["--input", "u"]);
    assert!(!malformed.status.success());
    assert!(String::from_utf8_lossy(&malformed.stderr).contains("expected NAME=VALUE"));
    let not_a_number = serve(&["--input", "u=fast"]);
    assert!(!not_a_number.status.success());
    assert!(String::from_utf8_lossy(&not_a_number.stderr).contains("is not a number"));
    // A name the model does not declare as an input is refused, not dropped.
    let unknown = serve(&["--input", "u=0", "--input", "nope=1"]);
    assert!(!unknown.status.success());
    assert!(unknown.stdout.is_empty(), "no session starts");
    let stderr = String::from_utf8_lossy(&unknown.stderr);
    assert!(
        stderr.contains("[EX003]") && stderr.contains("`nope` is not an input of this model"),
        "{stderr}"
    );
    // A batch run has no initial-input channel, so `--input` without
    // `--serve-stdio` is refused at argument parsing instead of ignored, with
    // or without a batch-only flag (clap drops `--input`'s requirement when
    // one of `--serve-stdio`'s conflicts is present).
    let out = dir.path().join("out.csv");
    let out = out.to_str().unwrap();
    let config = dir.path().join("sim.toml");
    let config = config.to_str().unwrap();
    for batch_flags in [
        &[][..],
        &["-o", out][..],
        &["--inspect", "structure"][..],
        &["--config", config][..],
    ] {
        let batch = Command::new(env!("CARGO_BIN_EXE_rumoca"))
            .arg("sim")
            .arg(&file)
            .args(["-m", "Plant", "--input", "u=1"])
            .args(batch_flags)
            .output()
            .unwrap();
        let stderr = String::from_utf8_lossy(&batch.stderr);
        assert_eq!(
            batch.status.code(),
            Some(2),
            "{batch_flags:?}: a usage error: {stderr}"
        );
        assert!(stderr.contains("--input"), "{batch_flags:?}: {stderr}");
        assert!(
            !dir.path().join("out.csv").exists(),
            "{batch_flags:?}: nothing ran"
        );
    }
    // An exhausted stdin is a parent disconnect after the hello.
    let ready = serve(&["--input", "u=0"]);
    assert_eq!(ready.status.code(), Some(71));
    let stdout = String::from_utf8_lossy(&ready.stdout);
    let hello: Value = serde_json::from_str(stdout.trim()).unwrap();
    assert_eq!(hello["event"], "hello");
    assert_eq!(hello["protocol_version"], 1);
    assert!(hello["engine"]["engine"].is_string(), "{hello}");
}

#[test]
fn a_closed_stdout_exits_with_the_disconnect_status() {
    let Served {
        _dir,
        mut child,
        stdin,
        stdout,
    } = Served::spawn();
    drop(stdout);
    let (stop, requests) = mpsc::channel();
    // Concurrent child launches can briefly inherit the dropped reader. Keep
    // writing in this one session until the closed pipe is actually observed.
    let writer = thread::spawn(move || keep_writing_state(stdin.unwrap(), requests));
    let status = wait_for_exit(&mut child);
    let _ = stop.send(());
    let (_stdin, write_error) = writer.join().unwrap();
    assert_eq!(status.unwrap().code(), Some(71));
    if let Some(error) = write_error {
        assert_eq!(error.kind(), io::ErrorKind::BrokenPipe);
    }
}

#[test]
fn undecodable_input_is_a_typed_error_and_the_session_continues() {
    let mut served = Served::spawn();
    let stdin = served.stdin.as_mut().unwrap();
    stdin.write_all(b"\xff\xfe\n").unwrap();
    let error = served.read();
    assert_eq!(error["event"], "error");
    assert_eq!(error["code"], "EX011");
    assert_eq!(served.call(json!({"command": "state"}))["event"], "state");
}

const LORENZ: &str = "model Lorenz
  input Real u;
  Real x(start = 1, fixed = true);
  Real y(start = 1, fixed = true);
  Real z(start = 1, fixed = true);
equation
  der(x) = 10 * (y - x) + u;
  der(y) = x * (28 - z) - y;
  der(z) = x * y - 8 / 3 * z;
end Lorenz;
";

/// Advance a held-input session to every time in `yields`; return the exact
/// state bits at each whole second in `report`.
fn lorenz_bits(solver: &str, yields: &[f64], report: &[f64]) -> Vec<[u64; 3]> {
    let mut served =
        Served::spawn_source(LORENZ, "Lorenz", &["--solver", solver, "--input", "u=0"]);
    let mut bits = Vec::new();
    for &time in yields {
        let event = served.call(json!({"command": "advance_to", "time": time}));
        assert_eq!(event["event"], "ok", "advance_to({time}): {event}");
        if report.iter().any(|t| t.to_bits() == time.to_bits()) {
            let state = served.call(json!({"command": "state"}));
            let values = &state["values"];
            bits.push(["x", "y", "z"].map(|name| values[name].as_f64().unwrap().to_bits()));
        }
    }
    bits
}

fn cadence(step: f64, offset: f64, end: f64) -> Vec<f64> {
    // Integer arithmetic so every cadence lands exactly on the whole seconds it reports.
    let per_second = (1.0 / step).round() as i64;
    let mut times: Vec<f64> = (1..=(end as i64) * per_second)
        .map(|k| k as f64 / per_second as f64 - if k % per_second == 0 { 0.0 } else { offset })
        .collect();
    times.dedup();
    times
}

/// Issue #513: with every input held, how often a client calls `advance_to`
/// must not change the trajectory. A poll is an observation, not a step
/// boundary, exactly as an output time is in a batch run.
#[test]
fn issue_513_live_advance_cadence_does_not_change_the_trajectory() {
    let report = [1.0, 2.0, 3.0, 4.0, 5.0];
    for solver in ["rk-like", "bdf", "velimplicit"] {
        let coarse = lorenz_bits(solver, &cadence(1.0, 0.0, 5.0), &report);
        for (label, yields) in [
            ("0.1 s", cadence(0.1, 0.0, 5.0)),
            ("0.05 s", cadence(0.05, 0.0, 5.0)),
            ("k*0.1+0.05 s", cadence(0.1, 0.05, 5.0)),
        ] {
            let fine = lorenz_bits(solver, &yields, &report);
            assert_eq!(
                coarse, fine,
                "{solver}: 1.0 s and {label} advance cadences must give bit-identical states at t = 1..5 s"
            );
        }
    }
}

/// The repeatability that already holds today and must keep holding: the same
/// cadence twice is bit-identical.
#[test]
fn issue_513_same_advance_cadence_is_bit_repeatable() {
    let report = [1.0, 2.0, 3.0, 4.0, 5.0];
    for solver in ["rk-like", "bdf", "velimplicit"] {
        let yields = cadence(0.1, 0.05, 5.0);
        assert_eq!(
            lorenz_bits(solver, &yields, &report),
            lorenz_bits(solver, &yields, &report),
            "{solver}: one cadence must be bit-repeatable"
        );
    }
}
