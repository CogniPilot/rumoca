//! A direct `rumoca sim` runs to the model's `experiment(StopTime)` unless
//! `--t-end` is given.

use std::process::Command;

use tempfile::tempdir;

const SOURCE: &str = "model StopTimeFixture
  Real x(start = 1, fixed = true);
equation
  der(x) = -x;
  annotation(experiment(StopTime = 2.5));
end StopTimeFixture;
";

/// The end time a direct run reports and the last time its CSV samples.
fn simulated_end(extra: &[&str]) -> (String, f64) {
    let dir = tempdir().unwrap();
    let file = dir.path().join("StopTimeFixture.mo");
    std::fs::write(&file, SOURCE).unwrap();
    let csv = dir.path().join("result.csv");
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("sim")
        .arg(&file)
        .args(["--model", "StopTimeFixture", "--output"])
        .arg(&csv)
        .args(extra)
        .output()
        .unwrap_or_else(|err| panic!("run rumoca sim: {err}"));
    assert!(output.status.success(), "{output:?}");
    let stderr = String::from_utf8_lossy(&output.stderr);
    let Some(announced) = stderr
        .lines()
        .find(|line| line.starts_with("Simulating StopTimeFixture to t="))
    else {
        panic!("the run announces its end time: {stderr}");
    };
    let table = std::fs::read_to_string(&csv).unwrap();
    let Some(last) = table.lines().last() else {
        panic!("the CSV has samples");
    };
    let Some(time) = last.split(',').next().and_then(|cell| cell.parse().ok()) else {
        panic!("the last CSV row starts with its time: {last}");
    };
    (announced.to_string(), time)
}

#[test]
fn a_direct_run_uses_the_experiment_stop_time() {
    let (announced, time) = simulated_end(&[]);
    assert_eq!(announced, "Simulating StopTimeFixture to t=2.5...");
    assert!((time - 2.5).abs() < 1e-12, "last sample at {time}");
}

#[test]
fn an_explicit_end_time_overrides_the_experiment() {
    let (announced, time) = simulated_end(&["--t-end", "1"]);
    assert_eq!(announced, "Simulating StopTimeFixture to t=1...");
    assert!((time - 1.0).abs() < 1e-12, "last sample at {time}");
}

const WINDOW_SOURCE: &str = "model WindowFixture
  Real x(start = 1, fixed = true);
equation
  der(x) = -x;
  annotation(experiment(StartTime = 1, StopTime = 2.5));
end WindowFixture;
";

#[test]
fn a_direct_run_starts_at_the_experiment_start_time() {
    let dir = tempdir().unwrap();
    let file = dir.path().join("WindowFixture.mo");
    std::fs::write(&file, WINDOW_SOURCE).unwrap();
    let csv = dir.path().join("result.csv");
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .arg("sim")
        .arg(&file)
        .args(["--model", "WindowFixture", "--output"])
        .arg(&csv)
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let table = std::fs::read_to_string(&csv).unwrap();
    let times = table
        .lines()
        .skip(1)
        .filter_map(|row| row.split(',').next()?.parse::<f64>().ok())
        .collect::<Vec<_>>();
    assert!(
        (times[0] - 1.0).abs() < 1e-12,
        "first sample at {}",
        times[0]
    );
    assert!((times[times.len() - 1] - 2.5).abs() < 1e-12);
}

#[test]
fn a_direct_bench_uses_the_experiment_window() {
    let dir = tempdir().unwrap();
    let file = dir.path().join("WindowFixture.mo");
    std::fs::write(&file, WINDOW_SOURCE).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .args(["sim", "bench"])
        .arg(&file)
        .args(["--model", "WindowFixture", "--iterations", "1", "--json"])
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let report: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(report["t_end"], 2.5, "{report}");
    assert_eq!(report["last_final_time"], 2.5, "{report}");
}

const SOLVER_SOURCE: &str = "model SolverFixture
  Real x(start = 1, fixed = true);
equation
  der(x) = -x;
  annotation(experiment(StopTime = 0.5, Solver = \"rk-like\"));
end SolverFixture;
";

/// The solver a direct bench reports, with any extra arguments.
fn bench_solver(extra: &[&str]) -> serde_json::Value {
    let dir = tempdir().unwrap();
    let file = dir.path().join("SolverFixture.mo");
    std::fs::write(&file, SOLVER_SOURCE).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .args(["sim", "bench"])
        .arg(&file)
        .args(["--model", "SolverFixture", "--iterations", "1", "--json"])
        .args(extra)
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let report: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    report["solver"].clone()
}

#[test]
fn a_direct_bench_uses_the_experiment_solver() {
    // As `rumoca sim` does: the annotation decides unless `--solver` is given.
    assert_eq!(bench_solver(&[]), "rk-like");
    assert_eq!(bench_solver(&["--solver", "bdf"]), "bdf");
}

fn bench_in(dir: &std::path::Path, args: &[&str]) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .current_dir(dir)
        .args([
            "sim",
            "bench",
            "--solver",
            "rk-like",
            "--warmups",
            "0",
            "--iterations",
            "1",
            "--json",
        ])
        .args(args)
        .output()
        .unwrap()
}

#[test]
fn bench_checks_the_absolute_window_and_preserves_initial_samples() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    std::fs::write(root.join("WindowFixture.mo"), WINDOW_SOURCE).unwrap();
    let output = bench_in(root, &["WindowFixture.mo", "--t-end=1"]);
    assert!(output.status.success(), "{output:?}");
    let report: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(report["last_points"], 1);
    assert_eq!(report["last_final_time"], 1.0);
    for invalid in [
        "--t-end=0.9999999999999999",
        "--dt=0",
        "--rtol=-1",
        "--atol=NaN",
    ] {
        let output = bench_in(root, &["WindowFixture.mo", invalid]);
        assert!(!output.status.success(), "{invalid}: {output:?}");
    }
}

#[test]
fn bench_selects_caller_overrides_and_applies_scenario_parameters() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    std::fs::create_dir(root.join("project")).unwrap();
    std::fs::write(
        root.join("Lib.mo"),
        "package Lib constant Real k=2; end Lib;",
    )
    .unwrap();
    std::fs::write(
        root.join("Override.mo"),
        "model M parameter Real p=1; Real x(start=0,fixed=true); equation der(x)=Lib.k*p; end M;",
    )
    .unwrap();
    let path = "project/rumoca-scenario.toml";
    let args = ["Override.mo", "--source-root", "Lib.mo", "--config", path];
    let config = "source_roots=['missing-root']\n[rumoca]\nversion='1'\ntask='simulate'\n[model]\nfile='missing.mo'\nname='M'\n[sim]\ndt=0.1\nt_end=1.0\n[parameters]\n";
    std::fs::write(root.join(path), format!("{config}p=3\n")).unwrap();
    let valid = bench_in(root, &args);
    assert!(valid.status.success(), "{valid:?}");
    std::fs::write(root.join(path), format!("{config}wrong=3\n")).unwrap();
    let invalid = bench_in(root, &args);
    assert!(!invalid.status.success(), "{invalid:?}");
    let diagnostic = String::from_utf8_lossy(&invalid.stderr);
    assert!(
        diagnostic.contains("wrong") && diagnostic.contains("EX003"),
        "{diagnostic}"
    );
}

#[test]
fn scenario_runs_preserve_explicit_parameter_guard_retention() {
    let dir = tempdir().unwrap();
    let root = dir.path();
    std::fs::write(
        root.join("Branch.mo"),
        "model Branch
           parameter Real p=1;
           Real a, b, x(start=0,fixed=true);
         equation
           a=time+1;
           b=time+3;
           if p > 0 then der(x)=a; else der(x)=b; end if;
         end Branch;",
    )
    .unwrap();
    let path = "rumoca-scenario.toml";
    std::fs::write(
        root.join(path),
        "[rumoca]\nversion='1'\ntask='simulate'\n[model]\nfile='Branch.mo'\nname='Branch'\n[sim]\nsolver='rk-like'\ndt=0.1\nt_end=1.0\n[parameters]\np=-1\n",
    )
    .unwrap();

    let fixed = bench_in(root, &["--config", path]);
    assert!(!fixed.status.success(), "{fixed:?}");
    assert!(String::from_utf8_lossy(&fixed.stderr).contains("EX003"));
    let args = ["--config", path, "--retain-parameter-guards"];
    let bench = bench_in(root, &args);
    assert!(bench.status.success(), "{bench:?}");

    let run = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .current_dir(root)
        .args(["sim", "--output", "branch.csv"])
        .args(args)
        .output()
        .unwrap();
    assert!(run.status.success(), "{run:?}");
    let table = std::fs::read_to_string(root.join("branch.csv")).unwrap();
    let mut rows = table.lines();
    let header = rows.next().unwrap();
    let last = rows.next_back().unwrap();
    let column = header.split(',').position(|s| s == "x").unwrap();
    let x: f64 = last.split(',').nth(column).unwrap().parse().unwrap();
    // With p=-1 the active equation integrates time+3 from 0 to 1.
    assert!((x - 3.5).abs() < 1e-9, "last x was {x}");
}
