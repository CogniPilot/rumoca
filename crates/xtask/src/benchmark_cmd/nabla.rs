// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Invoke upstream robot benchmarks in their own environments, outside compilation.

pub(crate) mod g1;
mod hoi;
mod joystick;
mod microduck;
mod mimic;

use super::{cuda_builds::checked, git, is_checkout_root};
use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use std::{
    fs,
    path::{Path, PathBuf, absolute},
    process::Command,
};

pub(super) const ENGINE: &str = "ac6f419878f4da47dfe6859a8316b5a409fbd656";
pub(super) const NABLAPO: &str = "7519cca7154688844a46f1864e962f509298730f";
const MIMIC: &str = "98ff672828bdadd88753cb9eb3e40e76d7b8e7b6";

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// Local checkout of sailab-ai/NablaEngine, sailab-ai/NablaMimic or sailab-ai/NablaPO.
    checkout: PathBuf,
    /// New output directory for the reference results.
    output: PathBuf,
    /// Interpreter in the corresponding upstream environment.
    #[arg(long)]
    python: PathBuf,
    /// Validate an existing result in OUTPUT without running an upstream program.
    #[arg(long)]
    report_only: bool,
    #[command(subcommand)]
    benchmark: Benchmark,
}

#[derive(clap::Subcommand, Clone, Debug, Eq, PartialEq)]
enum Benchmark {
    /// Capture the G1 paper inputs and forward states for native replay.
    G1 {
        #[arg(long, default_value_t = 4096, value_parser = g1_width)]
        worlds: u32,
        /// Run MuJoCo Warp 3.17 on this exact NablaEngine capture.
        #[arg(long)]
        warp_inputs: Option<PathBuf>,
        /// Diagnostic only. Request Nabla's Newton tolerance and line-search cap in Warp.
        #[arg(long, requires = "warp_inputs")]
        align_solver_budget: bool,
        /// After timing, replay the split forward and check its intermediate data against JAX.
        #[arg(long, conflicts_with = "warp_inputs")]
        read_stages: bool,
        /// Reserve mf_s2 and mf_s3 for validation after development on mf_s0 and mf_s1.
        #[arg(long, conflicts_with = "warp_inputs")]
        held_out: bool,
    },
    /// 4096-world G1 forward and adjoint timings on both paper corpora.
    Engine,
    /// Native MuJoCo Warp 3.17.0 forward timings at the paper's procedure capacity.
    Warp,
    /// Verify MicroDuck BAM and time one control step with one and many worlds.
    Microduck {
        /// Number of distinct states in the batched measurement.
        #[arg(long, default_value_t = 8192, value_parser = clap::value_parser!(u32).range(64..))]
        worlds: u32,
    },
    /// Lift and carry a free box with the pinned G1 humanoid-object trainer.
    Hoi(hoi::Run),
    /// Upstream G1 joystick training with simulator gradients and domain randomization.
    Joystick(joystick::Run),
    /// Capture the unmodified joystick physics and its four-tick VJP on checked inputs.
    JoystickGradient(g1::walking::Request),
    /// Differentiate a full window of fixed actions through the upstream trainer.
    JoystickWindow(g1::window::Request),
    /// Time the same feedback update with captured draws in both engines.
    JoystickReplay(g1::window::replay::Request),
    /// Replay the pinned G1 policy fit on an existing joystick capture.
    ActorRegression {
        /// Directory recorded by joystick --capture-targets --capture-fit.
        #[arg(long)]
        capture: PathBuf,
        #[command(flatten)]
        native: joystick::NativeFit,
    },
    /// G1 LAFAN1 tracking. Measure update throughput or record full-clip returns.
    Mimic(mimic::Run),
}

fn g1_width(text: &str) -> Result<u32, String> {
    match text {
        "1" => Ok(1),
        "4096" => Ok(4096),
        _ => Err("use 1 world or the 4096-world G1 corpus".into()),
    }
}

fn verify_checkout(args: &Args) -> Result<PathBuf> {
    let (rev, paths) = match args.benchmark {
        Benchmark::Engine | Benchmark::Warp | Benchmark::G1 { .. } => (
            ENGINE,
            &["scripts/paper_bench", "fixtures", "benchmarks/data", "src"][..],
        ),
        Benchmark::Microduck { .. } => (
            ENGINE,
            &[
                "scripts/paper_bench",
                "scripts/bam_check.py",
                "fixtures",
                "src",
            ][..],
        ),
        Benchmark::Hoi(_)
        | Benchmark::Joystick(_)
        | Benchmark::JoystickGradient(_)
        | Benchmark::JoystickWindow(_)
        | Benchmark::JoystickReplay(_)
        | Benchmark::ActorRegression { .. } => {
            (NABLAPO, &["configs", "src", "requirements-lock.txt"][..])
        }
        Benchmark::Mimic(_) => (MIMIC, &["configs/lafan1_tracking.toml"][..]),
    };
    let dir = args.checkout.canonicalize()?;
    let mut status = vec!["status", "--porcelain", "--untracked-files=all", "--"];
    status.extend_from_slice(paths);
    ensure!(
        is_checkout_root(&dir)?
            && git(&dir, &["rev-parse", "HEAD"])? == rev
            && git(&dir, &status)?.is_empty(),
        "expected unchanged reference sources at {rev}"
    );
    Ok(dir)
}

fn reference_command(python: &Path, dir: &Path) -> Command {
    let mut cmd = Command::new(python);
    cmd.current_dir(dir)
        .env_remove("PYTHONPATH")
        .env("PYTHONNOUSERSITE", "1");
    cmd
}

fn invoke(args: &Args) -> Result<()> {
    let dir = verify_checkout(args)?;
    let output = absolute(&args.output)?;
    let python = absolute(&args.python)?;
    let reference = || reference_command(&python, &dir);
    if let Benchmark::Mimic(ref run) = args.benchmark
        && run.evaluate
    {
        return run.score(reference(), &output);
    }
    ensure!(!output.try_exists()?, "expected a fresh output directory");
    let mut cmd = reference();
    match args.benchmark {
        Benchmark::G1 {
            worlds,
            ref warp_inputs,
            align_solver_budget,
            read_stages,
            held_out,
        } => {
            let fixtures = crate::repo_root().join("examples/benchmarks/unitree_g1");
            g1::pin(&mut cmd, warp_inputs.as_deref())?;
            cmd.env("DK_ENGINE", "tree")
                .env("DK_FIXTURES", dir.join("fixtures/mjlab"))
                .env("XLA_PYTHON_CLIENT_PREALLOCATE", "false")
                .env_remove("PAPER_BENCH_QUICK");
            if let Some(inputs) = warp_inputs {
                let capture = g1::inspect(inputs, worlds, false)?;
                cmd.arg(fixtures.join("warp_reference.py"))
                    .arg("--cases")
                    .arg(capture.cases.join(","))
                    .arg("--inputs")
                    .arg(inputs.canonicalize()?);
                if align_solver_budget {
                    cmd.arg("--align-solver-budget");
                }
            } else {
                cmd.arg(fixtures.join("nabla_reference.py"))
                    .arg("--cases")
                    .arg(g1::corpora(held_out).join(","));
                if read_stages {
                    cmd.arg("--read-stages");
                }
            }
            cmd.arg("--worlds")
                .arg(worlds.to_string())
                .arg("--output")
                .arg(output);
        }
        Benchmark::Engine => {
            fs::create_dir_all(&output)?;
            cmd.env("DK_ENGINE", "tree")
                .env("DK_FIXTURES", dir.join("fixtures/mjlab"));
            cmd.args([
                "scripts/paper_bench/ours.py",
                "--corpora",
                "mf_s0,mf_s1",
                "--sweep",
                "",
                "--no-jac",
                "--out",
            ])
            .arg(output.join("engine.json"));
        }
        Benchmark::Warp => {
            fs::create_dir_all(&output)?;
            cmd.env_remove("PAPER_BENCH_QUICK")
                .args([
                    "scripts/paper_bench/mjw_native.py",
                    "--corpora",
                    "mf_s0,mf_s1",
                    "--capacity",
                    "procedure",
                    "--out",
                ])
                .arg(output.join("warp.json"));
        }
        Benchmark::Microduck { worlds } => {
            return microduck::invoke(&dir, &output, worlds, reference);
        }
        Benchmark::Hoi(ref run) => return run.invoke(cmd, &dir, &output),
        Benchmark::Joystick(ref run) => return run.invoke(cmd, &dir, &output),
        Benchmark::JoystickGradient(ref request) => return request.invoke(cmd, &dir, &output),
        Benchmark::JoystickWindow(ref request) => return request.invoke(cmd, &dir, &output),
        Benchmark::JoystickReplay(ref request) => return request.invoke(cmd, &dir, &output),
        Benchmark::ActorRegression {
            ref capture,
            ref native,
        } => {
            return joystick::compare_regression(cmd, &dir, capture, &output, native);
        }
        Benchmark::Mimic(ref run) => run.invoke(&mut cmd, &output)?,
    }
    checked(&mut cmd)
}

pub(crate) fn run(args: &Args) -> Result<()> {
    if let Benchmark::Mimic(ref run) = args.benchmark
        && let Some(baseline) = &run.against
    {
        return mimic::compare(&args.output, baseline);
    }
    if let Benchmark::Hoi(ref run) = args.benchmark
        && (!run.score_native.is_empty() || run.capture_controls)
    {
        ensure!(!args.report_only, "expected to run the reference evaluator");
        let dir = verify_checkout(args)?;
        let python = absolute(&args.python)?;
        let reference = || reference_command(&python, &dir);
        let output = absolute(&args.output)?;
        if run.capture_controls {
            return run.controls(reference, &dir, &output);
        }
        return run.score(reference(), &dir, &output);
    }
    if let Benchmark::Hoi(ref run) = args.benchmark
        && let Some(compiler) = &run.replay_with
    {
        ensure!(!args.report_only, "replay requires running the evaluator");
        let dir = verify_checkout(args)?;
        let cmd = reference_command(&absolute(&args.python)?, &dir);
        return run.replay(cmd, &dir, &absolute(&args.output)?, compiler);
    }
    if !args.report_only {
        invoke(args)?;
    }
    match args.benchmark {
        Benchmark::Engine => report_engine(&args.output),
        Benchmark::G1 {
            worlds,
            ref warp_inputs,
            align_solver_budget,
            held_out,
            ..
        } => {
            if let Some(inputs) = warp_inputs {
                let aligned = g1::compare(inputs, &args.output, worlds)?.aligned_budget;
                ensure!(
                    aligned == align_solver_budget,
                    "unexpected Warp solver budget"
                );
                Ok(())
            } else {
                let capture = g1::inspect(&args.output, worlds, false)?;
                ensure!(
                    capture.cases == g1::corpora(held_out),
                    "unexpected G1 corpus selection"
                );
                Ok(())
            }
        }
        Benchmark::Warp => report_warp(&args.output),
        Benchmark::JoystickGradient(ref request) => request.report(&args.output),
        Benchmark::JoystickWindow(ref request) => request.report(&args.output),
        Benchmark::JoystickReplay(ref request) => request.report(&args.output),
        Benchmark::ActorRegression { ref native, .. } => {
            native.verify(&args.output, 3)?;
            if native.enabled() {
                println!("Checked three native Adam updates against the original training scan");
                Ok(())
            } else {
                joystick::regression_timing(&args.output)
            }
        }
        Benchmark::Microduck { worlds } => microduck::report(&args.output, worlds),
        Benchmark::Hoi(ref run) => run.report(&args.output),
        Benchmark::Mimic(ref run) => run.report(&args.output),
        Benchmark::Joystick(joystick::Run {
            worlds, updates, ..
        }) => {
            let done =
                fs::read_to_string(args.output.join("DONE")).context("training did not finish")?;
            ensure!(
                done.trim().parse::<u32>()? == updates,
                "incomplete training run"
            );
            let log = fs::read_to_string(args.output.join("log.jsonl"))?;
            let rate = training_rate(&log, worlds, updates)?;
            if let Benchmark::Joystick(run) = &args.benchmark
                && !run.metadata(&args.output, &log)?
            {
                return Ok(());
            }
            println!(
                "{worlds} G1 worlds, {} measured updates, {rate:.1} environment steps/s (2 warmups)",
                updates - 2
            );
            Ok(())
        }
    }
}

fn report_warp(output: &Path) -> Result<()> {
    let data: serde_json::Value = serde_json::from_slice(&fs::read(output.join("warp.json"))?)?;
    let packages = &data["env"]["packages"];
    ensure!(
        data["part"] == "mjw_native"
            && data["env"]["quick"] == false
            && packages["mujoco"] == "3.17.0"
            && packages["mujoco-warp"] == "3.17.0"
            && matches!(
                packages["warp-lang"].as_str(),
                Some("1.18.0" | "1.18.0+cu12")
            )
            && data["nworld"] == 4096
            && data["iterations"] == 10
            && data["substeps"] == 4
            && data["procedure_capacity"]["source"] == "benchmarks/data/mjw_capacity.json"
            && data["errors"].as_object().is_some_and(|e| e.is_empty()),
        "unexpected G1 Warp versions, settings or errors"
    );
    for name in ["mf_s0", "mf_s1"] {
        let key = format!("{name}/procedure/nw4096");
        let ms = warp_forward(&data["cells"][&key], name)
            .with_context(|| format!("invalid Warp cell {key}"))?;
        println!(
            "{key}: forward {ms} ms, {:.1} control steps/s",
            4_096_000. / ms
        );
    }
    Ok(())
}

fn warp_forward(cell: &serde_json::Value, name: &str) -> Result<f64> {
    let stats = &cell["stats_last_substep"];
    let timing = &cell["graph_ctrlstep"];
    // As in the paper, hitting a solver or line-search iteration limit is allowed.
    // MuJoCo Warp 3.17.0 OverflowType.ITERATIONS and LS_ITERATIONS.
    const ITERATION_LIMITS: u64 = (1 << 9) | (1 << 10);
    ensure!(
        cell["corpus"]["name"] == name
            && cell["corpus"]["states"] == 4096
            && cell["corpus"]["tiled"] == false
            && cell["capacity"] == "procedure"
            && cell["nconmax"] == 24
            && cell["njmax"] == 128
            && cell["naconmax"] == 94687
            && cell.get("skipped").is_none()
            && stats["finite_worlds"] == 4096
            && stats["capacity_overflow_worlds"] == 0
            && stats["capacity_overflow"]
                .as_array()
                .is_some_and(Vec::is_empty)
            && stats["overflow_bits_or"]
                .as_u64()
                .is_some_and(|bits| bits & !ITERATION_LIMITS == 0),
        "unexpected corpus, capacity, overflow or nonfinite velocities"
    );
    timing["ms"]["median"]
        .as_f64()
        .filter(|ms| *ms > 0. && timing["kept_rounds"] == 5)
        .context("missing five-round forward timing")
}

fn report_engine(output: &Path) -> Result<()> {
    let data: serde_json::Value = serde_json::from_slice(&fs::read(output.join("engine.json"))?)?;
    let engine = &data["provenance"]["nablaengine"];
    ensure!(
        engine["commit"] == ENGINE[..7]
            && engine["dirty"] == false
            && data["provenance"]["environment"]["DK_ENGINE"] == "tree"
            && data["nworld"] == 4096
            && data["iterations"] == 10
            && data["substeps"] == 4
            && data["errors"]
                .as_object()
                .is_some_and(|errors| errors.is_empty()),
        "unexpected G1 engine revision, settings or errors"
    );
    for corpus in ["mf_s0/nw4096", "mf_s1/nw4096"] {
        let cell = &data["cells"][corpus];
        let forward = cell["fwd"]["ms"]["median"]
            .as_f64()
            .context("missing forward")?;
        let vjp = cell["exact"]["vjp"]["ms"]["median"]
            .as_f64()
            .context("missing VJP")?;
        ensure!(
            cell["finite_fwd"] == true
                && cell["exact"]["finite_bwd"] == true
                && cell["forward_info"]["unsupported_worlds"] == 0
                && forward > 0.
                && vjp > 0.,
            "invalid G1 physics result for {corpus}"
        );
        println!("{corpus}: forward {forward} ms, forward + exact adjoint {vjp} ms");
    }
    Ok(())
}

#[derive(Deserialize)]
struct Update {
    update: u32,
    env_steps: u64,
    wall_s: f64,
    actor_loss: f64,
    critic_loss: f64,
    physics_diag: Diagnostics,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Diagnostics {
    Reference {
        nonfinite_rows: u64,
        nonfinite_cotangent_rows: u64,
        replay_mismatch_worlds: u64,
    },
    Interval {
        rumoca: String,
    },
}

impl Diagnostics {
    fn valid(&self, interval: bool) -> bool {
        match self {
            Self::Reference {
                nonfinite_rows: 0,
                nonfinite_cotangent_rows: 0,
                replay_mismatch_worlds: 0,
            } => !interval,
            Self::Interval { rumoca } => interval && rumoca == "checked_at_close",
            _ => false,
        }
    }
}

fn training_rate(log: &str, worlds: u32, updates: u32) -> Result<f64> {
    measured_rate(log, worlds, updates, false)
}

fn measured_rate(log: &str, worlds: u32, updates: u32, interval: bool) -> Result<f64> {
    let mut wall = 0.;
    let mut warm = 0.;
    let mut count = 0_u32;
    let steps = 64 * u64::from(worlds);
    ensure!(
        steps != 0 && steps.checked_mul(u64::from(updates)).is_some(),
        "invalid rollout size"
    );
    for line in log.lines() {
        let u: Update = serde_json::from_str(line)?;
        let d = u.physics_diag;
        ensure!(
            count < updates
                && u.update == count
                && u.env_steps == steps * (1 + u64::from(count))
                && u.wall_s > wall
                && u.actor_loss.is_finite()
                && u.critic_loss.is_finite()
                && d.valid(interval),
            "invalid G1 training update {count}"
        );
        count += 1;
        wall = u.wall_s;
        if count == 2 {
            warm = wall;
        }
    }
    ensure!(count == updates && count > 2, "incomplete G1 training log");
    Ok((steps * u64::from(updates - 2)) as f64 / (wall - warm))
}

#[cfg(test)]
mod tests {
    use super::{training_rate, warp_forward};
    use serde_json::json;

    #[test]
    fn warp_allows_iteration_limits_but_rejects_overflow_or_missing_worlds() {
        let mut cell = json!({
            "corpus": {"name": "mf_s0", "states": 4096, "tiled": false},
            "capacity": "procedure", "nconmax": 24, "njmax": 128, "naconmax": 94687,
            "stats_last_substep": {"finite_worlds": 4096, "capacity_overflow_worlds": 0,
                "capacity_overflow": [], "overflow_bits_or": 1536},
            "graph_ctrlstep": {"ms": {"median": 2.0}, "kept_rounds": 5}
        });
        assert_eq!(warp_forward(&cell, "mf_s0").unwrap(), 2.);
        cell["stats_last_substep"]["overflow_bits_or"] = json!(1537);
        assert!(warp_forward(&cell, "mf_s0").is_err());
        cell["stats_last_substep"]["overflow_bits_or"] = json!(0);
        cell["stats_last_substep"]["finite_worlds"] = json!(4095);
        assert!(warp_forward(&cell, "mf_s0").is_err());
    }

    fn log() -> String {
        [5., 8., 8.2, 8.5]
            .iter()
            .enumerate()
            .map(|(i, wall)| {
                serde_json::json!({
                "update": i, "wall_s": wall, "env_steps": (i+1)*64*3,
                "actor_loss": 1, "critic_loss": 2,
                "physics_diag": {
                    "nonfinite_rows": 0, "nonfinite_cotangent_rows": 0, "replay_mismatch_worlds": 0
                }
            }).to_string()
            })
            .collect::<Vec<_>>()
            .join("\n")
    }

    #[test]
    fn uses_elapsed_training_time_after_two_complete_warmups() {
        assert_eq!(training_rate(&log(), 3, 4).unwrap(), 768.);
    }

    #[test]
    fn rejects_incomplete_mismatched_or_invalid_rollouts() {
        let log = log();
        assert!(training_rate(&log, 3, 5).is_err());
        assert!(training_rate(&log, 4, 4).is_err());
        let mismatch = log.replace(
            "\"replay_mismatch_worlds\":0",
            "\"replay_mismatch_worlds\":1",
        );
        assert!(training_rate(&mismatch, 3, 4).is_err());
        assert!(training_rate(&log.replace("8.5", "8.1"), 3, 4).is_err());
    }
}
