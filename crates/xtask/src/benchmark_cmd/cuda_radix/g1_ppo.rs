// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Strictly paired G1 training. Both arms run the same generated task and learner.

mod study;

use super::{
    CallPrecision, checked, compile_with_roots, prepare_resident_target,
    resident_sources::{modelica, subset},
};
use crate::benchmark_cmd::{microduck_cuda::hash, nabla::g1};
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};
use toml::{Table, Value};

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    #[command(subcommand)]
    command: Mode,
}

#[derive(clap::Subcommand, Clone, Debug, PartialEq, Eq)]
enum Mode {
    /// Compile the Modelica action, reset, reward and observation operators.
    Build {
        output: PathBuf,
        #[arg(long)]
        compiler: PathBuf,
        #[arg(long)]
        nvcc: PathBuf,
        #[arg(long)]
        msl: PathBuf,
        #[arg(long, default_value = "sm_86")]
        arch: String,
    },
    /// Check three captured intervals before timing a resident PPO workload.
    Run(Run),
    /// Validate and time both simulator orders for independent sampling streams.
    Study(study::Study),
}

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
struct Run {
    #[command(flatten)]
    workload: Workload,
    /// Rumoca split control build or the exact shared object from the capture.
    #[arg(long, group = "engine", required_unless_present = "nabla")]
    rumoca: Option<PathBuf>,
    #[arg(long, group = "engine", required_unless_present = "rumoca")]
    nabla: Option<PathBuf>,
    #[arg(long, default_value_t = 42)]
    seed: u32,
    /// Save rollout and parameter tensors during untimed validation.
    #[arg(long)]
    capture: Option<PathBuf>,
    /// Save evenly spaced whole batches from an untimed external rollout for scheduler calibration.
    #[arg(long, requires_all=["nabla", "capture"], value_parser=clap::value_parser!(u32).range(1..=32))]
    calibration_steps: Option<u32>,
}

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
struct Workload {
    /// Fresh external capture from verify nabla ... g1.
    reference: PathBuf,
    /// Directory created by cuda-g1-ppo build.
    task: PathBuf,
    /// Compiled PPO network, sampler, gradient, returns and update modules.
    #[arg(long)]
    policy: PathBuf,
    /// Directory with the common initial actor and critic weights.
    #[arg(long)]
    initial: PathBuf,
    #[arg(long)]
    cublaslt: PathBuf,
    #[arg(long,default_value_t=5,value_parser=clap::value_parser!(u32).range(1..=100))]
    samples: u32,
    #[arg(long,default_value_t=2,value_parser=clap::value_parser!(u32).range(1..=41))]
    updates: u32,
}

#[derive(Clone, Copy)]
enum Engine<'a> {
    Rumoca(&'a Path),
    Nabla(&'a Path),
}

fn worlds(reference: &Path) -> Result<u32> {
    match fs::metadata(reference.join("free/q.bin"))?.len() {
        144 => Ok(1),
        589824 => Ok(4096),
        _ => anyhow::bail!("expected a 1 or 4096 world G1 capture"),
    }
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    match &args.command {
        Mode::Build {
            output,
            compiler,
            nvcc,
            arch,
            msl,
        } => build(root, output, compiler, nvcc, arch, msl),
        Mode::Run(args) => {
            let engine = match (&args.rumoca, &args.nabla) {
                (Some(path), None) => Engine::Rumoca(path),
                (None, Some(path)) => Engine::Nabla(path),
                _ => anyhow::bail!("expected exactly one physics backend"),
            };
            let mut runner = command(
                root,
                &args.workload,
                engine,
                args.seed,
                args.capture.as_deref(),
            )?;
            if let Some(steps) = args.calibration_steps {
                runner.arg("--calibration-steps").arg(steps.to_string());
            }
            checked(&mut runner)
        }
        Mode::Study(args) => args.run(root),
    }
}

const BINDING: &str = "g1_task.cuh";

fn task_target(root: &Path, fixture: &Path, target: &Path) -> Result<()> {
    prepare_resident_target(
        root,
        fixture,
        target,
        CallPrecision::Binary32Wide,
        BINDING,
        &[],
    )?;
    let entry = target.join(format!("{BINDING}.jinja"));
    let bindings = fs::read_to_string(&entry)?;
    let adapter = fs::read_to_string(
        root.join("crates/rumoca-exec-cuda/templates/newton/walking_ports.cuh.jinja"),
    )?;
    fs::write(entry, format!("{bindings}\n{adapter}"))?;
    let manifest = target.join("target.toml");
    let mut table: Table = fs::read_to_string(&manifest)?.parse()?;
    table.remove("partials");
    table.insert("cuda_packed_calls".into(), Value::Boolean(true));
    let files = table["files"].as_array_mut().context("CUDA files")?;
    files.retain(|file| file["path"].as_str() == Some(BINDING));
    ensure!(files.len() == 1, "expected one task entry");
    fs::write(manifest, toml::to_string(&table)?)?;
    Ok(())
}

fn build(
    root: &Path,
    output: &Path,
    compiler: &Path,
    nvcc: &Path,
    arch: &str,
    msl: &Path,
) -> Result<()> {
    let start = Instant::now();
    let fixture = root.join("examples/benchmarks/unitree_g1");
    fs::create_dir(output)?;
    task_target(root, &fixture, &output.join("target"))?;
    let rig = output.join("sources/RumPakStd");
    subset(
        &root.join("modelica/packs/RumPakStd"),
        &rig,
        &[
            "package.mo",
            "Entities/package.mo",
            "Entities/UnitreeG1/package.mo",
            "Entities/UnitreeG1/Data.mo",
        ],
    )?;
    let standard = output.join("sources/Modelica");
    let icons = &["package.mo", "Icons.mo"];
    subset(
        &modelica(msl, icons).context("missing Modelica.Icons")?,
        &standard,
        icons,
    )?;
    compile_with_roots(
        compiler,
        output,
        &fixture,
        "G1WalkingTask",
        &[&rig, &standard],
    )?;
    let cubin = output.join("task.cubin");
    checked(
        Command::new(nvcc)
            .args(["-x", "cu", "--fmad=false", "--cubin"])
            .arg(format!("-arch={arch}"))
            .arg(output.join("generated").join(BINDING))
            .arg("-o")
            .arg(&cubin),
    )?;
    println!(
        "G1 task through cubin {:.3} s, SHA-256 {}",
        start.elapsed().as_secs_f64(),
        hash(&cubin)?
    );
    Ok(())
}

fn command(
    root: &Path,
    args: &Workload,
    engine: Engine<'_>,
    seed: u32,
    record: Option<&Path>,
) -> Result<Command> {
    let worlds = worlds(&args.reference)?;
    let capture = g1::inspect(&args.reference, worlds, false)?;
    let mut command = Command::new("cargo");
    g1::pin(&mut command, Some(&args.reference))?;
    command
        .current_dir(root)
        .args([
            "run",
            "--quiet",
            "--locked",
            "--profile",
            "msl-fast",
            "-p",
            "rumoca-exec-cuda",
            "--example",
            "g1_ppo",
            "--",
            "--reference",
        ])
        .arg(&args.reference)
        .arg("--worlds")
        .arg(worlds.to_string())
        .arg("--cases")
        .arg(capture.cases.join(","))
        .arg("--task")
        .arg(args.task.join("task.cubin"))
        .arg("--policy")
        .arg(&args.policy)
        .arg("--initial")
        .arg(&args.initial)
        .arg("--cublaslt")
        .arg(&args.cublaslt)
        .arg("--samples")
        .arg(args.samples.to_string())
        .arg("--seed")
        .arg(seed.to_string())
        .arg("--updates")
        .arg(args.updates.to_string());
    match engine {
        Engine::Nabla(nabla) => {
            capture.check_split_replay(&args.reference, nabla)?;
            command.arg("--nabla").arg(nabla.canonicalize()?);
        }
        Engine::Rumoca(path) => {
            command.arg("--rumoca").arg(path);
        }
    }
    if let Some(dir) = record {
        ensure!(!dir.try_exists()?, "capture directory must be fresh");
        command.arg("--capture").arg(dir);
    }
    Ok(command)
}
