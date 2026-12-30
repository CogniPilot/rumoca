// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run the same Modelica system identification workloads on a deployment device.

mod fit;
mod footprint;
mod launches;
mod machine;
mod plans;
mod schedule;
mod sequence;
pub(super) mod tune;

use super::cuda_radix::{CallPrecision, prepare_resident_target};
use crate::run_status;
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};
use toml::Table;

#[derive(clap::Args, Debug)]
pub(crate) struct Args {
    #[command(subcommand)]
    action: Action,
}

#[derive(clap::Subcommand, Debug)]
enum Action {
    /// Compile and time a calibration workload in a fresh directory.
    Identify(Measure),
    /// Refit an existing acquisition without access to the original hardware.
    Fit(fit::Args),
    /// Fit linear kernel launch costs and propose a checked map target.
    RankLaunches(launches::Args),
    /// Measure hidden-layer storage and replay costs from matched Nsight exports.
    ActivationCosts(schedule::ActivationCosts),
    /// Choose a schedule for a fixed batch or maximize aggregate training throughput.
    Schedule(schedule::Args),
    /// Check reverse sequence timing estimates against captured training runs.
    MeasureSequence(sequence::Args),
    /// Time schedule selection on previously recorded GPU trials.
    ReplaySearch(tune::replay::Args),
    /// Check matched compiled-stage estimates against reserved measurements.
    ReplayFootprint(footprint::Args),
    /// Replay all placements of a binary64 graph using measured CPU, GPU and link costs.
    VerifyPlacement(machine::Verify),
}

#[derive(clap::Args, Debug)]
struct Measure {
    /// An empty output path, created by the command.
    #[arg(long)]
    output: PathBuf,
    /// Compiled Rumoca command, by default found on PATH.
    #[arg(long, default_value = "rumoca")]
    compiler: PathBuf,
    #[arg(long, value_enum)]
    device: Device,
    /// Restrict CPU calibration to logical CPUs within the current affinity (e.g. 12-17).
    #[arg(long)]
    cpus: Option<String>,
    /// Timed measurements per launch shape after warmup.
    #[arg(long, default_value_t = 9, value_parser = clap::value_parser!(u32).range(3..=99))]
    repeats: u32,
    /// NVIDIA offline compiler.
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    /// Cross-compile for a specific SM version (e.g. sm_86) without opening a GPU context.
    #[arg(long, requires = "compile_only")]
    cuda_arch: Option<String>,
    /// Build the calibration program without measuring.
    #[arg(long)]
    compile_only: bool,
    /// Save raw observations without fitting a cost model.
    #[arg(long, conflicts_with = "compile_only")]
    capture_only: bool,
    #[command(flatten)]
    options: fit::Options,
}

#[derive(clap::ValueEnum, Clone, Copy, Debug, PartialEq, Eq)]
enum Device {
    /// Measure pointwise CUDA launch configurations in binary32.
    Cuda,
    /// Measure host cache access and compiled binary64 maps on Linux.
    Cpu,
    /// Measure CPU, CUDA, both transfer directions and placement in binary64 on Linux.
    Workstation,
}

fn device_events(sqlite: &Path, path: &Path, query: &str) -> Result<String> {
    let result = Command::new(sqlite)
        .args(["-batch", "-readonly", "-noheader", "-tabs"])
        .arg(path)
        .arg(query)
        .output()
        .context("starting sqlite3")?;
    ensure!(
        result.status.success(),
        "cannot read GPU events from {}: {}",
        path.display(),
        String::from_utf8_lossy(&result.stderr)
    );
    Ok(String::from_utf8(result.stdout)?)
}

fn stage(root: &Path, dir: &Path) -> Result<()> {
    fs::create_dir(dir)
        .with_context(|| format!("expected a fresh path for calibration at {}", dir.display()))?;
    let package = root.join("modelica/Rumoca/Compute/Identification");
    let sources = dir.join("src");
    fs::create_dir(&sources)?;
    for file in ["Probe.mo", "chain.mo"] {
        fs::copy(package.join(file), sources.join(file))?;
    }
    Ok(())
}

fn compile_cuda(root: &Path, args: &Measure, output: &Path) -> Result<()> {
    let target = output.join("target");
    let (precision, binding, kernel) = match args.device {
        Device::Cuda => (CallPrecision::Binary32Wide, "probe.cuh", "probe.cu"),
        Device::Workstation => (CallPrecision::Binary64, "probe64.cuh", "probe64.cu"),
        Device::Cpu => anyhow::bail!("CPU acquisition does not require CUDA"),
    };
    prepare_resident_target(
        root,
        &root.join("examples/benchmarks/compute_identification"),
        &target,
        precision,
        binding,
        &[kernel],
    )?;
    let path = target.join("target.toml");
    let mut manifest: Table = fs::read_to_string(&path)?.parse()?;
    manifest.remove("partials");
    let files = manifest["files"]
        .as_array_mut()
        .context("missing target files")?;
    files.retain(|file| {
        file["path"]
            .as_str()
            .is_some_and(|path| path == binding || path == kernel)
    });
    ensure!(files.len() == 2, "expected a call binding and a kernel");
    fs::write(path, toml::to_string(&manifest)?)?;
    let mut compiler = Command::new(&args.compiler);
    compiler
        .arg("compile")
        .arg(output.join("src/Probe.mo"))
        .arg("--source-root")
        .arg(output.join("src"))
        .args(["--model", "Rumoca.Compute.Identification.Probe"])
        .arg("--target")
        .arg(target)
        .arg("--output")
        .arg(output.join("generated"));
    run_status(compiler)?;
    let arch = if let Some(arch) = &args.cuda_arch {
        arch.clone()
    } else {
        let mut detect = probe(root);
        detect.arg("device").arg(output.canonicalize()?);
        run_status(detect)?;
        fs::read_to_string(output.join("architecture"))?
            .trim()
            .to_owned()
    };
    ensure!(
        arch.strip_prefix("sm_")
            .is_some_and(|v| !v.is_empty() && v.bytes().all(|c| c.is_ascii_digit())),
        "expected the CUDA architecture as sm_ followed by digits"
    );
    let mut nvcc = Command::new(&args.nvcc);
    nvcc.arg(format!("-arch={arch}"))
        .args(["--cubin", "--fmad=false", "-lineinfo", "-Xptxas=-v"])
        .arg(output.join("generated").join(kernel))
        .arg("-o")
        .arg(output.join("probe.cubin"));
    run_status(nvcc)
}

fn probe(root: &Path) -> Command {
    let mut command = Command::new("cargo");
    command.current_dir(root).args([
        "run",
        "--locked",
        "-p",
        "rumoca-exec-cuda",
        "--example",
        "compute_probe",
        "--",
    ]);
    command
}

fn identify(root: &Path, args: &Measure) -> Result<()> {
    if args.device != Device::Cuda {
        return machine::identify(root, args);
    }
    ensure!(args.cpus.is_none(), "--cpus requires cpu or workstation");
    ensure!(
        args.options.graph.modelica.is_none() || !(args.compile_only || args.capture_only),
        "--modelica requires fitting the measurements"
    );
    stage(root, &args.output)?;
    compile_cuda(root, args, &args.output)?;
    if args.compile_only {
        return Ok(());
    }
    let mut measure = probe(root);
    measure
        .arg("measure")
        .arg(args.output.canonicalize()?)
        .arg(args.repeats.to_string());
    run_status(measure)?;
    if args.capture_only {
        return Ok(());
    }
    fit::run(
        root,
        &fit::Args {
            input: args.output.clone(),
            output: args.output.join("fit"),
            compiler: args.compiler.clone(),
            replay: Vec::new(),
            options: args.options.clone(),
        },
    )
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    match &args.action {
        Action::Identify(config) => identify(root, config),
        Action::Fit(config) if config.input.join("topology.tsv").is_file() => {
            machine::fit(root, config)
        }
        Action::Fit(config) => fit::run(root, config),
        Action::RankLaunches(config) => launches::run(root, config),
        Action::ActivationCosts(config) => schedule::activation_costs(root, config),
        Action::Schedule(config) => schedule::run(root, config),
        Action::MeasureSequence(config) => sequence::run(config),
        Action::ReplaySearch(config) => tune::replay::run(root, config),
        Action::ReplayFootprint(config) => footprint::run(root, config),
        Action::VerifyPlacement(config) => machine::verify(root, config),
    }
}
