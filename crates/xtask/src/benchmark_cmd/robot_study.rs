// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Acquire matched robot training measurements and audit them without a GPU.

pub(crate) mod bench;
mod capture;
mod clock;
pub(crate) mod compile;
mod curve;
pub(super) mod machine;
mod microduck;
mod nabla;
mod native;
mod plan;
mod ppo;
mod report;
mod setup;
pub(super) mod telemetry;
#[cfg(test)]
mod tests;

use anyhow::{Context as _, Result, ensure};
use clap::ValueEnum;
use plan::{Case, Plan};
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeMap,
    ffi::OsStr,
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::{Instant, SystemTime, UNIX_EPOCH},
};

#[derive(clap::Args, Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct Args {
    /// Print planned cells, task definitions and coverage gaps without a GPU or downloads.
    #[arg(long, conflicts_with = "report")]
    plan: bool,
    /// Use short one-seed trials. Defaults to one world, or set --scale batch for a load test.
    #[arg(long)]
    smoke: bool,
    /// Fresh evidence directory. Defaults to target/robot-study/runs/<timestamp>.
    #[arg(long, value_name = "DIR")]
    output: Option<PathBuf>,
    /// Validate and reuse completed cells in --output, then retry unfinished ones.
    #[arg(long, requires = "output", conflicts_with = "report")]
    resume: bool,
    /// Recheck and tabulate one or more saved evidence directories. No GPU needed.
    #[arg(long, value_name = "DIR", num_args = 1..)]
    report: Vec<PathBuf>,
    /// Optional subset (default all). Repeat or separate with commas.
    #[arg(long, value_enum, value_delimiter = ',')]
    robot: Vec<Robot>,
    /// Optional training method subset.
    #[arg(long, value_enum, value_delimiter = ',')]
    method: Vec<Method>,
    /// Use single-world timings, paired batch sizes or both.
    #[arg(long, value_enum)]
    scale: Option<Scale>,
    /// Override the ∇PO batch width for a separate matched-width experiment.
    #[arg(long, value_name = "N", value_parser=clap::value_parser!(u32).range(2..=65536))]
    carry_worlds: Option<u32>,
    /// Select independent ∇PO seeds. Default 0,1,2. PPO uses the eight fixed benchmark seeds.
    #[arg(long, value_delimiter = ',', conflicts_with = "smoke")]
    carry_seeds: Vec<u32>,
    /// Train only the Rumoca ∇PO backend, skipping the external trainer and evaluator.
    #[arg(long, conflicts_with = "method")]
    native_only: bool,
    /// Keep ∇PO batch replay in mapped host memory for a separate native capacity experiment.
    #[arg(long, requires_all = ["native_only", "carry_worlds"])]
    mapped_replay: bool,
    /// Use existing reference installations, corpora and Cargo caches only.
    #[arg(long)]
    offline: bool,
    /// Shared tool and input cache. Defaults to target/robot-study/cache.
    #[arg(long, value_name = "DIR")]
    cache: Option<PathBuf>,
    /// Explicit root of the unpacked Modelica Standard Library 4.1.0.
    #[arg(long, value_name = "DIR")]
    msl: Option<PathBuf>,
    /// cuBLAS used by the native carry trainer. Defaults to the local CUDA installation.
    #[arg(long, value_name = "FILE")]
    cublas: Option<PathBuf>,
    /// Pinned AgiBot P1 MJCF, if already downloaded.
    #[arg(long, value_name = "FILE")]
    agibot_mjcf: Option<PathBuf>,
    #[command(flatten)]
    external: ppo::External,
    #[command(flatten)]
    nabla: nabla::External,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, ValueEnum, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub(crate) enum Robot {
    Agibot,
    G1,
    Microduck,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, ValueEnum, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
enum Method {
    Ppo,
    #[value(name = "nabla-po")]
    NablaPo,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
enum Scale {
    One,
    Batch,
    Both,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
enum Engine {
    Rumoca,
    Warp,
    Nabla,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
struct Sample {
    engine: Engine,
    seed: u64,
    block: String,
    transitions: u64,
    seconds: f64,
    evidence: PathBuf,
    quality: BTreeMap<String, f64>,
    #[serde(default)]
    curve: curve::Curve,
}

struct Context {
    root: PathBuf,
    out: PathBuf,
    modules: PathBuf,
    cache: PathBuf,
    xtask: PathBuf,
    machine: machine::Machine,
    nvcc: PathBuf,
    compiler: PathBuf,
    msl: PathBuf,
    cublas: PathBuf,
    agibot_mjcf: Option<PathBuf>,
    smoke: bool,
    offline: bool,
    native_only: bool,
    mapped_replay: bool,
    seeds: Vec<u64>,
    external: ppo::External,
    nabla: nabla::External,
}

impl Context {
    fn command(&self, program: impl AsRef<OsStr>) -> Command {
        let mut cmd = Command::new(program);
        cmd.current_dir(&self.root)
            .env("CUDA_VISIBLE_DEVICES", &self.machine.uuid)
            .env("CUDA_DEVICE_ORDER", "PCI_BUS_ID");
        if self.offline {
            cmd.env("CARGO_NET_OFFLINE", "true")
                .env("PIP_NO_INDEX", "1")
                .env("UV_OFFLINE", "1")
                .env("HF_HUB_OFFLINE", "1");
        }
        cmd
    }

    fn xtask(&self) -> Command {
        self.command(&self.xtask)
    }

    fn exec(&self, cmd: &mut Command, log: &str) -> Result<()> {
        let path = self.out.join(log);
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)?;
        }
        println!("  {log}");
        let file =
            fs::File::create_new(&path).with_context(|| format!("create {}", path.display()))?;
        let started = SystemTime::now();
        let start = Instant::now();
        let status = cmd
            .stdout(file.try_clone()?)
            .stderr(file)
            .status()
            .with_context(|| format!("start {:?} for {}", cmd.get_program(), path.display()))?;
        capture::trace(self, cmd, log, status, started, start.elapsed())?;
        ensure!(
            status.success(),
            "{log} exited with {status}. See {}",
            path.display()
        );
        Ok(())
    }

    fn measure(&mut self, case: &Case) -> Result<Vec<Sample>> {
        self.seeds.clone_from(&case.seeds);
        match (case.method, case.engines.as_slice()) {
            (Method::Ppo, _) => ppo::run(self, case.robot, case.worlds),
            (Method::NablaPo, [Engine::Nabla]) if case.robot == Robot::Microduck => {
                microduck::run(self, case.worlds)
            }
            (Method::NablaPo, [Engine::Rumoca]) if case.robot == Robot::Microduck => {
                microduck::native(self, case.worlds)
            }
            (Method::NablaPo, [Engine::Nabla]) => {
                native::plant(self, case.robot)?;
                nabla::run(self, case.robot, case.worlds)
            }
            (Method::NablaPo, [Engine::Rumoca]) => native::run(self, case.robot, case.worlds),
            _ => anyhow::bail!("unknown training backend"),
        }
    }
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let root = root.canonicalize()?;
    let base = crate::verify_cmd::cargo_target_dir(&root).join("robot-study");
    if !args.report.is_empty() {
        ensure!(
            args == &Args {
                report: args.report.clone(),
                output: args.output.clone(),
                ..Args::default()
            },
            "--report takes only input paths and optional --output"
        );
        return report::compare(args, &base);
    }
    let plan = Plan::new(args)?;
    plan.show();
    if args.plan {
        return Ok(());
    }
    acquire(&root, &base, args, plan)?;
    Ok(())
}

fn acquire(root: &Path, base: &Path, args: &Args, plan: Plan) -> Result<(PathBuf, PathBuf)> {
    ensure!(
        !plan.cases.is_empty(),
        "no measured backend for this selection"
    );
    let time = SystemTime::now().duration_since(UNIX_EPOCH)?.as_millis();
    let dir = args
        .output
        .clone()
        .unwrap_or_else(|| base.join("runs").join(time.to_string()));
    let out = capture::directory(&dir, args.resume)?;
    println!("Study directory {}", out.display());
    let mut context = setup::prepare(root, &out, base, args, &plan)?;
    let lock = fs::File::create(out.join("study.lock"))?;
    lock.try_lock()
        .context("another study is writing this run")?;
    let _cache_lock = setup::lock(&context)?;
    let bundle = out.join("evidence");
    let manifest = capture::manifest(&context, &bundle, plan, args)?;
    println!("Evidence at {}", bundle.display());
    let mut completed = Vec::new();
    for (i, case) in manifest.plan.cases.iter().enumerate() {
        println!("[{}/{}] {}", i + 1, manifest.plan.cases.len(), case.id());
        let result = capture::acquire(&mut context, &out, case, &manifest)?;
        completed.push(result);
        report::write(&bundle, &manifest, &completed)?;
    }
    println!("Verified report at {}", bundle.join("report.md").display());
    Ok((out, context.compiler))
}
