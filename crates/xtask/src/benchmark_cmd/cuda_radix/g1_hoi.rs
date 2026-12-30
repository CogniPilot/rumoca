// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Prepare the same 50 Hz motion and initial conditions for both training and evaluation.

#[cfg(test)]
mod tests;

use super::{
    CallPrecision, checked, compile_with_roots, g1_carry, g1_deployment, prepare_resident_target,
};
use crate::benchmark_cmd::{
    cuda_builds::ModuleBuild, g1_motion, host_operator::Program, microduck_cuda::hash,
};
use anyhow::{Context, Result, ensure};
use sha2::{Digest, Sha256};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const REFERENCE: &str = "cc8a1f0991dbf633736b4f374ae7ca879249d0cdfcc25e1fdc88b8fe2651df95";

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// New native run directory.
    output: PathBuf,
    /// Directory containing the unmodified OmniRetarget robot-object clip.
    #[arg(long)]
    clips: PathBuf,
    #[arg(long)]
    compiler: PathBuf,
    /// Screen the clip with a cuda-g1-carry --pullback physics module.
    #[arg(long, requires = "msl")]
    physics: Option<PathBuf>,
    /// Retarget the pinned clip to A3 Ultra P1 instead of running the G1 reference.
    #[arg(long, requires = "physics", conflicts_with = "compare")]
    agibot_mjcf: Option<PathBuf>,
    /// P1 STL directory for the articulated Lab rig.
    #[arg(long, requires = "agibot_mjcf")]
    meshes: Option<PathBuf>,
    /// Check the generated observation and reward operators against an ordered carry capture.
    #[arg(long, requires = "physics", value_name = "ORDERED_DIR")]
    compare: Option<PathBuf>,
    #[arg(long)]
    msl: Option<PathBuf>,
    #[arg(long, default_value = "sm_86")]
    arch: String,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    #[command(flatten)]
    build: ModuleBuild,
}

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Train {
    /// New output directory for learning curves and weights.
    output: PathBuf,
    /// Select the verified A3 Ultra task and physical model.
    #[arg(long)]
    agibot: bool,
    /// Screened cuda-g1-hoi directory with its matching task module.
    #[arg(long)]
    task: PathBuf,
    /// cuda-g1-carry module built with --pullback.
    #[arg(long)]
    physics: PathBuf,
    /// cuda-action-targets regression module.
    #[arg(long)]
    fit: PathBuf,
    /// cuda-action-targets projection module.
    #[arg(long)]
    targets: PathBuf,
    #[arg(long)]
    cublas: PathBuf,
    #[arg(long, default_value_t = 2048)]
    worlds: u32,
    #[arg(long, default_value_t = 600)]
    updates: u32,
    #[arg(long, default_value_t = 16384)]
    batch: u32,
    #[command(flatten)]
    actor: g1_motion::Actor,
    #[arg(long, default_value_t = 0)]
    seed: u32,
    /// Reuse the Lab launcher's prebuilt g1_adjoint binary for repeated local probes.
    #[arg(long)]
    trainer: Option<PathBuf>,
    /// Time a short run with the full replay allocation. Do not save weights.
    #[arg(long, value_parser=clap::value_parser!(u32).range(2..=32), conflicts_with="preview_checkpoint")]
    probe_updates: Option<u32>,
    /// Write a warmed complete-update sample for compute schedule. Use an odd probe count >= 3.
    #[arg(long, requires = "probe_updates", conflicts_with = "initial_policy")]
    record_execution: bool,
    /// Apply the world count and launch choices from compute schedule. Supply its selected physics module.
    #[arg(long, conflicts_with_all = ["record_execution", "initial_policy", "preview_checkpoint", "worlds", "checkpoint_span", "checkpoint_blocks_per_sm", "task_worlds_per_block"])]
    execution_plan: Option<PathBuf>,
    /// Use the same reverse partition and actor pullback as the robot study.
    #[arg(long, conflicts_with_all = ["execution_plan", "cache_products", "checked_input_slice", "serial_sampling", "checkpoint_span", "checkpoint_blocks_per_sm", "task_worlds_per_block", "preview_checkpoint"])]
    study_schedule: bool,
    /// Retain the actor's packed matrix products for the input pullback.
    #[arg(long, conflicts_with_all = ["execution_plan", "preview_checkpoint"])]
    cache_products: bool,
    /// Pin replay in host memory, or permit a measured plan to do so.
    #[arg(long, conflicts_with = "preview_checkpoint")]
    mapped_replay: bool,
    /// Bit i recomputes hidden layer i of the frozen actor during the input pullback.
    #[arg(long, requires = "cache_products", default_value_t = 0)]
    recompute_mask: u64,
    /// Probe and verify a smaller actor input pullback through the supplied cuBLAS library.
    #[arg(long, conflicts_with_all = ["execution_plan", "preview_checkpoint"])]
    checked_input_slice: bool,
    /// Generate replay indices and exploration noise just in time instead of during the previous fit.
    #[arg(long, conflicts_with_all = ["execution_plan", "preview_checkpoint"])]
    serial_sampling: bool,
    /// Pack this many independent scalar task rows per CUDA block. Physics still uses a warp per world.
    #[arg(long, default_value_t = 32, value_parser=clap::value_parser!(u32).range(1..=32))]
    task_worlds_per_block: u32,
    /// Override the compiled reverse partition. Zero selects split, positive spans join ticks.
    #[arg(long, value_parser=clap::value_parser!(u32).range(0..=4))]
    checkpoint_span: Option<u32>,
    /// Limit resident blocks for a joined reverse span. Zero uses the kernel's natural occupancy.
    #[arg(long, requires="checkpoint_span", value_parser=clap::value_parser!(u32).range(0..=32))]
    checkpoint_blocks_per_sm: Option<u32>,
    /// Stream this many sampled training worlds to poses.bin (off by default).
    #[arg(long, default_value_t = 0)]
    preview_worlds: u32,
    /// Warm start policy and its moving average. Critic, optimizer and replay are fresh.
    #[arg(long, conflicts_with = "preview_checkpoint")]
    initial_policy: Option<PathBuf>,
    /// Replay the policy and a sampled learner window without training.
    #[arg(long, requires = "preview_worlds")]
    preview_checkpoint: Option<PathBuf>,
}

pub(super) fn train(a: &Train) -> Result<()> {
    if a.agibot {
        let stamp = fs::read_to_string(a.task.join("agibot.sha256"))?;
        ensure!(
            stamp == artifacts(&a.task, &a.physics)?,
            "A3 task or physical module changed"
        );
    } else {
        ensure!(
            hash(&a.task.join("motion.f32"))? == REFERENCE,
            "unexpected reference motion"
        );
        check_screen(&a.task)?;
    }
    // The Lab launcher, checkpoint viewer and benchmark share the same task.
    // Reject concurrent allocations before launching another CUDA process.
    let task_lock = fs::File::open(a.task.join("task.cubin"))?;
    task_lock
        .try_lock()
        .context("carry task is busy, retry after the current run")?;
    let mut command = if let Some(trainer) = &a.trainer {
        Command::new(trainer.canonicalize()?)
    } else {
        let mut cargo = Command::new("cargo");
        cargo.args([
            "run",
            "--quiet",
            "--locked",
            "--profile",
            "msl-fast",
            "-p",
            "rumoca-exec-cuda",
            "--example",
            "g1_adjoint",
            "--",
        ]);
        cargo
    };
    command
        .arg(a.physics.canonicalize()?)
        .arg("--carry-train")
        .arg(&a.output)
        .arg(a.task.canonicalize()?)
        .arg(a.fit.canonicalize()?)
        .arg(a.targets.canonicalize()?)
        .arg(a.cublas.canonicalize()?)
        .arg(a.worlds.to_string())
        .arg(a.updates.to_string())
        .arg(a.batch.to_string())
        .arg(a.seed.to_string())
        .arg("--preview-worlds")
        .arg(a.preview_worlds.to_string());
    if let Some(count) = a.probe_updates {
        command.arg("--probe-updates").arg(count.to_string());
    }
    configure_execution(a, &mut command)?;
    if let Some(path) = &a.initial_policy {
        command.arg("--initial-policy").arg(path.canonicalize()?);
    }
    if let Some(path) = &a.preview_checkpoint {
        command
            .arg("--preview-checkpoint")
            .arg(path.canonicalize()?);
    }
    checked(&mut command)
}

fn configure_execution(a: &Train, command: &mut Command) -> Result<()> {
    if !a.actor.is_reference() {
        command.arg("--actor-hidden").arg(a.actor.csv());
    }
    command
        .arg("--task-worlds-per-block")
        .arg(a.task_worlds_per_block.to_string());
    if a.mapped_replay {
        command.arg("--mapped-replay");
    }
    if a.study_schedule {
        command.args([
            "--checkpoint-span",
            "0",
            "--cache-products",
            "--checked-input-slice",
        ]);
    }
    if a.cache_products {
        command.arg("--cache-products");
    }
    if a.recompute_mask != 0 {
        command
            .arg("--recompute-mask")
            .arg(a.recompute_mask.to_string());
    }
    if a.checked_input_slice {
        command.arg("--checked-input-slice");
    }
    if a.serial_sampling {
        command.arg("--serial-sampling");
    }
    if let Some(span) = a.checkpoint_span {
        command.arg("--checkpoint-span").arg(span.to_string());
    }
    if let Some(limit) = a.checkpoint_blocks_per_sm {
        command
            .arg("--checkpoint-blocks-per-sm")
            .arg(limit.to_string());
    }
    if let Some(path) = &a.execution_plan {
        command.arg("--execution-plan").arg(path.canonicalize()?);
    } else if a.record_execution {
        let count = a.probe_updates.context("calibration requires a probe")?;
        ensure!(count >= 3 && count % 2 == 1, "use an odd probe count >= 3");
    } else {
        return Ok(());
    }
    ensure!(
        a.preview_worlds == 0,
        "calibrate or apply a plan without the viewer"
    );
    // The physics binary and launch policy are candidates within the same
    // task. Keep the device, training data, optimizer and protocol fixed.
    let mut id = Sha256::new();
    id.update(b"carry-update-v3");
    if !a.actor.is_reference() {
        id.update(b"actor-hidden:");
        id.update(a.actor.csv());
    }
    id.update(crate::benchmark_cmd::nabla::g1::device_stamp(command)?);
    for path in [&a.fit, &a.targets, &a.cublas] {
        id.update(hash(path)?);
    }
    for name in [
        "motion.f32",
        "labels.f32",
        "valid.u8",
        "goal.f32",
        "task.cubin",
    ] {
        id.update(hash(&a.task.join(name))?);
    }
    for value in [a.updates, a.batch, a.seed, u32::from(a.agibot)] {
        id.update(value.to_le_bytes());
    }
    command
        .arg("--execution-id")
        .arg(format!("{:x}", id.finalize()))
        .arg("--physics-id")
        .arg(hash(&a.physics)?);
    Ok(())
}

fn artifacts(task: &Path, physics: &Path) -> Result<String> {
    let mut stamp = hash(physics)?;
    for name in [
        "motion.f32",
        "labels.f32",
        "valid.u8",
        "goal.f32",
        "task.cubin",
        "A3CarryPlant.mo",
    ] {
        stamp.push_str(&format!("\n{name} {}", hash(&task.join(name))?));
    }
    Ok(stamp)
}

fn retarget(root: &Path, args: &Args, raw: &Path, mjcf: &Path) -> Result<()> {
    let mut cmd = Command::new("cargo");
    cmd.args(["run", "--quiet", "--locked", "--release", "--manifest-path"])
        .arg(root.join("examples/benchmarks/agibot/Cargo.toml"))
        .arg("--")
        .arg(mjcf)
        .arg(&args.output)
        .arg("--poses")
        .arg(raw);
    if let Some(dir) = &args.meshes {
        cmd.arg("--meshes").arg(dir);
    }
    checked(&mut cmd)?;
    let physics = args.physics.as_ref().context("missing A3 physics")?;
    let profile = physics
        .parent()
        .context("missing A3 profile")?
        .join("profile/A3CarryPlant.mo");
    ensure!(
        hash(&profile)? == hash(&args.output.join("A3CarryPlant.mo"))?,
        "wrong A3 dynamics"
    );
    fs::copy(args.output.join("qpos.bin"), raw)?;
    Ok(())
}

fn motion(root: &Path, args: &Args) -> Result<()> {
    let poses = g1_motion::poses(&args.clips)?;
    let fixture = root.join("examples/benchmarks/unitree_g1/first_order/hoi");
    let rotation = root.join("modelica/Rumoca/LieGroups/SO3/Quat");
    let stage = tempfile::tempdir()?;
    let src = stage.path().join("src");
    fs::create_dir(&src)?;
    for name in ["product.mo", "log_map.mo", "inverse.mo", "normalize.mo"] {
        fs::copy(rotation.join(name), src.join(name))?;
    }
    let entry = "CarryMotion.mo";
    fs::copy(fixture.join(entry), src.join(entry))?;
    let program = Program {
        fixture: &fixture,
        model: "CarryMotion",
        entry,
        module: "motion",
        harness: "resample",
        template: None,
    };
    fs::create_dir(&args.output)?;
    let raw = stage.path().join("qpos.bin");
    fs::write(&raw, poses)?;
    if let Some(xml) = &args.agibot_mjcf {
        retarget(root, args, &raw, xml)?;
    }
    let output = stage.path().join("motion.f32");
    checked(
        program
            .compile(root, &args.compiler, stage.path())?
            .arg("qpos.bin")
            .arg(&output),
    )?;
    ensure!(
        args.agibot_mjcf.is_some() || hash(&output)? == REFERENCE,
        "motion reference differs from the pinned 50 Hz poses and rates"
    );
    fs::copy(output, args.output.join("motion.f32"))?;
    println!(
        "{}: 657 reference frames at 50 Hz, 43 coordinates and 41 velocities per frame",
        g1_motion::CLIP
    );
    Ok(())
}

fn compile_task(root: &Path, args: &Args, task: &Path) -> Result<()> {
    let fixture = root.join("examples/benchmarks/unitree_g1");
    let target = args.output.join("target");
    let binding = "g1_carry_task.cuh";
    prepare_resident_target(
        root,
        &fixture,
        &target,
        CallPrecision::Binary32Wide,
        binding,
        &[],
    )?;
    g1_deployment::task_policy(&target, &fixture.join("deployments/carry-task.toml"))?;
    let entry = target.join(format!("{binding}.jinja"));
    let source = fs::read_to_string(&entry)?;
    let mut ports = fs::read_to_string(fixture.join("first_order/hoi/start_ports.cuh.jinja"))?;
    ports.push_str(&fs::read_to_string(
        fixture.join("first_order/hoi/training_ports.cuh.jinja"),
    )?);
    fs::write(
        entry,
        format!("{{% set project_primal_calls = true %}}\n{source}\n{ports}"),
    )?;
    let msl = args.msl.as_deref().context("missing MSL root")?;
    let profile = args.agibot_mjcf.as_ref().map(|_| args.output.as_path());
    let (fixture, sources) = g1_carry::sources(root, &args.output, msl, profile)?;
    compile_with_roots(
        &args.compiler,
        &args.output,
        &fixture,
        "G1CarryTask",
        &sources.iter().map(PathBuf::as_path).collect::<Vec<_>>(),
    )?;
    checked(
        args.build
            .cubin(&args.nvcc, &args.arch)
            .arg(args.output.join("generated").join(binding))
            .arg("-o")
            .arg(task),
    )
}

fn adjoint(physics: &Path) -> Command {
    let mut cmd = Command::new("cargo");
    cmd.args([
        "run",
        "--quiet",
        "--locked",
        "--profile",
        "msl-fast",
        "-p",
        "rumoca-exec-cuda",
        "--example",
        "g1_adjoint",
        "--",
    ])
    .arg(physics);
    cmd
}

// Called only after the independent control, source and file checks in nabla::hoi.
pub(in crate::benchmark_cmd) fn assess_carry(
    task: &Path,
    physics: &Path,
    controls: &Path,
    agibot: bool,
) -> Result<()> {
    if agibot {
        ensure!(
            fs::read_to_string(task.join("agibot.sha256"))? == artifacts(task, physics)?,
            "A3 task or physical module changed"
        );
    }
    let ordered = controls.join("perturbed/ordered");
    g1_carry::check_task_files(&ordered)?;
    for corpus in ["perturbed", "bounds"] {
        checked(
            adjoint(physics)
                .arg("--carry")
                .arg(controls.join(corpus))
                .args(["--compare-orders", "--pullback"]),
        )?;
    }
    // Recompute and check the full reference tables without mutating the training assets.
    let replay = tempfile::tempdir()?;
    fs::copy(task.join("motion.f32"), replay.path().join("motion.f32"))?;
    checked(
        adjoint(physics)
            .arg("--starts")
            .arg(task.join("task.cubin"))
            .arg(replay.path())
            .arg(ordered),
    )?;
    for name in ["labels.f32", "goal.f32", "valid.u8"] {
        ensure!(
            hash(&task.join(name))? == hash(&replay.path().join(name))?,
            "assessment produced different {name}"
        );
    }
    Ok(())
}

fn screen(root: &Path, args: &Args, physics: &Path) -> Result<()> {
    let task = args.output.join("task.cubin");
    args.build
        .run(&args.nvcc, || compile_task(root, args, &task))?;
    checked(
        adjoint(physics)
            .arg("--starts")
            .arg(task)
            .arg(&args.output)
            .args(args.compare.iter()),
    )?;
    if args.agibot_mjcf.is_some() {
        let mask = fs::read(args.output.join("valid.u8"))?;
        ensure!(
            mask.len() == 657 && mask.contains(&1) && mask.iter().all(|x| *x <= 1),
            "invalid A3 contact starts"
        );
        fs::write(
            args.output.join("agibot.sha256"),
            artifacts(&args.output, physics)?,
        )?;
        Ok(())
    } else {
        check_screen(&args.output)
    }
}

fn check_screen(output: &Path) -> Result<()> {
    ensure!(
        hash(&output.join("labels.f32"))?
            == "7045a9ace2ee16013ad436b037d78db8f8e06645a688f43489c7a9d9b46b1a4d",
        "contact labels differ from the pinned clip"
    );
    ensure!(
        hash(&output.join("valid.u8"))?
            == "fc61e1663f3bdb2c352795c04f021ffc4587fa205ef2394c37fe35b8df014c4d",
        "admissible start indices differ from the pinned clip"
    );
    println!("All 7,227 contact labels and 657 start decisions match the upstream clip");
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    if let Some(dir) = &args.compare {
        g1_carry::check_task(dir)?;
    }
    motion(root, args)?;
    if let Some(physics) = &args.physics {
        screen(root, args, physics)?;
    }
    Ok(())
}
