// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A small numerical gate on the checked Modelica functions used by a
//! differentiable control interval. No trace or external engine is needed.
mod calibration;
#[cfg(test)]
mod tests;

use super::g1_deployment::{self, Policy, Program};
use super::{
    CallPrecision, NEWTON_TEMPLATES, checked, compile_with_roots, g1, prepare_resident_target,
};
use crate::benchmark_cmd::{
    cuda_builds::split_compile, microduck_cuda::hash, nabla::g1 as reference,
};
use anyhow::{Result, ensure};
use sha2::{Digest, Sha256};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
#[command(group(clap::ArgGroup::new("execution").args(["step", "objective"])))]
#[command(group(clap::ArgGroup::new("trajectory").args(["walking_reference", "window_reference"])))]
pub(crate) struct Args {
    /// Fresh build directory.
    output: PathBuf,
    #[arg(long)]
    compiler: PathBuf,
    /// Modelica Standard Library source root.
    #[arg(long)]
    msl: PathBuf,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    #[arg(long, default_value = "sm_86")]
    arch: String,
    #[arg(long)]
    full_source_roots: bool,
    #[arg(long)]
    compile_only: bool,
    /// Compare both AD directions with paired GPU measurements and verify the selected schedule.
    #[arg(long, conflicts_with_all = ["execution", "compile_only", "replay", "deployment"])]
    tune_ad: bool,
    /// Exercise the complete implicit step, including contacts.
    #[arg(long)]
    step: bool,
    /// Exercise the NablaPO walking task with the XLA comparison math settings.
    #[arg(long, conflicts_with = "step")]
    objective: bool,
    /// Build the training module without the separate 225-output objective probe.
    #[arg(long, requires_all = ["objective", "compile_only"], conflicts_with_all = ["step", "replay"])]
    window_only: bool,
    /// Connect the objective to a checked four-tick physics module for the full task pullback.
    #[arg(long, requires_all = ["objective","trajectory"])]
    interval_cubin: Option<PathBuf>,
    /// Checked Nabla g1 capture from the reference command. Enables a four-step VJP comparison.
    #[arg(long, requires = "execution", conflicts_with = "compile_only")]
    reference: Option<PathBuf>,
    /// Time the resident forward and recorded forward + VJP after exact replay succeeds.
    #[arg(long, requires_all = ["step", "reference"], conflicts_with_all = ["compile_only", "objective"])]
    time_interval: bool,
    /// Also compare the walking recipe on the same inputs (joystick-gradient capture).
    #[arg(long, requires = "reference")]
    walking_reference: Option<PathBuf>,
    /// Checked joystick-window capture for a complete return and its derivative.
    #[arg(long, requires="interval_cubin", conflicts_with_all=["compile_only","reference"])]
    window_reference: Option<PathBuf>,
    /// Replay the selected schedule from cargo xtask compute schedule for this exact deployment.
    #[arg(long, requires = "train_output", conflicts_with_all = [
        "checkpoint_mib", "checkpoint_profile", "checkpoint_span", "checkpoint_blocks_per_sm",
        "slope_mib", "interpolate_slopes"
    ])]
    execution_plan: Option<PathBuf>,
    /// Shared budget in MiB for physics checkpoints and saved policy derivatives.
    #[arg(long, requires = "window_reference")]
    checkpoint_mib: Option<u32>,
    /// Reserve part of the shared budget for policy slopes during calibration.
    #[arg(long,requires_all=["checkpoint_mib","update"], conflicts_with="checkpoint_profile")]
    slope_mib: Option<u32>,
    /// A timing table or a directory containing independent calibration runs.
    /// With --train-output and --checkpoint-mib, omit this flag to record a run.
    #[arg(long, requires_all = ["checkpoint_mib", "update"])]
    checkpoint_profile: Option<PathBuf>,
    /// Price intermediate policy prefixes between matching measured curves.
    #[arg(long, requires = "checkpoint_profile", conflicts_with_all = ["slope_mib", "checkpoint_span"])]
    interpolate_slopes: bool,
    /// Calibrate a compiled reverse grouping. Zero requests separate kernels.
    #[arg(
        long,
        requires = "checkpoint_mib",
        conflicts_with = "checkpoint_profile"
    )]
    checkpoint_span: Option<u32>,
    /// Cap concurrent blocks per SM for joined reverse launches only.
    #[arg(long, requires = "checkpoint_span", conflicts_with = "checkpoint_profile", value_parser = clap::value_parser!(u32).range(1..=32))]
    checkpoint_blocks_per_sm: Option<u32>,
    /// Closed-loop policy. Supply fit.cubin, targets.cubin and a trusted cuBLAS library.
    #[arg(long,requires="window_reference",num_args=3,value_names=["FIT","TARGETS","CUBLAS"])]
    policy_modules: Vec<PathBuf>,
    /// Matrix reduction settings for closed-loop replay on a different target.
    #[arg(long, requires = "policy_modules")]
    policy_deployment: Option<PathBuf>,
    /// Fit both learners and compare their parameter and optimizer state.
    #[arg(long, requires = "policy_modules")]
    update: bool,
    /// Replay the first learner update this many times after warmup.
    #[arg(long, requires = "update", value_parser=clap::value_parser!(u32).range(1..=1000))]
    timing_repeats: Option<u32>,
    /// After checking parity, train on consecutive live updates and save the policy here.
    #[arg(long, requires_all = ["train_updates","sampler","update"])]
    train_output: Option<PathBuf>,
    /// Include fresh GPU draws, FIFO collection, forward and reverse physics, and both optimizers.
    #[arg(long, requires = "train_output", conflicts_with = "timing_repeats", value_parser = clap::value_parser!(u32).range(3..=6000))]
    train_updates: Option<u32>,
    /// Allocate the full collector FIFO even in a short throughput run.
    #[arg(long, requires = "train_updates")]
    full_replay: bool,
    /// Compiled cuda-policy-sampler module for live training.
    #[arg(long, requires = "train_updates")]
    sampler: Option<PathBuf>,
    #[arg(long, default_value_t = 1)]
    worlds: u32,
    /// Target deployment for the selected physics, task or operator module.
    #[arg(long)]
    deployment: Option<PathBuf>,
    /// Recheck the existing step cubin on another trace without compiling.
    #[arg(long,requires="execution",conflicts_with_all=["compile_only","deployment"])]
    replay: bool,
}

// Complete Real-valued tensor entries with a smooth domain at the check points.
const CHECKS: &[&str] = &[
    "COMBINE",
    "SCALE",
    "ACCUMULATE",
    "RECIPROCAL",
    "PULLBACK",
    "CURVATURE",
    "APPLYCURVATURE",
    "RANKUPDATE",
    "LOSS",
    "BASEAXES",
    "BASERHS",
    "EFFORT",
    "PLACE",
    "DESCEND",
    "SPATIAL",
    "ASCEND",
    "HINGE",
    "MOMENTUM",
    "MASS",
    "REFERENCE",
    "JACOBIAN",
    "GEOMPOSE",
    "ROOTDIRECTION",
    "DESCENDDIRECTION",
    "WORK",
    "LOCALFRAME",
    "OBSERVEDROOT",
    "OBSERVEDCHILD",
    "FIRSTMOMENT",
    "SUBTREECENTER",
    "CENTERVELOCITY",
    "TURN",
];

fn operators(root: &Path, args: &Args) -> Result<()> {
    let target = args.output.join("target");
    let fixture = root.join("examples/benchmarks/unitree_g1");
    let binding = "g1_tree.cuh";
    prepare_resident_target(
        root,
        &fixture,
        &target,
        CallPrecision::Binary32Wide,
        binding,
        &[],
    )?;
    if let Some(deployment) = args.deployment.as_deref() {
        g1_deployment::task_policy(&target, deployment)?;
    }
    let entry = target.join(format!("{binding}.jinja"));
    let source = fs::read_to_string(&entry)?;
    let sensitivity = fs::read_to_string(fixture.join("g1_sensitivity.cuh.jinja"))?;
    let ports = fs::read_to_string(root.join(NEWTON_TEMPLATES).join("pullback_ports.cuh.jinja"))?;
    let header = format!(
        "{{% set project_primal_calls = true %}}\n{{% set reverse_operators = {CHECKS:?} + [\"FLOORWITNESS\", \"PAIRWITNESS\"] %}}"
    );
    let timing = format!("{{% set time_products = {} %}}", args.tune_ad);
    fs::write(
        entry,
        format!("{sensitivity}\n{header}\n{timing}\n{source}\n{ports}"),
    )?;
    let sources = g1::sources(root, &args.output, &args.msl, args.full_source_roots)?;
    compile_with_roots(
        &args.compiler,
        &args.output,
        &fixture,
        "G1Sensitivity",
        &sources.iter().map(PathBuf::as_path).collect::<Vec<_>>(),
    )
}

fn objective(root: &Path, args: &Args) -> Result<()> {
    let target = args.output.join("target");
    let fixture = root.join("examples/benchmarks/unitree_g1");
    let binding = "g1_joystick.cuh";
    prepare_resident_target(
        root,
        &fixture,
        &target,
        CallPrecision::Binary32Wide,
        binding,
        &[],
    )?;
    let policy = fixture.join("deployments/rtx3090-objective.toml");
    if let Some(deployment) = args
        .deployment
        .as_deref()
        .or_else(|| (args.arch == "sm_86").then_some(policy.as_path()))
    {
        g1_deployment::task_policy(&target, deployment)?;
    }
    let entry = target.join(format!("{binding}.jinja"));
    let source = fs::read_to_string(&entry)?;
    let ports = fs::read_to_string(fixture.join("first_order/task_ports.cuh.jinja"))?;
    let window = fs::read_to_string(fixture.join("first_order/window_ports.cuh.jinja"))?;
    let window_only = args.window_only;
    fs::write(
        entry,
        format!(
            "{{% set project_primal_calls = true %}}\n{{% set window_only = {window_only} %}}\n\
             {source}\n{ports}\n{window}"
        ),
    )?;
    let sources = g1::sources(root, &args.output, &args.msl, args.full_source_roots)?;
    compile_with_roots(
        &args.compiler,
        &args.output,
        &fixture,
        "G1Joystick",
        &sources.iter().map(PathBuf::as_path).collect::<Vec<_>>(),
    )
}

fn step(root: &Path, args: &Args) -> Result<()> {
    let fixture = root.join("examples/benchmarks/unitree_g1");
    let policy = fixture.join("deployments/rtx3090-adjoint.toml");
    ensure!(
        args.arch == "sm_86" || args.deployment.is_some(),
        "supply --deployment for {}",
        args.arch
    );
    g1_deployment::stage(
        root,
        &fixture,
        &args.output.join("target"),
        "g1_tree.cuh",
        Policy {
            program: Program::Adjoint,
            integer: None,
            deployment: Some(args.deployment.as_deref().unwrap_or(&policy)),
            warp_maps: false,
        },
    )?;
    let sources = g1::sources(root, &args.output, &args.msl, args.full_source_roots)?;
    compile_with_roots(
        &args.compiler,
        &args.output,
        &fixture,
        "G1Sensitivity",
        &sources.iter().map(PathBuf::as_path).collect::<Vec<_>>(),
    )
}

fn compile(root: &Path, args: &Args, cubin: &Path) -> Result<()> {
    fs::create_dir(&args.output)?;
    let start = Instant::now();
    let mut command = Command::new(&args.nvcc);
    if args.step {
        step(root, args)?;
        split_compile(&mut command);
    } else if args.objective {
        objective(root, args)?;
        split_compile(&mut command);
        // Match the pinned XLA task arithmetic. The physical solver has a
        // separate numerical contract and retains its own division rules.
        command.args(["--prec-div=false", "--prec-sqrt=false"]);
    } else {
        operators(root, args)?;
    }
    let generated = start.elapsed();
    checked(
        command
            .args(["-std=c++17", "-x", "cu", "--fmad=false", "--cubin"])
            .arg(format!("-arch={}", args.arch))
            .arg(args.output.join(if args.objective {
                "generated/g1_joystick.cuh"
            } else {
                "generated/g1_tree.cuh"
            }))
            .arg("-o")
            .arg(cubin),
    )?;
    println!(
        "Modelica to CUDA {:.3} s, through cubin {:.3} s",
        generated.as_secs_f64(),
        start.elapsed().as_secs_f64()
    );
    Ok(())
}

// Bundle the pinned device and driver, reference adapter, executable modules,
// math library and matrix schedule. The profile matches shape separately,
// leaving random samples and starting weights free for validation.
fn checkpoint_id(args: &Args, window: &Path, physics: &Path, deployment: &Path) -> Result<String> {
    let mut id = Sha256::new();
    let inputs = [
        window.join("provenance.tsv"),
        window.join("identity.tsv"),
        args.output.join("objective.cubin"),
        physics.to_path_buf(),
        deployment.to_path_buf(),
    ];
    for file in inputs.iter().chain(&args.policy_modules) {
        id.update(hash(file)?);
    }
    if let (Some(count), Some(sampler)) = (args.train_updates, args.sampler.as_ref()) {
        id.update(b"live-joystick-v1");
        id.update(hash(sampler)?);
        if args.full_replay {
            id.update(b"full-replay");
        } else {
            id.update(count.to_le_bytes());
        }
    }
    Ok(format!("{:x}", id.finalize()))
}

fn checkpoint_arguments(
    args: &Args,
    command: &mut Command,
    window: &Path,
    physics: &Path,
    deployment: &Path,
) -> Result<()> {
    if let Some(plan) = &args.execution_plan {
        let id = checkpoint_id(args, window, physics, deployment)?;
        command
            .arg("--execution-plan")
            .arg(plan.canonicalize()?)
            .arg(id);
        return Ok(());
    }
    let Some(mib) = args.checkpoint_mib else {
        return Ok(());
    };
    command.arg("--checkpoint-mib").arg(mib.to_string());
    if let Some(slopes) = args.slope_mib {
        ensure!(
            slopes <= mib,
            "policy reservation exceeds checkpoint budget"
        );
        command.arg("--slope-mib").arg(slopes.to_string());
    }
    if let Some(span) = args.checkpoint_span {
        command.arg("--checkpoint-span").arg(span.to_string());
    }
    if let Some(limit) = args.checkpoint_blocks_per_sm {
        ensure!(
            args.checkpoint_span.is_some_and(|s| s > 0),
            "a reverse occupancy limit requires a joined checkpoint span"
        );
        command
            .arg("--checkpoint-blocks-per-sm")
            .arg(limit.to_string());
    }
    if args.update {
        let id = checkpoint_id(args, window, physics, deployment)?;
        eprintln!("checkpoint deployment {id}");
        if let Some(profile) = &args.checkpoint_profile {
            command
                .arg("--checkpoint-profile")
                .arg(profile.canonicalize()?)
                .arg(id);
            if args.interpolate_slopes {
                command.arg("--interpolate-slopes");
            }
        } else if args.train_updates.is_some() {
            command.arg("--measure-checkpoints").arg(id);
        }
    }
    Ok(())
}

fn window_arguments(root: &Path, args: &Args, command: &mut Command, window: &Path) -> Result<()> {
    let Some(physics) = &args.interval_cubin else {
        anyhow::bail!("a window needs the interval cubin");
    };
    let (h, seed, policy, update) = reference::window::check(window, args.worlds)?;
    ensure!(
        !args.update || update,
        "an update requires a joystick-window --policy --update capture"
    );
    anyhow::ensure!(
        policy == (args.policy_modules.len() == 3),
        "only closed-loop windows require --policy-modules FIT TARGETS CUBLAS"
    );
    reference::pin(command, Some(window))?;
    command
        .arg("--window")
        .arg(physics.canonicalize()?)
        .arg(window.canonicalize()?)
        .arg(args.worlds.to_string())
        .arg(h.to_string());
    let default = root.join("examples/benchmarks/unitree_g1/deployments/rtx3090-policy.toml");
    let deployment = args.policy_deployment.as_deref().unwrap_or(&default);
    checkpoint_arguments(args, command, window, physics, deployment)?;
    for path in &args.policy_modules {
        command.arg(path.canonicalize()?);
    }
    if policy {
        command.arg(deployment.canonicalize()?);
    }
    if args.update {
        command
            .arg("--update")
            .arg(args.timing_repeats.unwrap_or(0).to_string());
        if let (Some(count), Some(sampler), Some(output)) =
            (args.train_updates, &args.sampler, &args.train_output)
        {
            ensure!(
                h == 64 && args.worlds <= 4096,
                "live joystick training needs 64 decisions and at most 4096 worlds"
            );
            ensure!(
                !output.try_exists()?,
                "training output must be a fresh directory"
            );
            let sampler = sampler.canonicalize()?;
            eprintln!("sampler {} sha256 {}", sampler.display(), hash(&sampler)?);
            command
                .arg("--train")
                .arg(count.to_string())
                .arg(seed.to_string())
                .arg(sampler)
                .arg(std::path::absolute(output)?);
            if args.full_replay {
                command.arg("--full-replay");
            }
        }
    }
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    if args.tune_ad {
        return calibration::run(root, args);
    }
    let (artifact, example) = if args.step {
        ("adjoint.cubin", "g1_adjoint")
    } else if args.objective {
        ("objective.cubin", "g1_adjoint")
    } else {
        ("pullback.cubin", "check_pullbacks")
    };
    let cubin = args.output.join(artifact);
    if !args.replay {
        compile(root, args, &cubin)?;
    }
    if args.compile_only {
        return Ok(());
    }
    let mut command = Command::new("cargo");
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
            example,
            "--",
        ])
        .arg(cubin.canonicalize()?);
    if let Some(window) = &args.window_reference {
        window_arguments(root, args, &mut command, window)?;
    } else if args.step || args.objective {
        if args.step {
            command.arg(root.join("modelica/packs/RumPakStd/Entities/UnitreeG1/Data.mo"));
        } else {
            if let Some(path) = &args.interval_cubin {
                command.arg("--cycle").arg(path.canonicalize()?);
            } else {
                command.arg("--objective");
            }
            ensure!(
                args.walking_reference.is_some(),
                "objective replay requires --reference and --walking-reference"
            );
        }
        if let Some(path) = args.reference.as_deref() {
            let capture = reference::inspect(path, args.worlds, false)?;
            capture.check_exact_adjoint()?;
            reference::pin(&mut command, Some(path))?;
            command
                .arg(path.canonicalize()?)
                .arg(args.worlds.to_string());
            if let Some(walking) = args.walking_reference.as_deref() {
                reference::walking::check(&capture, path, walking, args.worlds)?;
                command.arg("--walking").arg(walking.canonicalize()?);
            }
            if args.time_interval {
                command.arg("--time-interval");
            }
            command.args(capture.cases);
        }
    } else {
        command.args(CHECKS);
    }
    checked(&mut command)
}
