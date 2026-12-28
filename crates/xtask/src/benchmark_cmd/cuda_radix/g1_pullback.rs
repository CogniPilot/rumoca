// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A small numerical gate on the checked Modelica functions used by a
//! differentiable control interval. No trace or external engine is needed.
mod calibration;

use super::g1_deployment::{self, Policy, Program};
use super::{
    CallPrecision, NEWTON_TEMPLATES, checked, compile_with_roots, g1, prepare_resident_target,
};
use crate::benchmark_cmd::{cuda_builds::split_compile, nabla::g1 as reference};
use anyhow::{Result, ensure};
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
    /// Connect the objective to a checked four-tick physics module for the full task pullback.
    #[arg(long, requires_all = ["objective","trajectory"])]
    interval_cubin: Option<PathBuf>,
    /// Checked Nabla g1 capture from the reference command. Enables a four-step VJP comparison.
    #[arg(long, requires = "execution", conflicts_with = "compile_only")]
    reference: Option<PathBuf>,
    /// Also compare the walking recipe on the same inputs (joystick-gradient capture).
    #[arg(long, requires = "reference")]
    walking_reference: Option<PathBuf>,
    /// Checked joystick-window capture for a complete return and its derivative.
    #[arg(long, requires="interval_cubin", conflicts_with_all=["compile_only","reference"])]
    window_reference: Option<PathBuf>,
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
    fs::write(
        entry,
        format!("{{% set project_primal_calls = true %}}\n{source}\n{ports}\n{window}"),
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

fn window_arguments(root: &Path, args: &Args, command: &mut Command, window: &Path) -> Result<()> {
    let Some(physics) = &args.interval_cubin else {
        anyhow::bail!("a window needs the interval cubin");
    };
    let (h, _, policy, update) = reference::window::check(window, args.worlds)?;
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
    for path in &args.policy_modules {
        command.arg(path.canonicalize()?);
    }
    if policy {
        let default = root.join("examples/benchmarks/unitree_g1/deployments/rtx3090-policy.toml");
        command.arg(
            args.policy_deployment
                .as_deref()
                .unwrap_or(&default)
                .canonicalize()?,
        );
    }
    if args.update {
        command
            .arg("--update")
            .arg(args.timing_repeats.unwrap_or(0).to_string());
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
            command.args(capture.cases);
        }
    } else {
        command.args(CHECKS);
    }
    checked(&mut command)
}
