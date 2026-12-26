// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Generate the Modelica learner and verify a full captured MJLab PPO update.

use super::{
    CallPrecision, checked, compile_with_roots, prepare_resident_target, resident_sources,
};
use anyhow::Result;
use std::{
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct PolicyArgs {
    compiler: PathBuf,
    output: PathBuf,
    /// Use the CUDA compiler from the project's ci-template-cuda shell.
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    /// Compare all actor and critic layers, gradients and Adam steps.
    #[arg(long, requires_all = ["capture", "cublas_lt"])]
    check: bool,
    /// PPO tensors saved with mjlab-agibot --capture-policy.
    #[arg(long, requires = "check")]
    capture: Option<PathBuf>,
    /// cuBLASLt shared library used by the pinned comparison.
    #[arg(long, requires = "check")]
    cublas_lt: Option<PathBuf>,
}

fn compile(policy: &PolicyArgs, output: &Path, stem: &str) -> Result<PathBuf> {
    let generated = output.join("generated");
    let cubin = output.join(format!("{stem}.cubin"));
    checked(
        Command::new(&policy.nvcc)
            .args([
                "-arch=sm_86",
                "--std=c++17",
                "-O3",
                "--fmad=false",
                "--ftz=false",
                "--cubin",
            ])
            .arg(generated.join(format!("{stem}.cu")))
            .arg("-o")
            .arg(&cubin),
    )?;
    Ok(cubin)
}

pub(super) fn run(root: &Path, policy: &PolicyArgs) -> Result<()> {
    let version = Command::new(&policy.nvcc).arg("--version").output()?;
    anyhow::ensure!(
        version.status.success() && String::from_utf8_lossy(&version.stdout).contains("V12.9.86"),
        "The pinned policy's expm1f needs NVCC 12.9.86 from .#ci-template-cuda"
    );
    std::fs::create_dir(&policy.output)?;
    let output = policy.output.canonicalize()?;
    let fixture = root.join("examples/benchmarks/agibot_speed");
    prepare_resident_target(
        root,
        &fixture,
        &output.join("target"),
        CallPrecision::Binary32,
        "mlp_owners.cuh",
        &["mlp.cu"],
    )?;
    compile_with_roots(&policy.compiler, &output, &fixture, "MjlabPolicy", &[])?;
    let cubin = compile(policy, &output, "mlp")?;
    let grad = output.join("gradient");
    std::fs::create_dir(&grad)?;
    prepare_resident_target(
        root,
        &fixture,
        &grad.join("target"),
        CallPrecision::Binary32,
        "mlp_gradient_owners.cuh",
        &["mlp_gradient.cu", "mlp_clip.cuh"],
    )?;
    let sources = resident_sources::stage(&root.join("modelica/Rumoca"), &grad)?;
    compile_with_roots(
        &policy.compiler,
        &grad,
        &fixture,
        "MjlabGradient",
        &[&sources],
    )?;
    let gradient = compile(policy, &grad, "mlp_gradient")?;
    let sched = output.join("schedule");
    std::fs::create_dir(&sched)?;
    prepare_resident_target(
        root,
        &fixture,
        &sched.join("target"),
        CallPrecision::Binary64,
        "mlp_schedule_owners.cuh",
        &["mlp_schedule.cu"],
    )?;
    compile_with_roots(&policy.compiler, &sched, &fixture, "MjlabSchedule", &[])?;
    let schedule = compile(policy, &sched, "mlp_schedule")?;
    if let (Some(capture), Some(library)) = (&policy.capture, &policy.cublas_lt) {
        checked(
            Command::new("cargo")
                .current_dir(root)
                .args([
                    "run",
                    "--locked",
                    "--profile",
                    "msl-fast",
                    "-p",
                    "rumoca-exec-cuda",
                    "--example",
                    "mjlab_policy",
                    "--",
                ])
                .arg(cubin)
                .arg(gradient)
                .arg(schedule)
                .arg(capture)
                .arg(library),
        )?;
    }
    Ok(())
}
