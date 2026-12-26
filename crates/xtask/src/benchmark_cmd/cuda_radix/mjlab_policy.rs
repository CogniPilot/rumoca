// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Generate the Modelica learner and verify a captured MJLab PPO update
//! or Pollen's actor and critic forwards.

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
    /// Compare all actor and critic layers, plus gradients and Adam for AgiBot.
    #[arg(long, requires_all = ["capture", "cublas_lt"])]
    check: bool,
    /// Tensors from mjlab-agibot --capture-policy or microduck-pollen --capture.
    #[arg(long, requires = "check")]
    capture: Option<PathBuf>,
    /// cuBLASLt shared library used by the pinned comparison.
    #[arg(long, requires = "check")]
    cublas_lt: Option<PathBuf>,
    /// Also build the device sampler using the CUDA Toolkit cuRAND headers.
    #[arg(long)]
    curand_include: Option<PathBuf>,
}

fn compile(policy: &PolicyArgs, output: &Path, stem: &str) -> Result<PathBuf> {
    let generated = output.join("generated");
    let cubin = output.join(format!("{stem}.cubin"));
    let mut command = Command::new(&policy.nvcc);
    command.args([
        "-arch=sm_86",
        "--std=c++17",
        "-O3",
        "--ftz=false",
        "--cubin",
    ]);
    if stem == "mlp_sampling" {
        let include = policy
            .curand_include
            .as_ref()
            .ok_or_else(|| anyhow::anyhow!("missing cuRAND headers"))?;
        // Keep the toolkit's fused Box-Muller implementation separate from
        // the Modelica policy, which specifies its own rounding boundaries.
        command.arg("-I").arg(include);
    } else {
        command.arg("--fmad=false");
    }
    checked(
        command
            .arg(generated.join(format!("{stem}.cu")))
            .arg("-o")
            .arg(&cubin),
    )?;
    Ok(cubin)
}

fn compile_reverse_stage(
    root: &Path,
    policy: &PolicyArgs,
    fixture: &Path,
    output: &Path,
    model: &str,
    stage: &str,
    headers: &[&str],
) -> Result<PathBuf> {
    let build = output.join(stage);
    std::fs::create_dir(&build)?;
    let stem = format!("mlp_{stage}");
    let code = format!("{stem}.cu");
    let mut files = vec![code.as_str()];
    files.extend_from_slice(headers);
    prepare_resident_target(
        root,
        fixture,
        &build.join("target"),
        CallPrecision::Binary32,
        &format!("{stem}_owners.cuh"),
        &files,
    )?;
    let sources = resident_sources::stage(&root.join("modelica/Rumoca"), &build)?;
    compile_with_roots(&policy.compiler, &build, fixture, model, &[&sources])?;
    compile(policy, &build, &stem)
}

fn compile_pollen(root: &Path, policy: &PolicyArgs, fixture: &Path, output: &Path) -> Result<()> {
    anyhow::ensure!(
        policy.curand_include.is_none(),
        "Pollen forward checks do not build a sampler"
    );
    for (network, width) in [("actor", 61), ("critic", 76)] {
        let build = output.join(network);
        std::fs::create_dir(&build)?;
        prepare_resident_target(
            root,
            fixture,
            &build.join("target"),
            CallPrecision::Binary32,
            "mlp_owners.cuh",
            &["mlp.cu"],
        )?;
        let model = format!("PollenPolicy{width}");
        std::fs::write(
            build.join(format!("{model}.mo")),
            format!(
                "within;\nmodel {model}\n  extends MjlabPolicy(observationWidth={width});\nend {model};\n"
            ),
        )?;
        compile_with_roots(
            &policy.compiler,
            &build,
            &build,
            &model,
            &[&fixture.join("MjlabPolicy.mo")],
        )?;
        compile(policy, &build, "mlp")?;
    }
    Ok(())
}

fn compile_agibot(root: &Path, policy: &PolicyArgs, fixture: &Path, output: &Path) -> Result<()> {
    prepare_resident_target(
        root,
        fixture,
        &output.join("target"),
        CallPrecision::Binary32,
        "mlp_owners.cuh",
        &["mlp.cu", "mlp_sampling.cu"],
    )?;
    compile_with_roots(&policy.compiler, output, fixture, "MjlabPolicy", &[])?;
    compile(policy, output, "mlp")?;
    if policy.curand_include.is_some() {
        compile(policy, output, "mlp_sampling")?;
    }
    compile_reverse_stage(
        root,
        policy,
        fixture,
        output,
        "MjlabGradient",
        "gradient",
        &["mlp_clip.cuh", "mlp_rollout.cuh"],
    )?;
    compile_reverse_stage(
        root,
        policy,
        fixture,
        output,
        "MjlabReturns",
        "returns",
        &[],
    )?;
    let sched = output.join("schedule");
    std::fs::create_dir(&sched)?;
    prepare_resident_target(
        root,
        fixture,
        &sched.join("target"),
        CallPrecision::Binary64,
        "mlp_schedule_owners.cuh",
        &["mlp_schedule.cu"],
    )?;
    compile_with_roots(&policy.compiler, &sched, fixture, "MjlabSchedule", &[])?;
    compile(policy, &sched, "mlp_schedule")?;
    Ok(())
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
    if let Some(capture) = &policy.capture
        && capture.join("pollen_3750.txt").try_exists()?
    {
        compile_pollen(root, policy, &fixture, &output)?;
    } else {
        compile_agibot(root, policy, &fixture, &output)?;
    }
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
                .arg(output)
                .arg(capture)
                .arg(library),
        )?;
    }
    Ok(())
}
