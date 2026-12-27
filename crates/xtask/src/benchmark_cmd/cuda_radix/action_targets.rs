// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compile a native action-target projection and check it on an upstream trace.

use super::{checked, operator_target};
use anyhow::{Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    /// Fresh output directory for the generated kernels.
    output: PathBuf,
    /// The targets subdirectory recorded by verify nabla ... joystick --capture-targets.
    #[arg(long)]
    capture: Option<PathBuf>,
    #[arg(long)]
    compiler: PathBuf,
    #[arg(long)]
    nvcc: PathBuf,
    #[arg(long, default_value = "sm_86")]
    arch: String,
}

const BINDING: &str = "target_operators.cuh";

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    let start = Instant::now();
    let output = &args.output;
    fs::create_dir(output)?;
    let sources = output.join("sources");
    fs::create_dir(&sources)?;
    let fixture = root.join("examples/benchmarks/unitree_g1/first_order");
    fs::copy(
        fixture.join("TargetOperators.mo"),
        sources.join("TargetOperators.mo"),
    )?;
    fs::copy(
        root.join("modelica/Rumoca/ReinforcementLearning/ActionTargets.mo"),
        sources.join("ActionTargets.mo"),
    )?;
    let target = output.join("target");
    operator_target(root, &fixture, &target, BINDING, "target_ports.cuh.jinja")?;
    let generated = output.join("generated");
    checked(
        Command::new(&args.compiler)
            .arg("compile")
            .arg(sources.join("TargetOperators.mo"))
            .arg("--source-root")
            .arg(sources)
            .args([
                "--model",
                "Rumoca.ReinforcementLearning.TargetOperators",
                "--target",
            ])
            .arg(target)
            .arg("--output")
            .arg(&generated),
    )?;
    let cubin = output.join("targets.cubin");
    checked(
        Command::new(&args.nvcc)
            .args(["-x", "cu", "--fmad=false", "--cubin"])
            .arg(format!("-arch={}", args.arch))
            .arg(generated.join(BINDING))
            .arg("-o")
            .arg(&cubin),
    )?;
    println!(
        "Action target compilation {:.3} s",
        start.elapsed().as_secs_f64()
    );
    if let Some(data) = &args.capture {
        ensure!(data.is_dir(), "expected captured action-target data");
        checked(
            Command::new("cargo")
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
                    "action_targets",
                    "--",
                ])
                .arg(cubin.canonicalize()?)
                .arg(data.canonicalize()?),
        )?;
    }
    Ok(())
}
