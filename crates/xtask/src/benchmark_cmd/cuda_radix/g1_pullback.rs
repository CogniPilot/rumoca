// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A small numerical gate on the checked Modelica functions used by a
//! differentiable control interval. No trace or external engine is needed.
use super::{
    CallPrecision, NEWTON_TEMPLATES, checked, compile_with_roots, g1, prepare_resident_target,
};
use anyhow::Result;
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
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
    let entry = target.join(format!("{binding}.jinja"));
    let source = fs::read_to_string(&entry)?;
    let ports = fs::read_to_string(root.join(NEWTON_TEMPLATES).join("pullback_ports.cuh.jinja"))?;
    let header = format!(
        "{{% set project_primal_calls = true %}}\n{{% set reverse_operators = {CHECKS:?} %}}"
    );
    fs::write(entry, format!("{header}\n{source}\n{ports}"))?;
    let sources = g1::sources(root, &args.output, &args.msl, args.full_source_roots)?;
    compile_with_roots(
        &args.compiler,
        &args.output,
        &fixture,
        "G1Tree",
        &sources.iter().map(PathBuf::as_path).collect::<Vec<_>>(),
    )
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    fs::create_dir(&args.output)?;
    let start = Instant::now();
    operators(root, args)?;
    let generated = start.elapsed();
    let cubin = args.output.join("pullback.cubin");
    checked(
        Command::new(&args.nvcc)
            .args(["-std=c++17", "-x", "cu", "--fmad=false", "--cubin"])
            .arg(format!("-arch={}", args.arch))
            .arg(args.output.join("generated/g1_tree.cuh"))
            .arg("-o")
            .arg(&cubin),
    )?;
    println!(
        "Modelica to CUDA {:.3} s, through cubin {:.3} s",
        generated.as_secs_f64(),
        start.elapsed().as_secs_f64()
    );
    if args.compile_only {
        return Ok(());
    }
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
                "check_pullbacks",
                "--",
            ])
            .arg(cubin.canonicalize()?)
            .args(CHECKS),
    )
}
