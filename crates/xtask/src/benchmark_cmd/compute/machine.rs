// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build a native host probe. Replaying a workstation trace needs no CUDA driver.

use super::{Device, Measure, compile_cuda, fit, plans, stage};
use crate::run_status;
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Debug)]
pub(super) struct Verify {
    /// A completed workstation acquisition.
    #[arg(long)]
    input: PathBuf,
    /// A new directory for the compiled probes, timings and scores.
    #[arg(long)]
    output: PathBuf,
    #[arg(long, default_value = "rumoca")]
    compiler: PathBuf,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    /// Timed rounds in complete rotations of all four assignments.
    #[arg(long,default_value_t=8,value_parser=clap::value_parser!(u32).range(4..=100))]
    repeats: u32,
    /// Include unseen test sizes and depths after freezing the calibration.
    #[arg(long)]
    test: bool,
}

const MODELS: &[(&str, &str)] = &[
    ("Probe", "probe"),
    ("InitializeFit", "initialize_fit"),
    ("Features", "features"),
    ("FitStep", "fit_step"),
    ("PredictStep", "predict_step"),
    ("CacheFeatures", "cache_features"),
    ("MapFeatures", "map_features"),
    ("TransferFeatures", "transfer_features"),
    ("FitLink", "fit_link"),
    ("CacheCurve", "cache_curve"),
    ("RoundTrip", "round_trip"),
];

fn build_driver(root: &Path, output: &Path) -> Result<()> {
    // Let Cargo resolve both the driver and its transitive dependencies.
    // No assumptions about the compiler's private library filenames or hashes.
    let mut manifest:toml::Table = r#"
        [package]
        name = "compute-calibration"
        version = "0.0.0"
        edition = "2024"
        publish = false
        [[bin]]
        name = "estimator"
        path = "main.rs"
        [workspace]
        [lints.rust]
        unexpected_cfgs = { level = "warn", check-cfg = ['cfg(with_cuda)', 'cfg(feature, values("rayon"))'] }
        [dependencies]
        rumoca-exec-cuda = {}
        rumoca-phase-schedule = {}
    "#.parse()?;
    for name in ["rumoca-exec-cuda", "rumoca-phase-schedule"] {
        let path = root.join("crates").join(name);
        manifest["dependencies"][name]
            .as_table_mut()
            .context("dependency table")?
            .insert(
                "path".into(),
                toml::Value::String(path.display().to_string()),
            );
    }
    let generated = output.join("generated");
    fs::write(generated.join("Cargo.toml"), toml::to_string(&manifest)?)?;
    fs::copy(root.join("Cargo.lock"), generated.join("Cargo.lock"))?;
    let target = output.join("driver-target");
    let mut cmd = Command::new("cargo");
    cmd.current_dir(generated)
        .args(["rustc", "--release", "--target-dir"])
        .arg(&target)
        .args(["--", "--cfg", "with_cuda", "-C", "target-cpu=native"]);
    run_status(cmd)?;
    fs::copy(target.join("release/estimator"), output.join("estimator"))?;
    Ok(())
}

fn build(
    root: &Path,
    path: &Path,
    compiler: &Path,
    device: Option<&Measure>,
    request: &plans::Request,
) -> Result<()> {
    fs::create_dir(path)
        .with_context(|| format!("expected a new directory at {}", path.display()))?;
    let output = path.canonicalize()?;
    if let Some(args) = device {
        let cuda = output.join("cuda");
        stage(root, &cuda)?;
        compile_cuda(root, args, &cuda)?;
    }
    fit::stage(root, &output, "machine")?;
    fit::compile(compiler, &output, MODELS)?;
    plans::stage(root, compiler, &output, request)?;
    if device.is_some() {
        return build_driver(root, &output);
    }
    let mut rustc = fit::compiler(root, &output)?;
    rustc.args(["-C", "target-cpu=native"]);
    run_status(rustc)
}

fn validate(options: &fit::Options) -> Result<()> {
    ensure!(
        options.profile.is_none(),
        "--profile applies to the CUDA layout study"
    );
    Ok(())
}

fn evaluate(
    dir: &Path,
    options: &fit::Options,
    input: &Path,
    replay: &[std::path::PathBuf],
) -> Result<()> {
    let output = dir.canonicalize()?;
    let mut cmd = Command::new(output.join("estimator"));
    cmd.current_dir(output)
        .arg("fit")
        .arg(input.canonicalize()?);
    if options.test {
        cmd.arg("--test");
    }
    if options.diagnostics {
        cmd.arg("--diagnostics");
    }
    for extra in replay {
        cmd.arg(extra.canonicalize()?);
    }
    run_status(cmd)
}

pub(super) fn identify(root: &Path, args: &Measure) -> Result<()> {
    validate(&args.options)?;
    let device = (args.device == Device::Workstation).then_some(args);
    ensure!(
        args.options.graph.modelica.is_none()
            || (device.is_some() && !args.compile_only && !args.capture_only),
        "--modelica requires a workstation fit"
    );
    ensure!(
        device.is_some() || args.cuda_arch.is_none(),
        "no CUDA architecture needed for CPU profiling"
    );
    build(
        root,
        &args.output,
        &args.compiler,
        device,
        &args.options.graph,
    )?;
    if args.compile_only {
        return Ok(());
    }
    let output = args.output.canonicalize()?;
    let mut cmd = Command::new(output.join("estimator"));
    cmd.current_dir(&output)
        .arg("measure")
        .arg(args.repeats.to_string());
    if let Some(cpus) = &args.cpus {
        cmd.arg(cpus);
    }
    run_status(cmd)?;
    if args.capture_only {
        return Ok(());
    }
    let dir = output.join("fit");
    fs::create_dir(&dir)?;
    fs::copy(output.join("estimator"), dir.join("estimator"))?;
    evaluate(&dir, &args.options, &output, &[])
}

pub(super) fn verify(root: &Path, args: &Verify) -> Result<()> {
    ensure!(
        args.repeats.is_multiple_of(4),
        "use complete rotations of four placements"
    );
    ensure!(
        args.input.join("accelerator.tsv").is_file(),
        "expected a workstation trace"
    );
    let device = Measure {
        compiler: args.compiler.clone(),
        nvcc: args.nvcc.clone(),
        output: args.output.clone(),
        device: Device::Workstation,
        cpus: None,
        compile_only: false,
        capture_only: false,
        repeats: args.repeats,
        cuda_arch: None,
        options: fit::Options::default(),
    };
    build(
        root,
        &args.output,
        &args.compiler,
        Some(&device),
        &device.options.graph,
    )?;
    let output = args.output.canonicalize()?;
    let mut cmd = Command::new(output.join("estimator"));
    cmd.current_dir(output)
        .arg("verify")
        .arg(args.input.canonicalize()?)
        .arg(args.repeats.to_string())
        .arg(args.test.to_string());
    run_status(cmd)
}

pub(super) fn fit(root: &Path, args: &fit::Args) -> Result<()> {
    validate(&args.options)?;
    ensure!(
        args.options.graph.modelica.is_none() || args.input.join("accelerator.tsv").is_file(),
        "--modelica requires a workstation or CUDA trace"
    );
    build(
        root,
        &args.output,
        &args.compiler,
        None,
        &args.options.graph,
    )?;
    evaluate(&args.output, &args.options, &args.input, &args.replay)
}
