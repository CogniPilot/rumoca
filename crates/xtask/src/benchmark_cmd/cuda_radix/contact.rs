// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Measure explicit contact-time sensitivities and fixed-mode tapes on CUDA.
use super::{CallPrecision, checked, compile_entry, prepare_resident_target, resident_sources};
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const BINDING: &str = "contact_device.cuh";
const TICKS: [usize; 6] = [4, 20, 80, 200, 220, 400];

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    /// Directory for generated modules, or an existing build with --replay.
    output: PathBuf,
    #[arg(long, required_unless_present = "replay", conflicts_with = "replay")]
    compiler: Option<PathBuf>,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    #[arg(long, default_value = "sm_86")]
    arch: String,
    /// Use existing device modules without compiling.
    #[arg(long)]
    replay: bool,
    /// Produce the device modules without running the benchmark.
    #[arg(long, conflicts_with = "replay")]
    compile_only: bool,
}

fn stage(root: &Path, build: &Path) -> Result<PathBuf> {
    let package = build.join("sources/Rumoca");
    resident_sources::subset(
        &root.join("modelica/Rumoca"),
        &package,
        &[
            "package.mo",
            "DifferentialEquations/package.mo",
            "DifferentialEquations/DenseOutput.mo",
            "DifferentialEquations/EventSensitivity.mo",
        ],
    )?;
    Ok(package)
}

fn specialize(root: &Path, out: &Path, ticks: usize) -> Result<PathBuf> {
    let fixture = root.join("examples/benchmarks/contact_sensitivity");
    let local = out.join("local");
    resident_sources::subset(&fixture, &local, &["ContactGrid.mo", "ContactTiming.mo"])?;
    resident_sources::subset(
        &root.join("examples/models"),
        &local,
        &["ContactSensitivity.mo"],
    )?;
    let entry = local.join("ContactDevice.mo");
    // The Boolean tape extent must agree with the step count passed to the
    // checked function. Both come from this one translation-time constant.
    fs::write(
        &entry,
        format!(
            "within;\nmodel ContactDevice\n  extends ContactGrid(final steps={ticks});\nend ContactDevice;\n"
        ),
    )?;
    let target = out.join("target");
    prepare_resident_target(
        root,
        &fixture,
        &target,
        CallPrecision::Binary64,
        BINDING,
        &[],
    )?;
    let binding = target.join(format!("{BINDING}.jinja"));
    let body = fs::read_to_string(&binding)?;
    let ports = fs::read_to_string(fixture.join("contact_ports.cuh.jinja"))?;
    fs::write(
        binding,
        format!(
            "{{% set project_primal_calls = true %}}\n{{% set ticks = {ticks} %}}\n{body}\n{ports}"
        ),
    )?;
    Ok(entry)
}

fn build(root: &Path, args: &Args, package: &Path) -> Result<()> {
    let compiler = args.compiler.as_deref().context("missing compiler")?;
    for ticks in TICKS {
        let out = args.output.join(ticks.to_string());
        let entry = specialize(root, &out, ticks)?;
        compile_entry(compiler, &out, &entry, "ContactDevice", &[package])?;
        checked(
            Command::new(&args.nvcc)
                .args(["-x", "cu", "-arch", &args.arch, "--fmad=false", "--cubin"])
                .arg(out.join("generated").join(BINDING))
                .arg("-o")
                .arg(out.join("events.cubin")),
        )?;
    }
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    if !args.replay {
        ensure!(
            !args.output.try_exists()?,
            "choose a fresh CUDA build directory"
        );
        let package = stage(root, &args.output)?;
        build(root, args, &package)?;
    }
    if args.compile_only {
        return Ok(());
    }
    let mut bench = Command::new("cargo");
    bench.args([
        "run",
        "--locked",
        "--profile",
        "msl-fast",
        "-p",
        "rumoca-exec-cuda",
        "--example",
        "contact_timing",
        "--",
    ]);
    for ticks in TICKS {
        let module = args.output.join(ticks.to_string()).join("events.cubin");
        ensure!(module.is_file(), "missing {}-tick module", ticks);
        bench.arg(ticks.to_string()).arg(module);
    }
    checked(&mut bench)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn host_and_modelica_agree_on_static_tape_extent() -> Result<()> {
        let tmp = tempfile::tempdir()?;
        for n in TICKS {
            let out = tmp.path().join(n.to_string());
            let entry = specialize(&crate::repo_root(), &out, n)?;
            assert!(fs::read_to_string(entry)?.contains(&format!("final steps={n}")));
            let template = fs::read_to_string(out.join(format!("target/{BINDING}.jinja")))?;
            assert!(template.contains(&format!("set ticks = {n} ")));
        }
        Ok(())
    }
}
