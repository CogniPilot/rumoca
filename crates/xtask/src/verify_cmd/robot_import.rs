// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::corpus_pin::split_csv_record;
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

/// Where the importer's pinned G1 comparison reads the model.
const PINNED_G1: &str = "target/robot-import/g1_train.mjb";

#[derive(Debug, Clone, PartialEq, Eq, clap::Args)]
pub(crate) struct Args {
    /// Built rumoca CLI.
    compiler: PathBuf,
    /// MSL root containing Complex.mo and the Modelica library.
    msl: PathBuf,
    /// Python with the upstream MuJoCo and SDFormat bindings, used only after simulation.
    #[arg(long)]
    reference_python: Option<PathBuf>,
    /// Pinned g1_train.mjb fixture from the UnitreeG1 README.
    #[arg(long)]
    g1_mjb: Option<PathBuf>,
}

fn checked(cmd: &mut Command) -> Result<String> {
    let output = cmd.output().with_context(|| format!("running {cmd:?}"))?;
    ensure!(
        output.status.success(),
        "{cmd:?} failed\n{}\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    let text = String::from_utf8(output.stdout)?;
    print!("{text}");
    Ok(text)
}

fn import(root: &Path, out: &Path, format: &str, fixture: &str, name: &str) -> Result<()> {
    let package = format!("rumoca-import-{format}");
    let src = root
        .join("crates")
        .join(&package)
        .join("tests/fixtures")
        .join(fixture);
    checked(
        Command::new("cargo")
            .current_dir(root)
            .args(["run", "--locked", "--quiet", "-p", &package, "--"])
            .arg(src)
            .arg(out.join(name))
            .arg("--strict"),
    )?;
    for file in [
        "package.mo",
        "package.order",
        "import-report.json",
        "model.json",
        "Resources/Visualization/preview.webp",
        &format!("Resources/Visualization/{name}.glb"),
    ] {
        let path = out.join(name).join(file);
        ensure!(
            path.metadata()
                .with_context(|| path.display().to_string())?
                .len()
                > 0,
            "empty {file}"
        );
    }
    Ok(())
}

fn simulate(root: &Path, args: &Args, out: &Path, name: &str, driver: Option<&str>) -> Result<()> {
    let package = out.join(name);
    let mut sim = Command::new(&args.compiler);
    sim.arg("sim");
    if let Some(model) = driver {
        sim.arg(
            root.join("crates/xtask/src/verify_cmd/robot_import")
                .join(format!("{model}.mo")),
        )
        .arg("--source-root")
        .arg(&package)
        .args(["--model", model, "--dt", "0.01", "--t-end", "1"]);
    } else {
        sim.arg(package.join("package.mo"))
            .arg("--model")
            .arg(format!("{name}.Example"))
            .args(["--dt", "0.001", "--t-end", "0.004"]);
    }
    let csv = out.join(format!("{name}.csv"));
    checked(
        sim.arg("--source-root")
            .arg(root.join("modelica/Rumoca"))
            .arg("--source-root")
            .arg(&args.msl)
            .args(["--solver", "rk-like", "--output"])
            .arg(&csv),
    )?;
    let data = fs::read_to_string(csv)?;
    let mut lines = data.lines();
    let header = split_csv_record(lines.next().context("missing trace header")?);
    let measures: &[&str] = if driver.is_some() {
        &["angleError", "speedError", "gap"]
    } else {
        &["system.position[8]", "system.acceleration[7]"]
    };
    let mut count = 0;
    let mut stop = 0.;
    for line in lines {
        let fields = split_csv_record(line);
        ensure!(fields.len() == header.len(), "{name} trace width mismatch");
        stop = fields[0].parse::<f64>()?;
        for &measure in measures {
            let index = header
                .iter()
                .position(|n| n == measure)
                .with_context(|| format!("missing {measure}"))?;
            let value = fields[index].parse::<f64>()?;
            ensure!(
                value.is_finite() && (driver.is_none() || value.abs() < 1e-7),
                "{name} {measure}={value} at {stop}"
            );
        }
        count += 1;
    }
    let end = if driver.is_some() { 1. } else { 0.004 };
    ensure!(
        count >= 2 && (stop - end).abs() < 1e-12,
        "{name} trajectory ended early"
    );
    println!("{name} passed {count} samples through {stop} s");
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    ensure!(args.msl.join("Complex.mo").is_file(), "missing MSL source");
    let dir = tempfile::tempdir()?;
    let out = dir.path();
    for (format, file, name) in [
        ("mjcf", "arm.xml", "MjArm"),
        ("sdf", "arm.sdf", "SdfArm"),
        ("hcdf", "arm.hcdf", "HcArm"),
        ("hcdf", "linkage.hcdf", "MassLoop"),
    ] {
        import(root, out, format, file, name)?;
        simulate(
            root,
            args,
            out,
            name,
            (name == "MassLoop").then_some("Accelerated"),
        )?;
    }
    if let Some(mjb) = &args.g1_mjb {
        let pinned = root.join(PINNED_G1);
        fs::create_dir_all(pinned.parent().context("pinned G1 path has a parent")?)?;
        // Read first: `mjb` may already be the file in place.
        let model = fs::read(mjb).with_context(|| mjb.display().to_string())?;
        fs::write(&pinned, model).with_context(|| pinned.display().to_string())?;
        let results = checked(Command::new("cargo").current_dir(root).args([
            "test",
            "--locked",
            "-p",
            "rumoca-import-mjcf",
            "--features",
            "g1-reference-tests",
            "--test",
            "g1_reference",
            "--",
            "--nocapture",
        ]))?;
        ensure!(
            results.contains("/4961 exact,"),
            "pinned G1 comparison did not run"
        );
    }
    if let Some(python) = &args.reference_python {
        checked(
            Command::new(python)
                .arg(root.join("crates/xtask/src/verify_cmd/robot_import/reference.py"))
                .arg(out)
                .arg(root),
        )?;
    } else {
        println!(
            "Skipped external comparison. Supply --reference-python to check MuJoCo and SDFormat."
        );
    }
    Ok(())
}
