// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compile the Modelica identification library, then run the host estimator offline.

use super::plans;
use crate::run_status;
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Debug)]
pub(super) struct Args {
    /// A completed experiment containing hardware.tsv and measurements.tsv.
    #[arg(long)]
    pub(super) input: PathBuf,
    /// Location of the generated evaluator, fitted model and validation results.
    #[arg(long)]
    pub(super) output: PathBuf,
    /// Rumoca CLI executable.
    #[arg(long, default_value = "rumoca")]
    pub(super) compiler: PathBuf,
    /// Additional acquisitions to score using the same fit.
    #[arg(long)]
    pub(super) replay: Vec<PathBuf>,
    #[command(flatten)]
    pub(super) options: Options,
}

#[derive(clap::Args, Debug, Clone, Default)]
pub(super) struct Options {
    /// Score test workloads after selecting the estimator using only validation data.
    #[arg(long)]
    pub(super) test: bool,
    /// Repeat host fits and draw nested validation learning curves.
    #[arg(long)]
    pub(super) diagnostics: bool,
    #[command(flatten)]
    pub(super) graph: plans::Request,
    /// Use a gradient to shortlist this many legal CUDA layouts per map, including the baseline.
    #[arg(long, requires = "modelica", value_parser = clap::value_parser!(u32).range(2..))]
    pub(super) map_shortlist: Option<u32>,
    /// Device parameter overrides in TOML. Defaults to the RTX 3090 model.
    #[arg(long)]
    pub(super) profile: Option<PathBuf>,
}

const MODELS: &[(&str, &str)] = &[
    ("ChainGrid", "grid"),
    ("InitializeFit", "initialize_fit"),
    ("Features", "features"),
    ("ResidualBatch", "residual_batch"),
    ("FitStep", "fit_step"),
    ("ContrastBatch", "contrast_batch"),
    ("PredictStep", "predict_step"),
    ("Probe", "probe"),
];

pub(super) fn stage(root: &Path, output: &Path, host: &str) -> Result<()> {
    let lib = root.join("modelica/Rumoca/Compute");
    let dir = root.join("examples/benchmarks/compute_identification");
    let source = output.join("src");
    fs::create_dir(&source)?;
    for path in [
        "Execution/WarpGrid.mo",
        "Execution/warpSectors.mo",
        "Hardware/Rtx3090.mo",
        "Hardware/Gpu.mo",
    ] {
        let src = lib.join(path);
        fs::copy(
            &src,
            source.join(src.file_name().context("missing model file")?),
        )?;
    }
    if host == "machine" {
        for name in [
            "Hardware/Cpu.mo",
            "Hardware/HostLink.mo",
            "Hardware/Ryzen5950X.mo",
            "Hardware/Workstation.mo",
            "Execution/RoundTrip.mo",
            "Execution/transferTime.mo",
        ] {
            let src = lib.join(name);
            fs::copy(
                &src,
                source.join(src.file_name().context("missing workstation file")?),
            )?;
        }
    }
    for file in fs::read_dir(lib.join("Identification"))? {
        let src = file?.path();
        if src.extension().is_some_and(|s| s == "mo") && !src.ends_with("package.mo") {
            fs::copy(
                &src,
                source.join(src.file_name().context("missing identification file")?),
            )?;
        }
    }
    let target = output.join("target");
    fs::create_dir(&target)?;
    for name in ["target.toml", "model_ode.rs.jinja"] {
        fs::copy(dir.join("functions").join(name), target.join(name))?;
    }
    let typed = "typed_owners.rs.jinja";
    fs::copy(
        root.join("crates/rumoca-phase-codegen/src/templates/rust-ode")
            .join(typed),
        target.join(typed),
    )?;
    let generated = output.join("generated");
    fs::create_dir(&generated)?;
    let probe = root.join("crates/rumoca-exec-cuda/examples/compute_probe");
    fs::copy(probe.join("design.rs"), generated.join("design.rs"))?;
    if host == "machine" {
        fs::copy(probe.join("device.rs"), generated.join("device.rs"))?;
    }
    fs::copy(dir.join("workload.rs"), generated.join("workload.rs"))?;
    let shared = root.join("crates/rumoca-lab/src/timing/identification");
    fs::copy(
        shared.join("regression.rs"),
        generated.join("regression.rs"),
    )?;
    if host == "machine" {
        fs::copy(shared.join("map.rs"), generated.join("map.rs"))?;
    }
    for file in fs::read_dir(dir.join(host))? {
        let file = file?;
        if file.path().extension().is_some_and(|s| s == "rs") {
            fs::copy(file.path(), generated.join(file.file_name()))?;
        }
    }
    Ok(())
}

pub(super) fn compile(compiler: &Path, output: &Path, models: &[(&str, &str)]) -> Result<()> {
    let generated = output.join("generated");
    for &(name, module) in models {
        let package = if module == "round_trip" {
            "Execution"
        } else {
            "Identification"
        };
        let mut cmd = Command::new(compiler);
        cmd.arg("compile")
            .arg(output.join(format!("src/{name}.mo")))
            .arg("--source-root")
            .arg(output.join("src"))
            .arg("--model")
            .arg(format!("Rumoca.Compute.{package}.{name}"))
            .arg("--target");
        if matches!(module, "grid" | "round_trip") {
            cmd.arg("rust-ode");
        } else {
            cmd.arg(output.join("target"));
        }
        cmd.arg("--output").arg(&generated);
        run_status(cmd)?;
        let src = generated.join(format!("Rumoca_Compute_{package}_{name}_ode.rs"));
        fs::rename(src, generated.join(format!("{module}.rs")))?;
    }
    Ok(())
}

pub(super) fn compiler(root: &Path, output: &Path) -> Result<Command> {
    // Compile the same dependency-free scheduling pass that ranks deployments.
    // The xtask has no compiler dependencies.
    let mut pass = Command::new("rustc");
    let lib = output.join("librumoca_phase_schedule.rlib");
    pass.args([
        "--edition=2024",
        "-O",
        "--crate-name",
        "rumoca_phase_schedule",
        "--crate-type",
        "rlib",
    ])
    .arg(root.join("crates/rumoca-phase-schedule/src/lib.rs"))
    .arg("-o")
    .arg(&lib);
    run_status(pass)?;
    let mut rustc = Command::new("rustc");
    rustc.current_dir(output).args([
        "--edition=2024",
        "-O",
        "--extern",
        "rumoca_phase_schedule=librumoca_phase_schedule.rlib",
        "generated/main.rs",
        "-o",
        "estimator",
    ]);
    Ok(rustc)
}

fn profile(root: &Path, args: &Args, output: &Path) -> Result<()> {
    let path =
        args.options.profile.clone().unwrap_or_else(|| {
            root.join("examples/benchmarks/compute_identification/rtx3090.toml")
        });
    let raw = fs::read_to_string(&path)?;
    let parameters: toml::Table = toml::from_str(&raw)?;
    let mut tsv = String::new();
    for (key, value) in parameters {
        let number = value
            .as_float()
            .or_else(|| value.as_integer().map(|x| x as f64))
            .with_context(|| format!("expected a numeric parameter for {key}"))?;
        ensure!(
            number.is_finite() && !key.contains(['\n', '\r', '\t']),
            "invalid profile parameter {key}"
        );
        tsv.push_str(&format!("{key}\t{number}\n"));
    }
    fs::write(output.join("profile.toml"), raw)?;
    fs::write(output.join("profile.tsv"), tsv)?;
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    fs::create_dir(&args.output).context("expected a fresh fit directory")?;
    let output = args.output.canonicalize()?;
    stage(root, &output, "host")?;
    plans::stage(root, &args.compiler, &output, &args.options.graph)?;
    profile(root, args, &output)?;
    compile(&args.compiler, &output, MODELS)?;
    run_status(compiler(root, &output)?)?;
    let mut run = Command::new(output.join("estimator"));
    run.current_dir(output).arg(if args.options.test {
        "test"
    } else {
        "validate"
    });
    if args.options.diagnostics {
        run.arg("--diagnostics");
    }
    if let Some(k) = args.options.map_shortlist {
        run.arg("--map-shortlist").arg(k.to_string());
    }
    for input in std::iter::once(&args.input).chain(&args.replay) {
        run.arg(
            input
                .canonicalize()
                .with_context(|| format!("measurement directory {}", input.display()))?,
        );
    }
    run_status(run)
}
