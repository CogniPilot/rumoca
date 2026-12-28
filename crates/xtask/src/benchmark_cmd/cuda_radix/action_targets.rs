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
    /// Regression also reads the sibling fit directory from --capture-fit.
    #[arg(long,value_enum,default_value_t = Stage::Projection)]
    stage: Stage,
    /// Trusted cuBLAS shared library for regression replay.
    #[arg(long)]
    cublas: Option<PathBuf>,
    /// Trusted cuBLASLt shared library for the dense-product comparison.
    #[arg(long, requires_all=["cublas","capture"])]
    cublas_lt: Option<PathBuf>,
    /// Measure alternative matrix tiles in OUTPUT/products.tsv.
    #[arg(long, requires = "cublas_lt")]
    probe_products: bool,
    /// Admit split products with FP32 partial sums in a private workspace.
    #[arg(long, requires = "cublas_lt")]
    parallel_products: bool,
    /// Benchmark the full input derivative including fixed observations.
    #[arg(long, requires = "cublas")]
    full_adjoint: bool,
    /// Store pre-bias matrix products and recompute activation slopes.
    #[arg(long, requires = "cublas")]
    recompute: bool,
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

#[derive(clap::ValueEnum, Clone, Copy, Debug, PartialEq, Eq)]
enum Stage {
    Projection,
    Regression,
}

struct Program {
    model: &'static str,
    files: &'static [&'static str],
    binding: &'static str,
    ports: &'static str,
    cubin: &'static str,
    example: &'static str,
}

impl Stage {
    fn program(self) -> Program {
        match self {
            Self::Projection => Program {
                model: "TargetOperators",
                files: &["ActionTargets.mo"],
                binding: "target_operators.cuh",
                ports: "target_ports.cuh.jinja",
                cubin: "targets.cubin",
                example: "action_targets",
            },
            Self::Regression => Program {
                model: "FitOperators",
                files: &["ActorFit.mo", "Adam.mo", "PolicyWindow.mo", "ValueFit.mo"],
                binding: "fit_operators.cuh",
                ports: "regression_ports.cuh.jinja",
                cubin: "fit.cubin",
                example: "actor_regression",
            },
        }
    }
}

fn configure_regression(replay: &mut Command, args: &Args) -> Result<()> {
    let Some(library) = &args.cublas else {
        anyhow::bail!("expected --cublas for actor regression");
    };
    replay.arg(library.canonicalize()?);
    if let Some(lt) = &args.cublas_lt {
        replay.arg("--cublas-lt").arg(lt.canonicalize()?);
        replay
            .arg("--probe-products")
            .arg(args.output.canonicalize()?.join("products.tsv"));
        if args.parallel_products {
            replay.arg("--parallel-products");
        }
    }
    if args.full_adjoint {
        replay.arg("--full-adjoint");
    }
    if args.recompute {
        replay.arg("--recompute");
    }
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    ensure!(
        args.stage == Stage::Regression || args.cublas.is_none(),
        "only regression accepts --cublas, --full-adjoint and --recompute"
    );
    ensure!(
        args.cublas_lt.is_none() || args.probe_products,
        "use --cublas-lt with --probe-products"
    );
    let start = Instant::now();
    let output = &args.output;
    fs::create_dir(output)?;
    let sources = output.join("sources");
    fs::create_dir(&sources)?;
    let fixture = root.join("examples/benchmarks/unitree_g1/first_order");
    let program = args.stage.program();
    let model = format!("Rumoca.ReinforcementLearning.{}", program.model);
    let entry = format!("{}.mo", program.model);
    fs::copy(fixture.join(&entry), sources.join(&entry))?;
    for file in program.files {
        fs::copy(
            root.join("modelica/Rumoca/ReinforcementLearning")
                .join(file),
            sources.join(file),
        )?;
    }
    let target = output.join("target");
    operator_target(root, &fixture, &target, program.binding, program.ports)?;
    let generated = output.join("generated");
    checked(
        Command::new(&args.compiler)
            .arg("compile")
            .arg(sources.join(entry))
            .arg("--source-root")
            .arg(sources)
            .args(["--model", &model, "--target"])
            .arg(target)
            .arg("--output")
            .arg(&generated),
    )?;
    let cubin = output.join(program.cubin);
    checked(
        Command::new(&args.nvcc)
            .args(["-x", "cu", "--fmad=false", "--cubin"])
            .arg(format!("-arch={}", args.arch))
            .arg(generated.join(program.binding))
            .arg("-o")
            .arg(&cubin),
    )?;
    println!("{model} compilation {:.3} s", start.elapsed().as_secs_f64());
    if let Some(data) = &args.capture {
        ensure!(data.is_dir(), "expected captured action-target data");
        let mut replay = Command::new("cargo");
        replay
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
                program.example,
                "--",
            ])
            .arg(cubin.canonicalize()?)
            .arg(data.canonicalize()?);
        if args.stage == Stage::Regression {
            configure_regression(&mut replay, args)?;
        }
        checked(&mut replay)?;
    }
    Ok(())
}
