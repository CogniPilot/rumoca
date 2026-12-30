//! Build only the external references selected by the comparison.

mod reference;

use crate::{run_status, verify_cmd::cargo_target_dir};
use anyhow::{Context, Result};
use std::path::{Path, PathBuf};
use std::process::Command;

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// Compare linear solvers with Faer and nalgebra, including factor reuse.
    #[arg(long, conflicts_with_all = ["rumoca", "runtime", "bdf_sizes", "julia", "tolerances"])]
    linear_algebra: bool,
    /// Measure elementary functions and check them against MPFR and Wasm.
    #[arg(long, conflicts_with_all = ["linear_algebra", "rumoca", "runtime", "bdf_sizes", "julia", "tolerances"])]
    elementary: bool,
    /// Use an existing Rumoca executable instead of building the release CLI.
    #[arg(long)]
    rumoca: Option<PathBuf>,
    /// Use an existing production BDF benchmark executable.
    #[arg(long)]
    runtime: Option<PathBuf>,
    /// Compare only production BDF and Diffsol BDF on heat equations of these sizes.
    #[arg(long, num_args = 1.., value_parser = clap::value_parser!(u32).range(2..), conflicts_with_all = ["rumoca", "julia"])]
    bdf_sizes: Vec<u32>,
    /// Operations per timed sample (calibrated by default for linear algebra).
    #[arg(long)]
    repeats: Option<std::num::NonZeroU32>,
    /// Independent rounds with alternating method order (default 3).
    #[arg(long)]
    rounds: Option<std::num::NonZeroU32>,
    /// Override the tolerance sweep, for example --tolerances 1e-4 1e-6.
    #[arg(long, num_args = 1.., value_parser = tolerance)]
    tolerances: Vec<String>,
    /// Include OrdinaryDiffEq Tsit5 using this Julia executable.
    #[arg(long)]
    julia: Option<PathBuf>,
}

fn tolerance(value: &str) -> Result<String, String> {
    if value.parse::<f64>().is_ok_and(|v| v.is_finite() && v > 0.0) {
        Ok(value.to_owned())
    } else {
        Err("expected a finite positive tolerance".to_owned())
    }
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let source = root.join("examples/benchmarks/solvers");
    let target = cargo_target_dir(root);
    let work = target.join("bench/solvers");
    if args.elementary {
        return elementary(
            root,
            &source.join("elementary"),
            &work.join("elementary"),
            args,
        );
    }
    if args.linear_algebra {
        return linear_algebra(&source, &work, args);
    }
    let runtime = match &args.runtime {
        Some(path) => path
            .canonicalize()
            .with_context(|| format!("resolve {}", path.display()))?,
        None => build(
            root,
            &target,
            "rumoca-solver",
            "rumoca-bdf-benchmark",
            Product::Example,
        )?,
    };
    let reference = reference::build_reference(&source, &work)?;
    let mut comparison = Command::new("python3");
    comparison
        .current_dir(root)
        .arg(source.join("compare_steps.py"))
        .arg("--runtime")
        .arg(runtime)
        .arg("--diffsol")
        .arg(reference);
    // Compiler products remember their source paths. Keep each comparison's
    // generated FMUs private even when several checkouts share a target dir.
    let steps;
    if args.bdf_sizes.is_empty() {
        steps = tempfile::tempdir_in(&work)?;
        build_step_benches(root, &source, &target, steps.path(), args)?;
        comparison
            .arg("--stiff")
            .arg(steps.path().join("Stiff/step_bench"))
            .arg("--oscillator")
            .arg(steps.path().join("Oscillator/step_bench"));
    } else {
        comparison
            .arg("--bdf-sizes")
            .args(args.bdf_sizes.iter().map(u32::to_string));
    }
    if let Some(count) = args.repeats {
        comparison.arg("--repeats").arg(count.to_string());
    }
    if let Some(count) = args.rounds {
        comparison.arg("--rounds").arg(count.to_string());
    }
    if !args.tolerances.is_empty() {
        comparison.arg("--tolerances").args(&args.tolerances);
    }
    if let Some(julia) = &args.julia {
        comparison.arg("--julia").arg(julia);
    }
    run_status(comparison)
}

fn elementary(root: &Path, source: &Path, output: &Path, args: &Args) -> Result<()> {
    let target = output.join("build");
    let name = "elementary-benchmark";
    let package = "rumoca-core";
    let binary = build(root, &target, package, name, Product::Example)?;
    let module = build(root, &target, package, name, Product::WasmExample)?;
    let mut comparison = Command::new("python3");
    comparison
        .arg("-B")
        .arg(source.join("compare.py"))
        .arg("--native")
        .arg(binary)
        .arg("--wasm")
        .arg(module)
        .arg("--output")
        .arg(output);
    if let Some(rounds) = args.rounds {
        comparison.arg("--rounds").arg(rounds.to_string());
    }
    if let Some(repeats) = args.repeats {
        comparison.arg("--repeats").arg(repeats.to_string());
    }
    run_status(comparison)
}

fn linear_algebra(source: &Path, work: &Path, args: &Args) -> Result<()> {
    let output = work.join("linear-algebra");
    let name = "linear-algebra-benchmark";
    let executable = build(
        &source.join("linear-algebra"),
        &output.join("build"),
        name,
        name,
        Product::Binary,
    )?;
    let mut comparison = Command::new(executable);
    comparison
        .arg(&output)
        .arg(args.rounds.map_or(3, |n| n.get()).to_string());
    if let Some(count) = args.repeats {
        comparison.arg(count.to_string());
    }
    run_status(comparison)?;
    println!("Linear algebra report in {}", output.display());
    Ok(())
}

fn build_step_benches(
    root: &Path,
    source: &Path,
    target: &Path,
    work: &Path,
    args: &Args,
) -> Result<()> {
    let rumoca = match &args.rumoca {
        Some(path) => path
            .canonicalize()
            .with_context(|| format!("resolve {}", path.display()))?,
        None => build(root, target, "rumoca", "rumoca", Product::Binary)?,
    };
    for problem in ["Stiff", "Oscillator"] {
        let mut step = Command::new("bash");
        step.current_dir(root)
            .env("RUMOCA", &rumoca)
            .arg(source.join("build-step-bench.sh"))
            .arg(problem)
            .arg(work.join(problem));
        run_status(step)?;
    }
    Ok(())
}

enum Product {
    Binary,
    Example,
    WasmExample,
}

fn build(
    root: &Path,
    target: &Path,
    package: &str,
    name: &str,
    product: Product,
) -> Result<PathBuf> {
    let mut build = Command::new("cargo");
    build
        .current_dir(root)
        .args(["build", "--release", "--locked"]);
    let ext = std::env::consts::EXE_SUFFIX;
    let (kind, output, suffix) = match product {
        Product::Binary => ("--bin", target.join("release"), ext),
        Product::Example => ("--example", target.join("release/examples"), ext),
        Product::WasmExample => {
            let wasm = "wasm32-unknown-unknown";
            build.args(["--target", wasm]);
            (
                "--example",
                target.join(wasm).join("release/examples"),
                ".wasm",
            )
        }
    };
    build
        .args(["--package", package, kind, name])
        .arg("--target-dir")
        .arg(target);
    run_status(build)?;
    Ok(output.join(format!("{name}{suffix}")))
}

#[cfg(test)]
mod tests {
    use crate::{
        Cli, Commands,
        verify_cmd::{VerifyArgs, VerifyCommand},
    };
    use clap::Parser;

    #[test]
    fn elementary_comparison_runs_independently_of_other_references() {
        let command = ["xtask", "verify", "solver-benchmark", "--elementary"];
        assert!(Cli::try_parse_from(command.into_iter().chain(["--rounds", "2"])).is_ok());
        assert!(Cli::try_parse_from(command.into_iter().chain(["--linear-algebra"])).is_err());
        assert!(Cli::try_parse_from(command.into_iter().chain(["--bdf-sizes", "8"])).is_err());
    }

    #[test]
    fn linear_algebra_shares_sample_controls_and_rejects_integrator_options() {
        let invocation = ["xtask", "verify", "solver-benchmark", "--linear-algebra"];
        let cli =
            Cli::try_parse_from(
                invocation
                    .into_iter()
                    .chain(["--rounds", "5", "--repeats", "8"]),
            )
            .unwrap();
        let Commands::Verify(VerifyArgs {
            command: VerifyCommand::SolverBenchmark(benchmark),
        }) = cli.command
        else {
            panic!("expected solver benchmark");
        };
        assert!(benchmark.linear_algebra);
        assert_eq!(benchmark.rounds.unwrap().get(), 5);
        assert_eq!(benchmark.repeats.unwrap().get(), 8);
        for flag in [
            "--rumoca",
            "--runtime",
            "--julia",
            "--bdf-sizes",
            "--tolerances",
        ] {
            assert!(Cli::try_parse_from(invocation.into_iter().chain([flag, "4"])).is_err());
        }
    }

    #[test]
    fn solver_benchmark_selects_the_reference_only_on_explicit_invocation() {
        let invocation = ["xtask", "verify", "solver-benchmark"];
        let args = [
            "--repeats",
            "3",
            "--rounds",
            "5",
            "--bdf-sizes",
            "8",
            "32",
            "--tolerances",
            "1e-4",
            "1e-7",
        ];
        let cli = Cli::try_parse_from(invocation.into_iter().chain(args)).unwrap();
        let Commands::Verify(VerifyArgs {
            command: VerifyCommand::SolverBenchmark(benchmark),
        }) = cli.command
        else {
            panic!("expected the solver benchmark");
        };
        assert!(!benchmark.linear_algebra);
        assert_eq!(benchmark.repeats.unwrap().get(), 3);
        assert_eq!(benchmark.rounds.unwrap().get(), 5);
        assert_eq!(benchmark.bdf_sizes, [8, 32]);
        assert_eq!(benchmark.tolerances, ["1e-4", "1e-7"]);
        for bad in [
            ["--repeats", "0"],
            ["--rounds", "0"],
            ["--bdf-sizes", "1"],
            ["--bdf-sizes", "-2"],
            ["--tolerances", "0"],
            ["--tolerances", "NaN"],
            ["--tolerances", "inf"],
        ] {
            assert!(Cli::try_parse_from(invocation.into_iter().chain(bad)).is_err());
        }
    }
}
