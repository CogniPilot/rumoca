//! Emit and replay the Binary32 binned scatter deployment through Rumoca.

use super::{
    Args, CallPrecision, checked, compile_model, compile_resident_owners, create_build, nvcc,
    prepare_target, run_probe,
};
use anyhow::{Context, Result};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct BinnedArgs {
    #[command(flatten)]
    device: Args,
    /// Standalone radix build directory required for the end-to-end replay.
    #[arg(long, required_if_eq("check", "true"), requires = "check")]
    radix: Option<PathBuf>,
    /// Standalone counter build directory providing record indexing for the replay.
    #[arg(long, required_if_eq("check", "true"), requires = "check")]
    counter: Option<PathBuf>,
    /// Optional Warp 1.20.1 native library used only to compare replay outputs.
    #[arg(long, requires = "check")]
    reference_warp: Option<PathBuf>,
    /// Use the fixed-width Modelica carry and alignment equations.
    #[arg(long)]
    aligned_bins: bool,
    /// Read kernel symbols from the standalone CUDA modules.
    #[arg(long, default_value = "readelf")]
    readelf: PathBuf,
}

fn emit_owners(
    root: &Path,
    args: &BinnedArgs,
    fixture: &Path,
    build: &Path,
    generated: &Path,
) -> Result<()> {
    let reducer = if args.aligned_bins {
        "WarpBinnedAligned"
    } else {
        "WarpBinnedReduce"
    };
    for (name, model, precision) in [
        ("encoding", "WarpBinnedEncoding", CallPrecision::Binary32),
        ("reduce", reducer, CallPrecision::Binary32),
        ("round", "WarpBinnedRound", CallPrecision::Binary64),
        ("apply", "WarpBinnedApply", CallPrecision::Binary32),
    ] {
        let output = build.join(name);
        let header = compile_resident_owners(
            root,
            &args.device,
            fixture,
            &output,
            model,
            precision,
            "binned_owners.cuh",
        )?;
        fs::copy(header, generated.join(format!("binned_{name}.cuh")))?;
    }
    Ok(())
}

fn emit_schedule(root: &Path, args: &Args, fixture: &Path, output: &Path) -> Result<()> {
    let target = output.join("target");
    prepare_target(
        root,
        fixture,
        &target,
        &[
            "warp_scatter_integers.cuh",
            "standalone_binned.h",
            "standalone_binned_reduce.cu",
            "standalone_binned_apply.cu",
        ],
        CallPrecision::Binary32,
    )?;
    let expressions = fs::read_to_string(fixture.join("warp_value_expressions.jinja"))?;
    let integers = target.join("warp_scatter_integers.cuh.jinja");
    let template = fs::read_to_string(&integers)?;
    fs::write(integers, format!("{expressions}\n{template}"))?;
    compile_model(root, args, output, fixture, "WarpScatterIntegers")?;
    let generated = output.join("generated");
    stage_bridges(root, &generated)
}

pub(crate) const GRADIENT_HEADERS: [&str; 4] = [
    "binned_encoding.cuh",
    "binned_reduce.cuh",
    "binned_round.cuh",
    "binned_apply.cuh",
];

/// Both resident gradient kernels use the same generated arithmetic and device bridges.
pub(crate) fn stage_gradient_headers(root: &Path, binned: &Path, generated: &Path) -> Result<()> {
    fs::create_dir_all(generated)?;
    for name in GRADIENT_HEADERS {
        let source = binned.join("generated").join(name);
        fs::copy(&source, generated.join(name)).with_context(|| {
            format!(
                "build {} with cargo xtask verify cuda-binned",
                source.display()
            )
        })?;
    }
    stage_bridges(root, generated)
}

fn stage_bridges(root: &Path, generated: &Path) -> Result<()> {
    let shared = super::scatter_fixtures(root);
    for path in ["binned_reduce_operators.cuh", "binned_apply_warp.cu"] {
        fs::copy(shared.join(path), generated.join(path))?;
    }
    Ok(())
}

fn build_stage(args: &Args, out: &Path, stage: &str, options: &[&str]) -> Result<()> {
    let generated = out.join("generated");
    let source = generated.join(format!("standalone_binned_{stage}.cu"));
    checked(
        nvcc(args, &generated, None)
            .args(options)
            .arg("--cubin")
            .arg(&source)
            .arg("-o")
            .arg(out.join(format!("binned_{stage}.cubin"))),
    )?;
    checked(
        nvcc(args, &generated, None)
            .args(options)
            .args(["--shared", "--cudart=shared", "-Xcompiler=-fPIC"])
            .arg(&source)
            .arg("-o")
            .arg(out.join(format!("librumoca_binned_{stage}.so"))),
    )
}

pub(crate) fn run(root: &Path, args: &BinnedArgs) -> Result<()> {
    let device = &args.device;
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let output = create_build(device)?;
    emit_schedule(root, device, &fixture, &output)?;
    emit_owners(root, args, &fixture, &output, &output.join("generated"))?;
    build_stage(device, &output, "reduce", &[])?;
    build_stage(device, &output, "apply", &["--fmad=false"])?;
    checked(
        Command::new("rustc")
            .args(["--edition=2024", "-O", "--crate-type=cdylib"])
            .arg(super::scatter_fixtures(root).join("scatter_graph_library.rs"))
            .arg("-o")
            .arg(output.join("librumoca_scatter_graph.so")),
    )?;
    if device.check {
        let radix = args
            .radix
            .as_deref()
            .context("Binned replay needs --radix")?
            .canonicalize()?;
        let counter = args
            .counter
            .as_deref()
            .context("Binned replay needs --counter")?
            .canonicalize()?;
        let dot = output.join("binned_graph.dot");
        let reference = args
            .reference_warp
            .as_deref()
            .map(Path::canonicalize)
            .transpose()?;
        let reference_modules = [
            radix.join("radix_sort.cubin"),
            counter.join("counter.cubin"),
            output.join("binned_reduce.cubin"),
            output.join("binned_apply.cubin"),
            args.readelf.clone(),
        ];
        let mut probe_arguments = vec![dot.as_path()];
        if let Some(reference) = &reference {
            probe_arguments.push(reference);
            probe_arguments.extend(reference_modules.iter().map(PathBuf::as_path));
        }
        run_probe(
            device,
            &super::scatter_fixtures(root).join("standalone_binned_check.rs"),
            &output.join("check_binned"),
            &[&output, &radix, &counter],
            &[
                "rumoca_binned_reduce",
                "rumoca_binned_apply",
                "rumoca_radix",
                "rumoca_counter",
            ],
            &probe_arguments,
        )?;
    }
    println!("{}", output.display());
    Ok(())
}
