//! Assemble the standalone inertia comparison from generated CUDA C++.

use super::{CallPrecision, checked, compile_model_with, machine_code, prepare_resident_target};
use anyhow::{Context, Result};
use std::{
    fs,
    num::NonZeroU32,
    path::{Path, PathBuf},
    process::Command,
};

const SOURCES: &[&str] = &[
    "inertia_abi_launch.cu",
    "inertia_abi_factor.cu",
    "inertia_abi_substitution.cu",
];
const ABI_HEADER: &str = "warp_launch_abi.cuh";

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    compiler: PathBuf,
    msl: PathBuf,
    output: PathBuf,
    /// Include the complete Rumoca and MSL trees for a source audit.
    #[arg(long)]
    full_source_roots: bool,
    /// Directory containing the pinned CUDA 13.4.92 NVRTC and nvJitLink libraries.
    #[arg(long)]
    toolkit_lib: PathBuf,
    #[arg(long, default_value = "sm_86")]
    arch: String,
    /// Optionally replay the generated cubin against this captured SONIC 089 trace.
    #[arg(long)]
    reference: Option<PathBuf>,
    /// Compare output words and device timings against a captured Warp cubin.
    #[arg(long, requires = "reference")]
    warp_cubin: Option<PathBuf>,
    /// Check complete factor writes using a Warp diagnostic cubin with the pinned publishing ABI.
    #[arg(long, requires = "reference")]
    warp_publishing_cubin: Option<PathBuf>,
    /// Check the first failed pivot and compare the solver outputs on diagonal edge cases.
    #[arg(long, requires = "warp_publishing_cubin")]
    check_pivots: bool,
    /// Save the CUDA linker's PTX for the standalone inertia kernel.
    #[arg(long)]
    emit_linked_ptx: bool,
    /// Fail if the generated CUDA instructions differ from the reference cubin.
    #[arg(long, requires = "warp_cubin")]
    require_machine_code: bool,
    /// Gather packed mass entries directly into the shared matrix, omitting the auxiliary index tile.
    #[arg(long, conflicts_with = "require_machine_code")]
    compact_inertia: bool,
}

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct ReplayArgs {
    /// Directory containing a previously built inertia_abi.cubin.
    cubins: PathBuf,
    /// Captured SONIC 089 inputs and output words.
    reference: PathBuf,
    /// Captured stock Warp inertia cubin.
    warp_cubin: PathBuf,
    /// Independent replay processes, each with a fresh CUDA context.
    #[arg(long, default_value = "1")]
    trials: NonZeroU32,
}

fn cuda_example(root: &Path, name: &str) -> Command {
    let mut command = Command::new("cargo");
    command.current_dir(root).args([
        "run",
        "--locked",
        "--profile",
        "msl-fast",
        "-p",
        "rumoca-exec-cuda",
        "--example",
        name,
        "--",
    ]);
    command
}

fn replay(root: &Path, cubins: &Path, reference: &Path, warp_cubin: Option<&Path>) -> Result<()> {
    let mut command = cuda_example(root, "sonic_free_prefix");
    if let Some(stock) = warp_cubin {
        command
            .arg("--compare-inertia-abi")
            .arg(cubins)
            .arg(reference)
            .arg(stock);
    } else {
        command.arg("--inertia-abi").arg(cubins).arg(reference);
    }
    checked(&mut command)
}

pub(super) fn run_replay(root: &Path, args: &ReplayArgs) -> Result<()> {
    let cubins = args.cubins.canonicalize()?;
    let reference = args.reference.canonicalize()?;
    let warp_cubin = args.warp_cubin.canonicalize()?;
    for trial in 1..=args.trials.get() {
        println!("Inertia replay {trial}/{}", args.trials);
        replay(root, &cubins, &reference, Some(&warp_cubin))?;
    }
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let toolkit = args.toolkit_lib.canonicalize()?;
    let reference = args
        .reference
        .as_deref()
        .map(Path::canonicalize)
        .transpose()?;
    let warp_cubin = args
        .warp_cubin
        .as_deref()
        .map(Path::canonicalize)
        .transpose()?;
    let warp_publishing_cubin = args
        .warp_publishing_cubin
        .as_deref()
        .map(Path::canonicalize)
        .transpose()?;
    fs::create_dir(&args.output)?;
    let output = args.output.canonicalize()?;
    let artifacts: Vec<_> = SOURCES.iter().copied().chain([ABI_HEADER]).collect();
    prepare_resident_target(
        root,
        &fixture,
        &output.join("target"),
        CallPrecision::Binary32Wide,
        "free_prefix_owners.cuh",
        &artifacts,
    )?;
    compile_model_with(
        root,
        &args.compiler,
        args.full_source_roots.then_some(args.msl.as_path()),
        &output,
        &fixture,
        "Agibot089ResidentInertia",
    )?;
    let generated = output.join("generated");
    let cubin = output.join("inertia_abi.cubin");
    let compiler = || {
        let mut command = cuda_example(root, "sonic_inertia_compile");
        command.arg("--arch").arg(&args.arch);
        if args.compact_inertia {
            command.arg("--compact-inertia");
        }
        command
    };
    let mut compile = compiler();
    if args.emit_linked_ptx {
        compile.arg("--emit-linked-ptx");
    }
    compile
        .arg(&toolkit)
        .arg(&cubin)
        .args(SOURCES.iter().map(|name| generated.join(name)));
    checked(&mut compile)?;
    if let Some(reference) = &reference {
        replay(root, &output, reference, warp_cubin.as_deref())?;
        if let Some(publishing_reference) = warp_publishing_cubin {
            let publishing_candidate = output.join("inertia_factors.cubin");
            checked(
                compiler()
                    .arg("--publish-factors")
                    .arg(&toolkit)
                    .arg(&publishing_candidate)
                    .args(SOURCES.iter().map(|name| generated.join(name))),
            )?;
            checked(
                cuda_example(root, "sonic_free_prefix")
                    .arg(if args.check_pivots {
                        "--compare-inertia-pivots"
                    } else {
                        "--compare-inertia-factors"
                    })
                    .arg(publishing_candidate)
                    .arg(reference)
                    .arg(publishing_reference),
            )?;
        }
    }
    println!("{}", output.display());
    if args.require_machine_code {
        let stock = warp_cubin
            .as_deref()
            .context("machine-code verification requires a reference cubin")?;
        machine_code::compare("Inertia", stock, &cubin, true)?;
    }
    Ok(())
}
