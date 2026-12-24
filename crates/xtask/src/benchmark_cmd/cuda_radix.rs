//! Build standalone, pinned CUDA deployments of the Modelica scatter operators.

use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};
use toml::{Table, Value};

pub(crate) mod binned;
pub(crate) mod counter;
pub(crate) mod free_prefix;

#[derive(clap::Subcommand, Clone, Debug, Eq, PartialEq)]
pub(crate) enum CudaCommand {
    /// Verify the order and results of generated, device-resident Map stages.
    #[command(name = "cuda-map-stages")]
    MapStages(super::cuda_map_stages::Args),
    /// Build and replay the standalone Modelica scatter radix stage.
    #[command(name = "cuda-radix")]
    Radix(Args),
    /// Build and replay the standalone Modelica counter prefix and writeback stages.
    #[command(name = "cuda-counter")]
    Counter(counter::CounterArgs),
    /// Build and replay the standalone Modelica Binary32 reduction and publication stages.
    #[command(name = "cuda-binned")]
    Binned(binned::BinnedArgs),
    /// Compile and replay the resident SONIC 089 free-motion prefix.
    #[command(name = "cuda-sonic-free-prefix")]
    SonicFreePrefix(free_prefix::FreePrefixArgs),
}

impl CudaCommand {
    pub(crate) fn run(&self, root: &Path) -> Result<()> {
        match self {
            Self::MapStages(args) => super::cuda_map_stages::run(root, args),
            Self::Radix(args) => run(root, args),
            Self::Counter(args) => counter::run(root, args),
            Self::Binned(args) => binned::run(root, args),
            Self::SonicFreePrefix(args) => free_prefix::run(root, args),
        }
    }
}

fn scatter_fixtures(root: &Path) -> PathBuf {
    root.join("crates/rumoca-exec-cuda/fixtures/scatter")
}

#[derive(Clone, Copy)]
enum CallPrecision {
    Binary32,
    Binary32Wide,
    Binary64,
}

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    compiler: PathBuf,
    msl: PathBuf,
    output: PathBuf,
    #[arg(long)]
    cccl_include: PathBuf,
    #[arg(long)]
    cudart_dir: PathBuf,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    #[arg(long)]
    check: bool,
}

fn checked(command: &mut Command) -> Result<()> {
    let status = command
        .status()
        .with_context(|| format!("start {command:?}"))?;
    ensure!(status.success(), "{command:?} exited with {status}");
    Ok(())
}

fn prepare_target(
    root: &Path,
    source: &Path,
    directory: &Path,
    output_files: &[&str],
    precision: CallPrecision,
) -> Result<()> {
    let builtin = root.join("crates/rumoca-phase-codegen/src/templates/cuda-ode");
    fs::create_dir(directory)?;
    for entry in fs::read_dir(&builtin)? {
        let entry = entry?;
        if entry
            .path()
            .extension()
            .is_some_and(|extension| extension == "jinja")
        {
            fs::copy(entry.path(), directory.join(entry.file_name()))?;
        }
    }
    let mut target: Table = fs::read_to_string(builtin.join("target.toml"))?.parse()?;
    if !matches!(precision, CallPrecision::Binary64) {
        target.insert("call_precision".into(), Value::String("f32".into()));
        target["capabilities"]["tensor"]["dtypes"] =
            Value::Array(["f64", "f32"].map(|kind| Value::String(kind.into())).into());
        target.insert(
            "specialization".into(),
            Value::Table(
                r#"
schema_version = 2
name = "scatter-device"
layout = "dense-host-v1"
device_arithmetic = "nvptx-f32"
integer_deployment = "word"
admits_nested_map_frames = false
max_call_partition_operations = 256
local_budget_bytes = 4096
max_unrolled_operations = 1024
max_unrolled_passes = 32
"#
                .parse()?,
            ),
        );
        if matches!(precision, CallPrecision::Binary32Wide) {
            target["specialization"]["integer_deployment"] = Value::String("wide".into());
        }
    }
    let files = target["files"]
        .as_array_mut()
        .context("CUDA target files")?;
    for &name in output_files {
        let template = format!("{name}.jinja");
        fs::copy(source.join(&template), directory.join(&template))?;
        files.push(Value::Table(Table::from_iter([
            ("path".into(), Value::String(name.into())),
            ("template".into(), Value::String(template)),
        ])));
    }
    fs::write(directory.join("target.toml"), toml::to_string(&target)?)?;
    Ok(())
}

fn digit_overlay(cccl: &Path, overlay: &Path, generated: &Path) -> Result<()> {
    let relative = Path::new("cub/block/radix_rank_sort_operations.cuh");
    let source = fs::read_to_string(cccl.join(relative))?;
    let digit = "    return ::cuda::std::uint32_t(this->ProcessFloatMinusZero(key) >> UnsignedBits(bit_start)) & mask;";
    ensure!(
        source.matches(digit).count() == 1 && source.contains("mask((1 << num_bits) - 1)"),
        "Expected the CCCL 3.4.3 shifted word and contiguous low-bit mask"
    );
    let projected = fs::read_to_string(generated.join("radix_digit_call.inc"))?;
    let header = overlay.join(relative);
    fs::create_dir_all(header.parent().context("CCCL overlay path")?)?;
    fs::write(header, source.replace(digit, projected.trim_end()))?;
    Ok(())
}

fn nvcc(args: &Args, generated: &Path, overlay: Option<&Path>) -> Command {
    let mut command = Command::new(&args.nvcc);
    command
        .args(["-arch=sm_86", "--std=c++17", "-O3"])
        .arg("-I")
        .arg(generated);
    if let Some(overlay) = overlay {
        command.arg("-I").arg(overlay);
    }
    command
        .arg("-I")
        .arg(&args.cccl_include)
        .arg("-L")
        .arg(&args.cudart_dir);
    command
}

fn create_build(args: &Args) -> Result<PathBuf> {
    let nvcc_version = Command::new(&args.nvcc).arg("--version").output()?;
    ensure!(
        nvcc_version.status.success()
            && String::from_utf8_lossy(&nvcc_version.stdout).contains("V13.4.92"),
        "Expected CUDA 13.4.92 for the pinned scatter deployment"
    );
    fs::create_dir(&args.output)?;
    Ok(args.output.canonicalize()?)
}

fn compile_model(
    root: &Path,
    args: &Args,
    output: &Path,
    fixture: &Path,
    model: &str,
) -> Result<()> {
    checked(
        Command::new(&args.compiler)
            .arg("--cache-dir")
            .arg(output.join("cache"))
            .arg("compile")
            .arg(fixture.join(format!("{model}.mo")))
            .args(["--model", model, "--source-root"])
            .arg(root.join("modelica/Rumoca"))
            .arg("--source-root")
            .arg(&args.msl)
            .arg("--target")
            .arg(output.join("target"))
            .arg("-o")
            .arg(output.join("generated")),
    )
}

fn prepare_resident_target(
    root: &Path,
    fixture: &Path,
    target: &Path,
    precision: CallPrecision,
    bindings: &str,
    output_files: &[&str],
) -> Result<()> {
    let mut files = vec![bindings];
    files.extend_from_slice(output_files);
    prepare_target(root, fixture, target, &files, precision)?;
    let owners = fs::read_to_string(fixture.join("resident_operators.cuh.jinja"))?;
    let selector = target.join(format!("{bindings}.jinja"));
    let signatures = fs::read_to_string(&selector)?;
    let render = fs::read_to_string(fixture.join("resident_owner_bindings.cuh.jinja"))?;
    fs::write(selector, format!("{owners}\n{signatures}\n{render}"))?;
    Ok(())
}

fn compile_resident_owners(
    root: &Path,
    args: &Args,
    fixture: &Path,
    output: &Path,
    model: &str,
    precision: CallPrecision,
    bindings: &str,
) -> Result<PathBuf> {
    fs::create_dir(output)?;
    prepare_resident_target(
        root,
        fixture,
        &output.join("target"),
        precision,
        bindings,
        &[],
    )?;
    compile_model(root, args, output, fixture, model)?;
    Ok(output.join("generated").join(bindings))
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let output = create_build(args)?;
    let mut output_files = vec![
        "radix_digit.cuh",
        "radix_digit_call.inc",
        "standalone_radix.cu",
        "standalone_radix.h",
    ];
    if args.check {
        output_files.push("radix_reference.cu");
    }
    prepare_target(
        root,
        &fixture,
        &output.join("target"),
        &output_files,
        CallPrecision::Binary32,
    )?;
    compile_model(root, args, &output, &fixture, "RadixSortParity")?;
    let generated = output.join("generated");
    let overlay = output.join("cccl-overlay");
    digit_overlay(&args.cccl_include, &overlay, &generated)?;
    checked(
        nvcc(args, &generated, Some(&overlay))
            .arg("--cubin")
            .arg(generated.join("standalone_radix.cu"))
            .arg("-o")
            .arg(output.join("radix_sort.cubin")),
    )?;
    build_library(
        args,
        &generated,
        Some(&overlay),
        &output,
        "standalone_radix",
        "rumoca_radix",
    )?;
    if args.check {
        build_library(
            args,
            &generated,
            Some(&overlay),
            &output,
            "radix_reference",
            "rumoca_radix_reference",
        )?;
        run_probe(
            args,
            &scatter_fixtures(root).join("standalone_radix_check.rs"),
            &output.join("check_radix"),
            &[&output],
            &["rumoca_radix", "rumoca_radix_reference"],
            &[&output.join("radix_graph.dot")],
        )?;
    }
    println!("{}", output.display());
    Ok(())
}

fn build_library(
    args: &Args,
    generated: &Path,
    overlay: Option<&Path>,
    output: &Path,
    source: &str,
    name: &str,
) -> Result<()> {
    checked(
        nvcc(args, generated, overlay)
            .args(["--shared", "--cudart=shared", "-Xcompiler=-fPIC"])
            .arg(generated.join(format!("{source}.cu")))
            .arg("-o")
            .arg(output.join(format!("lib{name}.so"))),
    )
}

fn run_probe(
    args: &Args,
    fixture: &Path,
    probe: &Path,
    library_paths: &[&Path],
    libraries: &[&str],
    arguments: &[&Path],
) -> Result<()> {
    let cuda = args.cudart_dir.canonicalize()?;
    let paths = library_paths.iter().copied().chain([cuda.as_path()]);
    let mut rustc = Command::new("rustc");
    rustc.args(["--edition=2024", "-O"]).arg(fixture);
    for path in paths.clone() {
        rustc.arg(format!("-Lnative={}", path.display()));
        rustc.arg(format!("-Clink-arg=-Wl,-rpath,{}", path.display()));
    }
    for library in libraries.iter().copied().chain(["cudart"]) {
        rustc.arg("-l").arg(format!("dylib={library}"));
    }
    checked(rustc.arg("-o").arg(probe))?;
    let inherited = std::env::var_os("LD_LIBRARY_PATH").unwrap_or_default();
    let library_path = std::env::join_paths(
        paths
            .map(Path::to_path_buf)
            .chain(std::env::split_paths(&inherited)),
    )?;
    checked(
        Command::new(probe)
            .env("LD_LIBRARY_PATH", library_path)
            .args(arguments),
    )
}
