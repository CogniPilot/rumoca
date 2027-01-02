//! Build standalone, pinned CUDA deployments of the Modelica scatter operators.

mod action_targets;
pub(crate) mod binned;
mod contact;
pub(crate) mod counter;
pub(crate) mod free_prefix;
mod g1;
mod g1_carry;
mod g1_deployment;
mod g1_hoi;
mod g1_ppo;
mod g1_pullback;
mod machine_code;
mod mass_layout;
mod microduck_policy;
mod mjlab_policy;
mod newton_init;
mod policy_actor;
mod policy_fixture;
mod policy_update;
pub(super) mod resident_sources;
mod sonic_inertia;

use super::cuda_builds::{checked, stage_compiler};
use anyhow::{Context, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};
use toml::{Table, Value};

pub(super) use g1_hoi::assess_carry;
pub(super) use policy_actor::submit_walking;
pub(super) use policy_fixture::{median_ns, stage_policy_draws};

pub(super) const NEWTON_TEMPLATES: &str = "crates/rumoca-exec-cuda/templates/newton";

#[derive(clap::Subcommand, Clone, Debug, Eq, PartialEq)]
pub(crate) enum CudaCommand {
    /// Require identical CUDA target, parameter layout and linked instructions for two named kernels.
    #[command(name = "cuda-compare-entry")]
    CompareEntry {
        reference: PathBuf,
        reference_entry: String,
        candidate: PathBuf,
        candidate_entry: String,
    },
    /// Compare event localization against fixed-step contact on identical CUDA batches.
    #[command(name = "cuda-contact-sensitivity")]
    Contact(contact::Args),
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
    /// Replay existing SONIC 089 CUDA cubins against the captured snapshots.
    #[command(name = "cuda-sonic-free-prefix-replay")]
    SonicFreePrefixReplay(free_prefix::ReplayArgs),
    /// Build the standalone SONIC 089 inertia cubin with the reference launch ABI.
    #[command(name = "cuda-sonic-inertia")]
    SonicInertia(sonic_inertia::Args),
    /// Repeat paired SONIC 089 inertia measurements using an existing build.
    #[command(name = "cuda-sonic-inertia-replay")]
    SonicInertiaReplay(sonic_inertia::ReplayArgs),
    /// Verify and time the resident Modelica policy action used by hosted PPO.
    #[command(name = "cuda-policy-actor")]
    PolicyActor(Args),
    /// Build the SONIC 089 task signals shared by MJLab and native PPO.
    #[command(name = "cuda-mjlab-signals")]
    MjlabSignals(Args),
    /// Build the standalone GPU sampling kernels shared by PPO and first-order learning.
    #[command(name = "cuda-policy-sampler")]
    PolicySampler(mjlab_policy::SamplerArgs),
    /// Check a Modelica PPO update against the pinned MJLab actor, critic and optimizer.
    #[command(name = "cuda-mjlab-policy")]
    MjlabPolicy(mjlab_policy::PolicyArgs),
    /// Build and compare ordered CUDA mass product layouts on an AgiBot fixture.
    #[command(name = "cuda-mass-layout")]
    MassLayout(mass_layout::MassLayoutArgs),
    /// Build and verify the native SONIC 089 sparse Newton initial state.
    #[command(name = "cuda-sonic-newton-init")]
    SonicNewtonInit(Box<newton_init::NewtonInitArgs>),
    /// Replay G1 Modelica forward dynamics against a pinned NablaEngine capture.
    #[command(name = "cuda-g1")]
    G1(Box<g1::Args>),
    /// Check the coupled G1 and free box against a captured NablaPO interval.
    #[command(name = "cuda-g1-carry", visible_alias = "cuda-carry-physics")]
    G1Carry(g1_carry::Args),
    /// Prepare the native G1 pick-up and carry task from the original motion clip.
    #[command(name = "cuda-g1-hoi", visible_alias = "cuda-carry-prepare")]
    G1Hoi(g1_hoi::Args),
    /// Train a new G1 carry policy from the screened native clip.
    #[command(name = "cuda-g1-train", visible_alias = "cuda-carry-train")]
    G1Train(g1_hoi::Train),
    /// Run the `check_pullbacks` verification battery on the device pullbacks.
    #[command(name = "cuda-g1-pullback")]
    G1Pullback(Box<g1_pullback::Args>),
    /// Compile the Modelica action-target operators and replay a captured gradient batch.
    #[command(name = "cuda-action-targets")]
    ActionTargets(action_targets::Args),
    /// Compare live G1 PPO with one common task and learner.
    #[command(name = "cuda-g1-ppo")]
    G1Ppo(g1_ppo::Args),
}

impl CudaCommand {
    pub(crate) fn run(&self, root: &Path) -> Result<()> {
        match self {
            Self::CompareEntry {
                reference,
                reference_entry,
                candidate,
                candidate_entry,
            } => machine_code::require_equal_entry(
                reference,
                reference_entry,
                candidate,
                candidate_entry,
            ),
            Self::Contact(args) => contact::run(root, args),
            Self::MapStages(args) => super::cuda_map_stages::run(root, args),
            Self::Radix(args) => run(root, args),
            Self::Counter(args) => counter::run(root, args),
            Self::Binned(args) => binned::run(root, args),
            Self::G1(args) => g1::run(root, args),
            Self::G1Carry(args) => g1_carry::run(root, args),
            Self::G1Hoi(args) => g1_hoi::run(root, args),
            Self::G1Train(args) => g1_hoi::train(args),
            Self::G1Pullback(args) => g1_pullback::run(root, args),
            Self::ActionTargets(args) => action_targets::run(root, args),
            Self::G1Ppo(args) => g1_ppo::run(root, args),
            Self::SonicFreePrefix(args) => free_prefix::run(root, args),
            Self::SonicFreePrefixReplay(args) => free_prefix::run_replay(root, args),
            Self::SonicInertia(args) => sonic_inertia::run(root, args),
            Self::SonicInertiaReplay(args) => sonic_inertia::run_replay(root, args),
            Self::PolicyActor(args) => policy_actor::run(root, args),
            Self::MjlabSignals(args) => {
                ensure!(!args.check, "use mjlab-agibot to exercise the task signals");
                let build = create_build(args)?;
                policy_actor::build_signals(
                    root,
                    args,
                    &build.join("signals"),
                    CallPrecision::Binary32Wide,
                )
            }
            Self::PolicySampler(args) => args.compile(root),
            Self::MjlabPolicy(args) => mjlab_policy::run(root, args),
            Self::MassLayout(args) => mass_layout::run(root, args),
            Self::SonicNewtonInit(args) => newton_init::run(root, args),
        }
    }
}

fn scatter_fixtures(root: &Path) -> PathBuf {
    root.join("crates/rumoca-exec-cuda/fixtures/scatter")
}

#[derive(Clone, Copy)]
pub(super) enum CallPrecision {
    Binary32,
    Binary32Wide,
    Binary64,
}

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    pub(super) compiler: PathBuf,
    pub(super) msl: PathBuf,
    pub(super) output: PathBuf,
    #[arg(long)]
    pub(super) cccl_include: PathBuf,
    #[arg(long)]
    pub(super) cudart_dir: PathBuf,
    #[arg(long, default_value = "nvcc")]
    pub(super) nvcc: PathBuf,
    #[arg(long, default_value = "sm_86")]
    pub(super) arch: String,
    #[arg(long)]
    pub(super) check: bool,
    /// Audit the staged inputs against the complete Rumoca and MSL trees.
    #[arg(long)]
    pub(super) full_source_roots: bool,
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
    let shared = root.join(NEWTON_TEMPLATES);
    for &name in output_files {
        let template = format!("{name}.jinja");
        let common = shared.join(&template);
        let input = if common.try_exists()? {
            common
        } else {
            source.join(&template)
        };
        fs::copy(&input, directory.join(&template))
            .with_context(|| format!("stage CUDA template {}", input.display()))?;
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
        .arg(format!("-arch={}", args.arch))
        .args(["--std=c++17", "-O3"])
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

pub(super) fn create_build(args: &Args) -> Result<PathBuf> {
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
    compile_model_with(
        root,
        &args.compiler,
        args.full_source_roots.then_some(args.msl.as_path()),
        output,
        fixture,
        model,
    )
}

fn compile_model_with(
    root: &Path,
    compiler: &Path,
    full_msl: Option<&Path>,
    output: &Path,
    fixture: &Path,
    model: &str,
) -> Result<()> {
    let library = root.join("modelica/Rumoca");
    if let Some(msl) = full_msl {
        return compile_with_roots(compiler, output, fixture, model, &[&library, msl]);
    }
    let package = resident_sources::stage(&library, output)?;
    compile_with_roots(compiler, output, fixture, model, &[&package])
}

fn compile_with_roots(
    compiler: &Path,
    output: &Path,
    fixture: &Path,
    model: &str,
    roots: &[&Path],
) -> Result<()> {
    let entry = resident_sources::local_entry(
        &fixture.join(format!("{model}.mo")),
        output,
        roots.first().copied(),
    )?;
    compile_entry(compiler, output, &entry, model, roots)
}

fn compile_entry(
    compiler: &Path,
    output: &Path,
    entry: &Path,
    model: &str,
    roots: &[&Path],
) -> Result<()> {
    checked(&mut model_command(
        compiler,
        output,
        entry,
        model,
        roots,
        &output.join("target"),
    ))
}

pub(super) fn model_command(
    compiler: &Path,
    output: &Path,
    entry: &Path,
    model: &str,
    roots: &[&Path],
    target: &Path,
) -> Command {
    let mut command = stage_compiler(compiler);
    command
        .arg("--cache-dir")
        .arg(output.join("cache"))
        .arg("compile")
        .arg(entry)
        .args(["--model", model]);
    for source in roots {
        command.arg("--source-root").arg(source);
    }
    command
        .arg("--target")
        .arg(target)
        .arg("-o")
        .arg(output.join("generated"));
    command
}

pub(super) fn prepare_resident_target(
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
    let shared = root.join(NEWTON_TEMPLATES);
    let owners = fs::read_to_string(shared.join("resident_operators.cuh.jinja"))?;
    let selector = target.join(format!("{bindings}.jinja"));
    let signatures = fs::read_to_string(&selector)?;
    let render = fs::read_to_string(shared.join("resident_owner_bindings.cuh.jinja"))?;
    fs::write(selector, format!("{owners}\n{signatures}\n{render}"))?;
    Ok(())
}

fn operator_target(
    root: &Path,
    fixture: &Path,
    target: &Path,
    binding: &str,
    ports: &str,
) -> Result<()> {
    prepare_resident_target(
        root,
        fixture,
        target,
        CallPrecision::Binary32Wide,
        binding,
        &[],
    )?;
    let entry = target.join(format!("{binding}.jinja"));
    let bindings = fs::read_to_string(&entry)?;
    let shared = root.join(NEWTON_TEMPLATES);
    let reduction = fs::read_to_string(shared.join("ordered_reduction.cuh.jinja"))?;
    let mut adapter = fs::read_to_string(shared.join(ports))?;
    if ports == "regression_ports.cuh.jinja" {
        adapter.push_str(&fs::read_to_string(
            shared.join("normalized_ports.cuh.jinja"),
        )?);
    }
    fs::write(entry, format!("{bindings}\n{reduction}\n{adapter}"))?;
    let manifest = target.join("target.toml");
    let mut table: Table = fs::read_to_string(&manifest)?.parse()?;
    table.remove("partials");
    table.insert("cuda_packed_calls".into(), Value::Boolean(true));
    let files = table["files"].as_array_mut().context("CUDA files")?;
    files.retain(|file| file["path"].as_str() == Some(binding));
    ensure!(files.len() == 1, "expected a single operator entry");
    fs::write(manifest, toml::to_string(&table)?)?;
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
