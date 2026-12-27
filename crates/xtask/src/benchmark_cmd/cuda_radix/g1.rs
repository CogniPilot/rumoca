// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compile a held-control Modelica interval and compare its GPU state with the reference.
use super::{
    CallPrecision, checked, compile_with_roots,
    machine_code::instruction_hash,
    prepare_resident_target,
    resident_sources::{modelica, subset},
};
use crate::benchmark_cmd::compute::tune;
use crate::benchmark_cmd::{
    cuda_builds::{compile_pair, split_compile},
    microduck_cuda::hash,
    nabla::g1,
};
use anyhow::{Context, Result, ensure};
use sha2::{Digest, Sha256};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};
use toml::{Table, Value};

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    /// Fresh build directory, or an existing build with --replay.
    output: PathBuf,
    /// Output of verify nabla ... g1 --worlds N.
    reference: PathBuf,
    /// MuJoCo Warp arm captured on the same inputs and device.
    #[arg(long)]
    warp_reference: Option<PathBuf>,
    #[arg(long, required_unless_present = "replay")]
    compiler: Option<PathBuf>,
    /// Modelica Standard Library source root.
    #[arg(long, required_unless_present = "replay", requires = "compiler")]
    msl: Option<PathBuf>,
    /// Audit the staged source subset against complete libraries.
    #[arg(long, requires = "msl")]
    full_source_roots: bool,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    /// Reuse the built cubin with another input batch.
    #[arg(long, conflicts_with = "compiler")]
    replay: bool,
    /// Build the trace or control kernel without loading the GPU. Validate it later with --replay.
    #[arg(long, conflicts_with_all = ["replay","capture","cuda_stack_bytes","free_only"])]
    compile_only: bool,
    /// Select the compiler's checked Integer widths. Original measurements used wide.
    #[arg(long, value_parser = ["wide", "word", "compact"], conflicts_with = "replay")]
    integer_deployment: Option<String>,
    /// Check this full-trajectory build before timing just the final-state entry.
    #[arg(long, required_unless_present = "check_only", conflicts_with_all = [
        "isolated", "smooth_check", "contact_check", "newton_check"
    ])]
    trace_build: Option<PathBuf>,
    /// Assign a warp to each world for the checked independent Maps.
    #[arg(long, requires = "trace_build")]
    warp_maps: bool,
    /// Run two ordered, Modelica-defined regions per tick.
    #[arg(long, requires = "trace_build", conflicts_with = "warp_maps")]
    split: bool,
    /// Use the warp-wide schedule of the Modelica pyramid operators.
    #[arg(long, requires_all = ["split", "deployment"])]
    tiled: bool,
    /// Schedule the full hinge tree and contact manifold by level on the warp.
    #[arg(long, requires = "tiled")]
    tree: bool,
    /// Compile two independent entries in parallel, each with one optimizer partition.
    #[arg(long,requires="tree",conflicts_with_all=["fast_check","replay"])]
    parallel_build: bool,
    /// Tune this checked deployment with N fresh builds including the baseline.
    #[arg(long,requires_all=["tree","check_only"],conflicts_with_all=["replay","compile_only","capture","free_only","profile_stages","warp_reference"],value_parser=clap::value_parser!(u32).range(2..=512))]
    tune: Option<u32>,
    /// Score additional reference batches with equal weight.
    #[arg(long, requires = "tune")]
    tune_reference: Vec<PathBuf>,
    /// Register partition and allocation details for this deployment device.
    #[arg(long, requires = "tune")]
    tune_device: Option<PathBuf>,
    /// Record CUDA event times for each verified split stage on the recorded ticks.
    #[arg(long,requires_all=["split","check_only"],conflicts_with_all=["compile_only","fast_check"])]
    profile_stages: bool,
    /// Interleave the same input on an existing checked build as a timing control.
    #[arg(long,requires_all=["profile_stages","capture"],conflicts_with_all=["profile_residency","tune"])]
    timing_control: Option<PathBuf>,
    /// Identify the response to launch-time residency limits on both stages.
    #[arg(long, requires_all=["split","check_only"], conflicts_with_all=["compile_only","fast_check"])]
    profile_residency: bool,
    #[arg(skip)]
    compare_residency: Option<[u32; 2]>,
    /// Add whole batches from an untimed calibration rollout to the first reference.
    #[arg(long,requires_all=["split","check_only"],conflicts_with_all=["free_only","compile_only","fast_check","warp_reference"])]
    profile_rollout: Option<PathBuf>,
    /// Override the split target's [cuda_maps] launch policy at compile time.
    #[arg(long, requires = "split", conflicts_with = "replay")]
    deployment: Option<PathBuf>,
    /// Check only free flight. Both contact corpora run by default.
    #[arg(long)]
    free_only: bool,
    /// Save all native states for comparison outside the measured interval.
    #[arg(long)]
    capture: Option<PathBuf>,
    /// Submit once for parity and suppress every timing ratio.
    #[arg(long)]
    check_only: bool,
    /// Restart every tick from the recorded Nabla state and compare contact IDs and acceleration.
    #[arg(long, requires = "check_only", conflicts_with = "warp_reference")]
    isolated: bool,
    /// Compare the implicit factor with Nabla and the first smooth solve with Warp.
    #[arg(long, requires_all = ["check_only", "warp_reference"], conflicts_with = "isolated")]
    smooth_check: bool,
    /// Compare pairs, contact geometry, Jacobians and row coefficients before the Newton solve.
    #[arg(long, requires = "check_only", conflicts_with_all = ["isolated","smooth_check","warp_reference"])]
    contact_check: bool,
    /// Replay the first two Newton directions and updates from each recorded pre-step state.
    #[arg(long, requires = "check_only", conflicts_with_all = ["isolated","smooth_check","contact_check","warp_reference"])]
    newton_check: bool,
    /// Use NVCC fast compilation only for untimed diagnostics.
    #[arg(long, requires = "check_only", conflicts_with = "replay")]
    fast_check: bool,
    /// Explicit linked stack ceiling per thread for diagnostic builds.
    #[arg(long, requires = "check_only")]
    cuda_stack_bytes: Option<std::num::NonZeroU32>,
}

pub(super) fn sources(root: &Path, output: &Path, msl: &Path, full: bool) -> Result<Vec<PathBuf>> {
    let rumoca = root.join("modelica/Rumoca");
    let packs = root.join("modelica/packs/RumPakStd");
    let icons = &["package.mo", "Icons.mo"];
    let Some(msl_package) = modelica(msl, icons).filter(|_| !full) else {
        return Ok(vec![rumoca, packs, msl.to_owned()]);
    };
    let local = output.join("sources");
    let library = local.join("Rumoca");
    let entities = local.join("RumPakStd");
    subset(
        &rumoca,
        &library,
        &[
            "package.mo",
            "Collision/package.mo",
            "Collision/PyramidalContact.mo",
            "MathUtilities/package.mo",
            "MathUtilities/fusedMultiplyAdd.mo",
            "LieGroups/package.mo",
            "LieGroups/SO3/package.mo",
            "LieGroups/SO3/Dcm/package.mo",
            "LieGroups/SO3/Dcm/exp_map.mo",
            "LieGroups/SO3/Quat/package.mo",
            "LieGroups/SO3/Quat/exp_map.mo",
            "LieGroups/SO3/Quat/normalize.mo",
            "LieGroups/SO3/Quat/product.mo",
            "LieGroups/SO3/Quat/to_DCM.mo",
            "LieGroups/SO3/Quat/wedge.mo",
            "LinearAlgebra/package.mo",
            "LinearAlgebra/LowerTriangular/package.mo",
            "LinearAlgebra/SymmetricMatrix/package.mo",
            "MultiBodyLie/package.mo",
            "MultiBodyLie/ArticulatedBody.mo",
            "MultiBodyLie/CenterOfMassFrame.mo",
            "MultiBodyLie/FusedKinematics.mo",
            "MultiBodyLie/RootFrame.mo",
            "MultiBodyLie/CapsuleManifold.mo",
            "MultiBodyLie/ColumnCholesky.mo",
            "MultiBodyLie/Integration.mo",
            "MultiBodyLie/UnilateralNewton.mo",
            "MultiBodyLie/PyramidBlocks.mo",
            "MultiBodyLie/PyramidSteps.mo",
            "MultiBodyLie/HingeSteps.mo",
        ],
    )?;
    subset(
        &packs,
        &entities,
        &[
            "package.mo",
            "Entities/package.mo",
            "Entities/UnitreeG1/package.mo",
            "Entities/UnitreeG1/Data.mo",
            "Entities/UnitreeG1/Contacts.mo",
            "Entities/UnitreeG1/Dynamics.mo",
            "Entities/UnitreeG1/Constrained.mo",
        ],
    )?;
    let standard = local.join("Modelica");
    subset(&msl_package, &standard, icons)?;
    Ok(vec![library, entities, standard])
}

fn stage(root: &Path, fixture: &Path, target: &Path, binding: &str, args: &Args) -> Result<()> {
    prepare_resident_target(
        root,
        fixture,
        target,
        CallPrecision::Binary32Wide,
        binding,
        &[],
    )?;
    if args.split {
        let entry = target.join(format!("{binding}.jinja"));
        let printer = root.join(
            "crates/rumoca-phase-codegen/src/templates/cuda-ode/batch/resident_pair.cu.jinja",
        );
        let mut combined = fs::read_to_string(&entry)?;
        if args.tiled {
            let templates = root.join(super::NEWTON_TEMPLATES);
            let mut units = vec!["operators", "factor", "blocks", "solve"];
            if args.tree {
                combined.insert_str(0, "{% set project_primal_calls = true %}\n");
                combined.push_str("\n{% set pair_compact_columns = true %}\n");
                units.extend(["tree", "dynamics", "contacts", "assembly"]);
            }
            combined.push_str("\n{% set pair_update_fold = true %}\n");
            combined.push_str("\n{% macro pair_operators(fields,pair_launch) %}\n");
            for unit in units {
                let path = templates.join(format!("pyramid_{unit}.cuh.jinja"));
                combined.push('\n');
                combined.push_str(
                    &fs::read_to_string(&path).with_context(|| path.display().to_string())?,
                );
            }
            combined.push_str("\n{% endmacro %}\n");
        }
        combined.push('\n');
        combined.push_str(&fs::read_to_string(printer)?);
        fs::write(entry, combined)?;
    }
    let path = target.join("target.toml");
    let mut manifest: Table = fs::read_to_string(&path)?.parse()?;
    manifest.remove("partials");
    if let Some(policy) = args.integer_deployment.as_deref() {
        manifest["specialization"]["integer_deployment"] = Value::String(policy.to_owned());
    }
    manifest.insert("cuda_packed_calls".into(), Value::Boolean(true));
    if let Some(path) = &args.deployment {
        let overrides: Table = fs::read_to_string(path)?.parse()?;
        ensure!(
            overrides.len() == 1
                && overrides
                    .get("cuda_maps")
                    .and_then(Value::as_table)
                    .is_some_and(|v| v.contains_key("pair")),
            "ordered split deployment requires only a [cuda_maps.pair] policy"
        );
        manifest.extend(overrides);
    }
    if args.warp_maps {
        manifest.insert(
            "cuda_maps".into(),
            Value::Table(
                "min_points = 16\nwarp_scratch_bytes = 24576\nwarp_local_bytes = 16384".parse()?,
            ),
        );
    }
    let files = manifest["files"].as_array_mut().context("CUDA files")?;
    files.retain(|file| file["path"].as_str() == Some(binding));
    ensure!(files.len() == 1, "expected one CUDA entry");
    fs::write(path, toml::to_string(&manifest)?)?;
    Ok(())
}

fn compile(root: &Path, args: &Args, cubin: &Path) -> Result<()> {
    let compiler = args.compiler.as_ref().context("missing compiler")?;
    let fixture = root.join("examples/benchmarks/unitree_g1");
    let start = Instant::now();
    fs::create_dir(&args.output)?;
    let (binding, model) = if args.tree {
        ("g1_tree.cuh", "G1Tree")
    } else if args.tiled {
        ("g1_tiles.cuh", "G1Tiles")
    } else if args.split {
        ("g1_split.cuh", "G1Split")
    } else if args.trace_build.is_some() {
        ("g1_control.cuh", "G1Control")
    } else if args.contact_check {
        ("g1_contacts.cuh", "G1ContactCheck")
    } else if args.newton_check {
        ("g1_newton.cuh", "G1NewtonCheck")
    } else if args.smooth_check {
        ("g1_smooth.cuh", "G1SmoothCheck")
    } else if args.isolated {
        ("g1_isolated.cuh", "G1IsolatedStep")
    } else {
        ("g1_owners.cuh", "G1ConstrainedInterval")
    };
    stage(root, &fixture, &args.output.join("target"), binding, args)?;
    compile_with_roots(
        compiler,
        &args.output,
        &fixture,
        model,
        &sources(
            root,
            &args.output,
            args.msl.as_deref().context("missing MSL root")?,
            args.full_source_roots,
        )?
        .iter()
        .map(PathBuf::as_path)
        .collect::<Vec<_>>(),
    )?;
    let generated = start.elapsed().as_secs_f64();
    if args.parallel_build {
        compile_pair(
            &args.nvcc,
            "-arch=sm_86",
            &args.output.join("generated").join(binding),
            cubin,
        )?;
    } else {
        let mut nvcc = Command::new(&args.nvcc);
        if args.tree {
            split_compile(&mut nvcc);
        }
        checked(
            nvcc.args(args.fast_check.then_some("--Ofast-compile=max"))
                .args([
                    "-x",
                    "cu",
                    "-arch=sm_86",
                    "--fmad=false",
                    "-lineinfo",
                    "-Xptxas=-v",
                    "--cubin",
                ])
                .arg(args.output.join("generated").join(binding))
                .arg("-o")
                .arg(cubin),
        )?;
    }
    println!(
        "G1 Modelica to CUDA {generated:.3} s, through cubin {:.3} s",
        start.elapsed().as_secs_f64()
    );
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    ensure!(
        !args.profile_residency
            || args.tune.is_some()
            || (args.profile_stages && args.capture.is_some()),
        "--profile-residency requires --tune or both --profile-stages and --capture"
    );
    ensure!(
        args.profile_rollout.is_none()
            || args.tune.is_some()
            || (args.profile_stages && args.capture.is_some()),
        "--profile-rollout requires --tune or both --profile-stages and --capture"
    );
    if let Some(count) = args.tune {
        let request = tune::Request {
            root,
            output: &args.output,
            count,
            compiler: args.compiler.as_deref().context("missing compiler")?,
            baseline: args.deployment.as_deref().context("missing deployment")?,
            device: args.tune_device.as_deref(),
        };
        return request.search(|dir, sample| {
            let mut measured = args.clone();
            measured.tune = None;
            measured.profile_stages = true;
            measured.profile_residency = false;
            match sample {
                tune::Sample::Compile { target, calibrate } => {
                    measured.output = dir.join("build");
                    measured.deployment = Some(target.to_owned());
                    measured.profile_residency = args.profile_residency && calibrate;
                    measured.timing_control =
                        (!calibrate).then(|| args.output.join("trial-000/build"));
                }
                tune::Sample::Replay { build, limits } => {
                    measured.output = build.to_owned();
                    measured.deployment = None;
                    measured.compare_residency = Some(limits);
                }
            }
            for (i, path) in std::iter::once(&args.reference)
                .chain(&args.tune_reference)
                .enumerate()
            {
                measured.reference = path.clone();
                measured.replay = measured.compare_residency.is_some() || i > 0;
                measured.capture = Some(dir.join(format!("capture{i}")));
                execute(root, &measured)?;
                measured.profile_rollout = None;
            }
            Ok(())
        });
    }
    execute(root, args)
}

struct Modules {
    cubin: PathBuf,
    consumer: Option<PathBuf>,
    digest: String,
}

fn resolve_modules(root: &Path, args: &Args) -> Result<Modules> {
    let cubin = args.output.join(if args.trace_build.is_some() {
        "control.cubin"
    } else if args.contact_check {
        "contacts.cubin"
    } else if args.newton_check {
        "newton-v2.cubin"
    } else if args.smooth_check {
        "smooth.cubin"
    } else if args.isolated {
        "isolated-v2.cubin"
    } else {
        "g1.cubin"
    });
    if !args.replay {
        compile(root, args, &cubin)?;
    }
    let consumer = cubin.with_extension("consumer.cubin");
    let second = args.split && consumer.try_exists()?;
    let mut digest = hash(&cubin)?;
    if second {
        let other = hash(&consumer)?;
        for (module, entry) in [
            (&cubin, "G1Split_producer"),
            (&consumer, "G1Split_consumer"),
        ] {
            println!(
                "{entry} instructions SHA-256 {}",
                instruction_hash(module, entry)?
            );
        }
        println!("G1 producer SHA-256 {digest} consumer SHA-256 {other}");
        digest = format!(
            "{:x}",
            Sha256::digest(format!("{digest}{other}").as_bytes())
        );
    }
    println!("G1 native cubin SHA-256 {digest}");
    Ok(Modules {
        cubin,
        consumer: second.then_some(consumer),
        digest,
    })
}

fn execute(root: &Path, args: &Args) -> Result<()> {
    ensure!(
        !args.fast_check || args.isolated || args.newton_check,
        "fast builds are limited to isolated step and Newton diagnostics"
    );
    const POSITION_BYTES: u64 = 36 * size_of::<f32>() as u64;
    const BATCH_BYTES: u64 = 4096 * POSITION_BYTES;
    let worlds = match fs::metadata(args.reference.join("free/q.bin"))?.len() {
        POSITION_BYTES => 1,
        BATCH_BYTES => 4096,
        n => anyhow::bail!("invalid G1 position capture size {n}"),
    };
    let cases = if let Some(warp) = &args.warp_reference {
        let comparison = g1::compare(&args.reference, warp, worlds)?;
        ensure!(
            args.check_only || comparison.same_contacts,
            "unverified or divergent G1 reference contact pairs. Use --check-only"
        );
        comparison.cases
    } else {
        g1::inspect(&args.reference, worlds, false)?.cases
    };
    let Modules {
        cubin,
        consumer,
        digest,
    } = resolve_modules(root, args)?;
    if args.compile_only {
        return Ok(());
    }
    let mut runner = Command::new("cargo");
    g1::pin(&mut runner, Some(&args.reference))?;
    runner
        .args([
            "run",
            "--quiet",
            "--locked",
            "--profile",
            "msl-fast",
            "-p",
            "rumoca-exec-cuda",
            "--example",
            "g1_forward",
            "--",
            "--worlds",
            &worlds.to_string(),
            "--cases",
            &cases.join(","),
            "--cubin",
        ])
        .arg(cubin)
        .arg("--reference")
        .arg(&args.reference);
    if let Some(path) = &args.trace_build {
        let trace = path.join("g1.cubin");
        println!("G1 diagnostic cubin SHA-256 {}", hash(&trace)?);
        runner.arg("--trace-cubin").arg(trace);
    }
    if let Some(path) = consumer {
        runner.arg("--consumer-cubin").arg(path);
    }
    if args.split {
        runner.arg("--split");
    }
    let mut control = String::from("-");
    if let Some(output) = &args.timing_control {
        let mut baseline = args.clone();
        baseline.replay = true;
        baseline.output.clone_from(output);
        let files = resolve_modules(root, &baseline)?;
        runner.arg("--control-cubin").arg(files.cubin);
        if let Some(consumer) = files.consumer {
            runner.arg("--control-consumer").arg(consumer);
        }
        control = files.digest;
    }
    profile_flags(&mut runner, args);
    diagnostic_flags(&mut runner, args);
    checked(&mut runner)?;
    if args.profile_stages
        && let Some(dir) = &args.capture
    {
        fs::write(dir.join("images.tsv"), format!("{digest}\t{control}\n"))?;
    }
    Ok(())
}

fn diagnostic_flags(runner: &mut Command, args: &Args) {
    if args.warp_maps {
        runner.arg("--warp-maps");
    }
    if let Some(warp) = &args.warp_reference {
        runner.arg("--warp-reference").arg(warp);
    }
    if args.free_only {
        runner.arg("--free-only");
    }
    if let Some(path) = &args.capture {
        runner.arg("--capture").arg(path);
    }
    if args.check_only {
        runner.arg("--check-only");
    }
    if args.contact_check {
        runner.arg("--contact-check");
    }
    if args.isolated {
        runner.arg("--isolated");
    }
    if args.smooth_check {
        runner.arg("--smooth-check");
    }
    if args.newton_check {
        runner.arg("--newton-check");
    }
    if let Some(bytes) = args.cuda_stack_bytes {
        runner.arg("--cuda-stack-bytes").arg(bytes.to_string());
    }
}

fn profile_flags(runner: &mut Command, args: &Args) {
    if args.profile_stages {
        runner.arg("--profile-stages");
    }
    if args.profile_residency {
        runner.arg("--profile-residency");
    }
    if let Some(limits) = args.compare_residency {
        runner
            .arg("--compare-residency")
            .args(limits.map(|x| x.to_string()));
    }
    if let Some(path) = &args.profile_rollout {
        runner.arg("--profile-rollout").arg(path);
    }
}
