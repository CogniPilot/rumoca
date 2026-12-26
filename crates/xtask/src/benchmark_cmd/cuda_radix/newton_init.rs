//! Build a resident Newton graph from Modelica, with optional pinned Warp witnesses.

mod collision_trace;
mod contact_trace;
mod convex_trace;
mod dynamics_trace;
mod mass_topology;
mod rollout_batch;
mod solver;

use super::{
    Args, CallPrecision, checked, compile_resident_model as compile_model, create_build,
    machine_code, mjlab_policy, nvcc, policy_fixture::DEFAULT_WORLDS, prepare_resident_target,
    prepare_target,
};
use crate::benchmark_cmd::cuda_builds::{self as builds, BuildOptions, Builds};
use anyhow::{Context, Result, ensure};
use std::{
    env, fs,
    io::Read,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};
use zip::ZipArchive;

const SAMPLES: usize = 24;
const DOFS: usize = 61;
const GRADIENT_STORAGE: usize = 64;
const ROWS: usize = 448;
const SPARSE: usize = 10640;
const HESSIAN_UPDATE_ENTRY: &str =
    "_update_gradient_h_incremental_sparse__locals__kernel_42091f09_cuda_kernel_forward";
pub(super) const PRECISE_CUDA: &[&str] = &["--fmad=false", "--ftz=false"];

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct NewtonInitArgs {
    #[command(flatten)]
    device: Args,
    #[command(flatten)]
    replay: super::super::CudaReplayArgs,
    #[command(flatten)]
    build: BuildOptions,
    /// Existing Warp NPZ capture from the SONIC 089 sparse Newton solver.
    #[arg(long, requires = "check")]
    trace: Vec<PathBuf>,
    /// Verify the initial constraint force and gradient from a deterministic Warp capture.
    #[arg(long, requires = "check")]
    gradient: bool,
    /// Factor the Hessian and solve using the GPU-produced gradient. Isolated clock
    /// diagnostics may need --cuda-stack-bytes set to their cubin frame size.
    #[arg(long, requires = "gradient")]
    search: bool,
    /// Assemble the Hessian from resident constraint state and sparse inputs before search.
    #[arg(long, requires_all = ["search", "radix", "binned"])]
    resident_hessian: bool,
    /// Standalone radix build for deterministic Hessian records.
    #[arg(long, requires = "resident_hessian")]
    radix: Option<PathBuf>,
    /// Standalone Binary32 binned reduction and publication build.
    #[arg(long, requires = "resident_hessian")]
    binned: Option<PathBuf>,
    /// Pinned Warp sparse Hessian seed cubin for the launch ABI audit.
    #[arg(long, requires_all = ["resident_hessian", "reference_hessian_groups"])]
    reference_hessian_seed: Option<PathBuf>,
    /// Pinned Warp deterministic grouped Hessian cubin for the launch ABI audit.
    #[arg(long, requires_all = ["resident_hessian", "reference_hessian_seed"])]
    reference_hessian_groups: Option<PathBuf>,
    /// Audit sparse Newton setup, including the two entries in the shared solver module.
    #[arg(long, value_names = ["DOF_CUBIN", "SOLVER_CUBIN", "GRADIENT_CUBIN"], num_args = 3,
          requires = "check", conflicts_with = "standalone_rollout")]
    reference_setup: Vec<PathBuf>,
    /// Audit the initial sparse products against the pinned deterministic solver.
    #[arg(long, value_names = ["INERTIA_CUBIN", "JAREF_CUBIN", "INITIAL_ROWS_CUBIN"],
          num_args = 3, requires_all = ["reference_setup", "reference_row_update"],
          conflicts_with = "standalone_rollout")]
    reference_initial_products: Vec<PathBuf>,
    /// Compare the live mass and Jacobian ray products against these pinned Warp cubins.
    #[arg(long, value_names = ["MASS_CUBIN", "JACOBIAN_CUBIN"], num_args = 2, requires = "resident_hessian")]
    reference_ray: Vec<PathBuf>,
    /// Extend the resident graph through the first line search and check it against pinned Warp.
    #[arg(long, requires = "reference_ray")]
    reference_line_search: Option<PathBuf>,
    /// Compare the row updates with the matching Warp kernel. Use the deterministic
    /// counter ABI with --row-counter and the ordinary atomic ABI otherwise.
    #[arg(long, group = "row_mode", requires = "reference_line_search")]
    reference_row_update: Option<PathBuf>,
    /// Rebuild the two-pass Newton row updates using this cuda-counter build.
    #[arg(
        long,
        value_name = "DIR",
        requires_all = ["resident_hessian", "row_mode"],
        conflicts_with = "compare_atomic_scatter"
    )]
    row_counter: Option<PathBuf>,
    /// Replay the retained and rebuilt gradients and audit the pinned Warp reset kernel.
    #[arg(long, requires = "reference_row_update")]
    reference_gradient_update: Option<PathBuf>,
    /// Replay per-DOF gradients through the deterministic radix and binned reduction.
    #[arg(long, value_names = ["INITIAL_CUBIN", "STABLE_CUBIN"], num_args = 2, requires = "reference_gradient_update")]
    reference_gradient_scatter: Vec<PathBuf>,
    /// Verify the deterministic constraint transpose with one block per world.
    #[arg(long, value_names = ["SEED_CUBIN", "BLOCK_CUBIN"], num_args = 2, requires = "reference_gradient_scatter")]
    reference_force_transpose: Vec<PathBuf>,
    /// Replay the first incremental Hessian and audit the pinned deterministic Warp launch.
    #[arg(long, requires = "reference_gradient_update")]
    reference_hessian_update: Option<PathBuf>,
    /// Check the second factor and search direction using the live Newton updates.
    #[arg(long, requires = "reference_hessian_update")]
    second_search: bool,
    /// Compare live convergence and force recovery to the pinned Warp cubins.
    #[arg(long, value_names = ["DONE_CUBIN", "RECOVERY_CUBIN"], num_args = 2, requires = "second_search")]
    reference_convergence: Vec<PathBuf>,
    /// Continue the standalone solver to termination and compare its final state.
    #[arg(long, group = "solve_mode", requires = "reference_convergence")]
    full_solve: bool,
    /// Deploy the Modelica blocked Cholesky search with one CUDA warp per world.
    #[arg(long, value_names = ["INITIAL_CUBIN", "STABLE_CUBIN"], num_args = 2, requires_all = ["full_solve", "reference_force_transpose"])]
    reference_cooperative_search: Vec<PathBuf>,
    /// Also time initial, stable, and cached Cholesky at 8192 worlds using captured systems.
    #[arg(long, requires = "reference_cooperative_search")]
    cooperative_search_throughput: bool,
    /// Continue into Euler using euler.cubin from cuda-sonic-free-prefix and an Euler trace.
    #[arg(long, requires_all = ["solve_mode", "euler_inertia"])]
    euler_build: Option<PathBuf>,
    /// Pinned-ABI inertia cubin generated by cuda-sonic-inertia.
    #[arg(long, requires = "euler_build")]
    euler_inertia: Option<PathBuf>,
    /// Regenerate motor efforts, smooth force, and smooth acceleration on the device.
    #[arg(long, requires = "euler_build")]
    live_actuation: bool,
    /// Regenerate the mass matrix, bias, and passive forces from the live pose.
    #[arg(long, requires = "live_actuation")]
    live_dynamics: bool,
    /// Generate rigid contact row values from sparse Jacobians and captured contact records.
    #[arg(long, requires_all = ["live_dynamics", "resident_hessian"])]
    live_contact_rows: bool,
    /// Generate contact coefficients and sparse columns from the resident motion axes.
    #[arg(long, requires = "live_contact_rows")]
    live_contact_jacobian: bool,
    /// Allocate the ordered rigid contact rows and their sparse support on the GPU.
    #[arg(long, requires = "live_contact_jacobian")]
    live_contact_allocation: bool,
    /// Assemble the loop, friction, and joint-limit constraints before contact packing.
    #[arg(long, requires = "live_contact_allocation")]
    live_constraint_prefix: bool,
    /// After snapshot checks, advance the native dynamics from only the initial state.
    #[arg(long, requires_all = ["live_constraint_prefix", "live_contact_publication", "reference_cooperative_search"])]
    native_rollout: bool,
    /// Run the complete resident graph without supplying or loading Warp kernels.
    #[arg(
        long,
        groups = ["solve_mode", "row_mode"],
        requires_all = ["live_constraint_prefix", "live_contact_publication"],
        conflicts_with_all = ["reference_hessian_seed", "reference_ray", "native_rollout", "live_convex_gjk"],
    )]
    standalone_rollout: bool,
    /// Compile a per-world binned warp reduction for the gradient norm, even during stage replay.
    #[arg(long, requires = "standalone_rollout")]
    warp_gradient: bool,
    /// Group finite scalar records by destination and reduce with the generated binned owners.
    #[arg(long, requires = "warp_gradient")]
    direct_scatter: bool,
    /// Index finite contributions inside the Hessian and force producers.
    #[arg(long, requires = "direct_scatter")]
    fused_scatter: bool,
    /// After deterministic replay, time nondeterministic FP32 reductions and strided constraint updates.
    #[arg(long = "compare-nondeterministic", visible_alias = "compare-atomic-scatter",
        requires_all = ["fused_scatter", "atomic_learner", "atomic_timing"])]
    compare_atomic_scatter: bool,
    /// Use CUDA warps to pack plane contacts, assemble connect rows, and allocate contact rows.
    #[arg(long, requires = "standalone_rollout")]
    warp_contact_pack: bool,
    /// Rebuild cooperative search with all six upper panels cached, even during stage replay.
    #[arg(long, requires = "standalone_rollout")]
    cache_search_panels: bool,
    /// Gather validated packed mass rows directly for the Modelica product step.
    #[arg(long, requires = "standalone_rollout", conflicts_with = "replay_cubin")]
    packed_mass_gather: bool,
    /// Initial per-world record budgets. Retry at full capacity if any producer overflows.
    #[arg(long, requires = "standalone_rollout", num_args = 3,
        value_names = ["HESSIAN", "DELTA", "TRANSPOSE"],
        value_parser = clap::value_parser!(u32).range(1..))]
    scatter_capacity: Vec<u32>,
    /// Fit scatter budgets in an extra untimed rollout, then verify and time with overflow checks.
    #[arg(long, requires_all = ["warp_gradient", "scatter_capacity", "rollout_samples"])]
    fit_scatter: bool,
    /// Time warmed rollouts, including any requested policy and PPO updates.
    #[arg(long, group = "atomic_timing", requires = "standalone_rollout", value_parser = clap::value_parser!(u32).range(1..))]
    rollout_samples: Option<u32>,
    /// Independent worlds per timed batch. Each policy decision advances four physics ticks.
    #[arg(long, default_value_t = DEFAULT_WORLDS as u32, requires = "rollout_samples", value_parser = clap::value_parser!(u32).range(1..=8192))]
    rollout_worlds: u32,
    /// Drive the resident plant with the generated velocity task and hosted actor.
    #[arg(long, requires = "standalone_rollout")]
    policy_build: Option<PathBuf>,
    /// Verify one 24-decision MJLab PPO update using a 4.1 model trace and a 4.1 or 4.2 capture.
    #[arg(long, num_args = 3, value_names = ["BUILD", "CAPTURE", "CUBLAS_LT"],
        requires_all = ["standalone_rollout", "trace"],
        conflicts_with_all = ["ppo_epochs", "rollout_samples", "estimate_time", "calibrate_gradient"])]
    mjlab_update: Vec<PathBuf>,
    /// Compile the policy, sampler and PPO with Newton. BUILD must be a fresh directory path.
    #[arg(long, num_args = 2, value_names = ["NVCC12", "CURAND_INCLUDE"], requires = "mjlab_update")]
    build_mjlab_policy: Vec<PathBuf>,
    /// Time this many complete MJLab updates after verifying the ordered replay.
    #[arg(long, groups = ["atomic_learner", "atomic_timing"], requires = "mjlab_update",
        conflicts_with = "mjlab_recorded_physics", value_parser = clap::value_parser!(u32).range(1..=1000))]
    mjlab_samples: Option<u32>,
    /// Consecutive live updates per sample with device RNG. Stay below 1,000 decisions.
    #[arg(long, requires = "mjlab_samples", value_parser = clap::value_parser!(u32).range(1..=41))]
    mjlab_updates: Option<u32>,
    /// Time independent worlds initialized from the captured pose, with live sampling.
    #[arg(long, requires = "mjlab_updates",
        value_parser = clap::value_parser!(u32).range(4..=8192))]
    mjlab_live_worlds: Option<u32>,
    /// Check same-width MJLab draws and shuffles. Deterministic captures also check ordered physics and PPO.
    #[arg(long, requires = "mjlab_updates")]
    mjlab_check_sampling: Option<PathBuf>,
    /// Diagnose the MJLab update with recorded tick states in place of native Newton.
    #[arg(long, requires = "mjlab_update")]
    mjlab_recorded_physics: bool,
    /// Policy decisions per episode. Choose 6 (24 physics ticks) or 24 (96 ticks).
    #[arg(long, default_value_t = 6, requires_all = ["policy_build", "rollout_samples"])]
    rollout_decisions: u32,
    /// Train the hosted linear policy for this many full-batch PPO epochs per rollout.
    #[arg(long, group = "atomic_learner", requires = "policy_build", value_parser = clap::value_parser!(u32).range(1..))]
    ppo_epochs: Option<u32>,
    /// Consecutive rollout and PPO updates per timed sample, carrying weights and Adam state.
    #[arg(long, default_value_t = 1, value_parser = clap::value_parser!(u32).range(1..))]
    training_updates: u32,
    /// Capture and time the stock Warp 4.1 graph in a separate reference process.
    #[arg(long, num_args = 2, value_names = ["PYTHON", "XML"], requires = "rollout_samples", conflicts_with = "trace")]
    compare_warp: Vec<PathBuf>,
    /// Compare the rigid direct-motor model with Warp's implicitfast integrator.
    #[arg(long, requires = "compare_warp")]
    compare_implicitfast: bool,
    /// Also time default nondeterministic Warp (NONE) as a separate throughput control.
    #[arg(long, requires_all = ["compare_warp", "ppo_epochs"])]
    compare_warp_default: bool,
    /// Also time stock Warp retaining contact and constraint order with ordinary atomics.
    #[arg(long, requires = "compare_warp_default")]
    compare_warp_ordered: bool,
    /// Check native GJK, EPA and convex contact manifolds against Warp.
    #[arg(long, requires = "check")]
    live_convex_gjk: bool,
    /// Set the Solve target's per-body local array budget when generating a convex cubin.
    #[arg(long, requires = "live_convex_gjk", conflicts_with = "replay_cubin", value_parser = clap::value_parser!(u32).range(1..))]
    convex_local_bytes: Option<u32>,
    /// Also probe box pairs absent from ordinary SONIC rollouts using stock Warp.
    #[arg(long, num_args = 2, value_names = ["PYTHON", "XML"], requires = "live_convex_gjk")]
    compare_convex_boxes: Vec<PathBuf>,
    /// Compile and append Modelica mesh self-contacts to the live collision graph.
    #[arg(
        long,
        requires = "live_contact_publication",
        conflicts_with = "convex_cubin"
    )]
    live_convex_contacts: bool,
    /// Reuse the narrowphase cubin from --live-convex-contacts or --live-convex-gjk.
    #[arg(long, requires = "live_contact_publication")]
    convex_cubin: Option<PathBuf>,
    /// Drive plane-capsule contact geometry from the live pose and broadphase queue.
    #[arg(long, requires = "live_contact_allocation")]
    live_collision_geometry: bool,
    /// Publish ordered contact geometry and material from the model on the GPU.
    #[arg(long, requires = "live_collision_geometry")]
    live_contact_publication: bool,
    /// Replay an existing cubin without recompiling the same Modelica sources.
    #[arg(long, requires = "check")]
    replay_cubin: Option<PathBuf>,
    /// Reuse the clock diagnostic build and layout. Ignored for cooperative search.
    #[arg(long, requires = "search")]
    replay_search_build: Option<PathBuf>,
    /// Read resident stage cubins from this previous build instead of recompiling them.
    #[arg(
        long,
        requires = "standalone_rollout",
        conflicts_with = "full_source_roots"
    )]
    replay_stages: Option<PathBuf>,
}

pub(super) fn run(root: &Path, args: &NewtonInitArgs) -> Result<()> {
    let start = Instant::now();
    let policy = mjlab_policy::training(
        &args.device.compiler,
        &args.mjlab_update,
        &args.build_mjlab_policy,
    )?;
    let resolved;
    let args = if args.mjlab_update.is_empty() {
        args
    } else {
        resolved = rollout_batch::mjlab_args(args)?;
        &resolved
    };
    rollout_batch::validate(args)?;
    if let Some(directory) = &args.row_counter {
        let library = directory.join("librumoca_counter.so");
        ensure!(
            library.is_file(),
            "missing --row-counter library {}",
            library.display()
        );
    }
    ensure!(
        !args.device.check
            || !args.trace.is_empty()
            || !args.compare_warp.is_empty()
            || !args.compare_convex_boxes.is_empty(),
        "--check requires --trace, --compare-warp or --compare-convex-boxes"
    );
    if args.live_convex_gjk {
        return convex_trace::verify(root, args);
    }
    let start = if policy.is_some() {
        start
    } else {
        Instant::now()
    };
    verify_newton(root, args, policy.as_ref(), start)
}

struct Build<'a> {
    cubin: PathBuf,
    lanes: Option<PathBuf>,
    contact_rows: Option<contact_trace::Artifacts>,
    collision: Option<collision_trace::Artifacts>,
    resident: solver::Kernels<'a>,
    hessian: Option<PathBuf>,
    search: SearchBuild,
}

fn prepare_newton<'a>(
    root: &Path,
    args: &'a NewtonInitArgs,
    output: &Path,
    policy: Option<&mjlab_policy::PolicyArgs>,
) -> Result<Build<'a>> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let mut builds = Builds::default();
    builds.prefetch_toolkit(&args.build, &args.device.nvcc);
    if let Some(nvcc) = args.build_mjlab_policy.first() {
        builds.prefetch_toolkit(&args.build, nvcc);
    }
    let learner =
        policy.map(|policy| mjlab_policy::schedule_agibot(&mut builds, root, policy, &fixture));
    let signals = builds.submit(|| rollout_batch::build_mjlab_signals(root, args, output));
    let collision = collision_trace::schedule(&mut builds, root, args, output);
    let resident = solver::Kernels::schedule(&mut builds, root, args, output);
    let contact_rows = contact_trace::schedule(&mut builds, root, args, output);
    let cubin = builds.submit(|| build_initial(root, args, output));
    let lanes = builds.submit(|| dynamics_trace::build_lanes(root, args, output));
    let hessian = args
        .resident_hessian
        .then(|| builds.submit(|| build_hessian(root, args, &output.join("hessian"))));
    let search = builds.submit(|| SearchBuild::prepare(root, args, output));
    builds.run(&args.build, args.device.full_source_roots);

    let cubin = cubin.finish()?;
    if let Some(finish) = learner {
        finish()?;
    }
    signals.finish()?;
    Ok(Build {
        cubin,
        lanes: lanes.finish()?,
        contact_rows: contact_rows.map(|finish| finish()).transpose()?,
        collision: collision.map(|finish| finish()).transpose()?,
        resident: resident()?,
        hessian: hessian.map(builds::Job::finish).transpose()?,
        search: search.finish()?,
    })
}

fn verify_newton(
    root: &Path,
    args: &NewtonInitArgs,
    policy: Option<&mjlab_policy::PolicyArgs>,
    start: Instant,
) -> Result<()> {
    let output = if let Some(cubin) = &args.replay_cubin {
        ensure!(
            cubin.is_file(),
            "CUDA replay artifact does not exist: {}",
            cubin.display()
        );
        fs::create_dir(&args.device.output)?;
        args.device.output.canonicalize()?
    } else {
        create_build(&args.device)?
    };
    let Build {
        cubin,
        lanes,
        contact_rows,
        collision,
        resident,
        hessian,
        search,
    } = prepare_newton(root, args, &output, policy)?;
    println!(
        "Newton CUDA build {:.3} s (excludes prebuilt inputs, reference and replay)",
        start.elapsed().as_secs_f64()
    );
    let reference = rollout_batch::reference(root, &output, args)?;
    for (index, trace) in args.trace.iter().chain(&reference).enumerate() {
        let path = output.join(format!("trace-{index}"));
        stage_trace(trace, &path, args).with_context(|| format!("read {}", trace.display()))?;
        if let Some(kernel) = &lanes {
            fs::copy(kernel, path.join("kinematics_lanes.cubin"))?;
        }
        resident.stage_fixture(
            trace,
            &path,
            args,
            contact_rows.as_ref(),
            collision.as_ref(),
        )?;
        println!("Verifying {}", trace.display());
        let replay = |extra: Option<&str>| -> Result<()> {
            let mut run = Command::new("cargo");
            run.current_dir(root).args([
                "run",
                "--locked",
                "--profile",
                "msl-fast",
                "-p",
                "rumoca-exec-cuda",
                "--example",
                "sonic_newton_init",
                "--",
            ]);
            append_replay_options(&mut run, args, extra)?;
            run.arg(&cubin).arg(&path);
            search.append(&mut run);
            if let Some(hessian) = &hessian {
                run.arg(hessian)
                    .arg(args.radix.as_ref().context("missing Hessian radix build")?)
                    .arg(
                        args.binned
                            .as_ref()
                            .context("missing Hessian binned build")?,
                    );
                let system_paths = env::var_os("LD_LIBRARY_PATH").unwrap_or_default();
                let paths = std::iter::once(args.device.cudart_dir.canonicalize()?)
                    .chain(env::split_paths(&system_paths));
                run.env("LD_LIBRARY_PATH", env::join_paths(paths)?);
            }
            resident.append(&mut run, args);
            checked(&mut run)
        };
        // Separate processes keep conditional graph node IDs unambiguous in Nsight.
        if args.fit_scatter {
            replay(Some("--calibrate-scatter"))?;
        }
        replay(None)?;
        if args.compare_atomic_scatter {
            replay(Some("--atomic-scatter"))?;
        }
        if let Some(samples) = args.rollout_samples {
            rollout_batch::report(&path, samples, args)?;
        }
    }
    Ok(())
}

fn append_replay_options(
    run: &mut Command,
    args: &NewtonInitArgs,
    extra: Option<&str>,
) -> Result<()> {
    // The static model trace must still agree with the capture width. Only the
    // live runner expands the starting pose and sizes its per-world buffers.
    let worlds = args.mjlab_live_worlds.unwrap_or(args.rollout_worlds);
    args.replay.append(run, worlds);
    run.args(extra);
    if !args.mjlab_update.is_empty() {
        run.arg("--mjlab-update").args(&args.mjlab_update);
    }
    for (flag, value) in [
        ("--mjlab-samples", args.mjlab_samples),
        ("--mjlab-updates", args.mjlab_updates),
        ("--mjlab-live-worlds", args.mjlab_live_worlds),
    ] {
        if let Some(value) = value {
            run.arg(flag).arg(value.to_string());
        }
    }
    if let Some(path) = &args.mjlab_check_sampling {
        run.arg("--mjlab-check-sampling").arg(path.canonicalize()?);
    }
    if args.mjlab_recorded_physics {
        run.arg("--mjlab-recorded-physics");
    }
    Ok(())
}

fn build_initial(root: &Path, args: &NewtonInitArgs, output: &Path) -> Result<PathBuf> {
    if let Some(cubin) = &args.replay_cubin {
        return Ok(cubin.canonicalize()?);
    }
    let mut flags = PRECISE_CUDA.to_vec();
    if args.packed_mass_gather {
        flags.push("-DRMC_PACKED_MASS_GATHER=1");
    }
    let source = "newton_init_resident.cu";
    generate_in(
        root,
        &args.device,
        output,
        if args.standalone_rollout || !args.reference_force_transpose.is_empty() {
            // The separate transpose and gradient scatter stages own these reductions.
            "Agibot089NewtonRows"
        } else {
            "Agibot089ResidentNewtonInit"
        },
        "newton_init_owners.cuh",
        &[source],
        None,
    )?;
    compile_kernel(&args.device, output, source, "newton_init.cubin", &flags)
}

fn build_hessian(root: &Path, args: &NewtonInitArgs, output: &Path) -> Result<PathBuf> {
    let device = Args {
        output: output.to_path_buf(),
        ..args.device.clone()
    };
    let candidate = build_scatter_producer(
        root,
        args,
        &device,
        "Agibot089LiveHessian",
        "newton_hessian",
    )?;
    if let (Some(seed), Some(groups)) =
        (&args.reference_hessian_seed, &args.reference_hessian_groups)
    {
        machine_code::compare_entry_layout(
            seed,
            "_update_gradient_init_h_sparse__locals__kernel_cbd11649_cuda_kernel_forward",
            &candidate,
            "sonic_newton_hessian_seed",
        )?;
        machine_code::compare_entry_layout(
            groups,
            "_JTDACJ_sparse__locals__kernel_7b18888a_cuda_kernel_forward",
            &candidate,
            "sonic_newton_hessian_groups",
        )?;
    }
    if let Some(reference) = &args.reference_hessian_update {
        machine_code::compare_entry_layout(
            reference,
            HESSIAN_UPDATE_ENTRY,
            &candidate,
            "sonic_newton_hessian_delta",
        )?;
    }
    Ok(candidate)
}

// Fused producers have a different descriptor from the Warp ABI. Never
// reuse their binary as an ordinary producer or take it from stage replay.
fn build_scatter_producer(
    root: &Path,
    args: &NewtonInitArgs,
    device: &Args,
    model: &str,
    source: &str,
) -> Result<PathBuf> {
    let kernel = format!("{source}_resident.cu");
    let mut headers = vec![kernel.as_str(), "warp_launch_abi.cuh"];
    let mut flags = PRECISE_CUDA.to_vec();
    let mut replay = args.replay_stages.as_deref();
    let artifact = if args.fused_scatter {
        replay = None;
        headers.push("newton_scatter_index.cuh");
        flags.push("-DRMC_FUSED_SCATTER=1");
        if args.compare_atomic_scatter {
            flags.push("-DRMC_ATOMIC_SCATTER_BENCHMARK=1");
        }
        format!("{source}_indexed.cubin")
    } else {
        format!("{source}.cubin")
    };
    build_resident(
        root,
        (device, replay),
        model,
        &format!("{source}_owners.cuh"),
        &headers,
        &artifact,
        &flags,
    )
}

pub(super) fn build_resident(
    root: &Path,
    (device, replay): (&Args, Option<&Path>),
    model: &str,
    bindings: &str,
    sources: &[&str],
    artifact: &str,
    floating_point: &[&str],
) -> Result<PathBuf> {
    if let Some(replay) = replay {
        let stage = device
            .output
            .file_name()
            .context("missing stage directory")?;
        let path = replay.join(stage).join(artifact);
        ensure!(path.is_file(), "missing generated stage {}", path.display());
        return Ok(path.canonicalize()?);
    }
    let output = generate_resident(root, device, model, bindings, sources, None)?;
    compile_kernel(device, &output, sources[0], artifact, floating_point)
}

fn compile_kernel(
    device: &Args,
    output: &Path,
    source: &str,
    artifact: &str,
    flags: &[&str],
) -> Result<PathBuf> {
    let generated = output.join("generated");
    let cubin = output.join(artifact);
    checked(
        nvcc(device, &generated, None)
            .args(flags)
            .arg("--cubin")
            .arg(generated.join(source))
            .arg("-o")
            .arg(&cubin),
    )?;
    Ok(cubin)
}

fn generate_resident(
    root: &Path,
    device: &Args,
    model: &str,
    bindings: &str,
    sources: &[&str],
    local_bytes: Option<u32>,
) -> Result<PathBuf> {
    let output = create_build(device)?;
    generate_in(root, device, &output, model, bindings, sources, local_bytes)?;
    Ok(output)
}

fn generate_in(
    root: &Path,
    device: &Args,
    output: &Path,
    model: &str,
    bindings: &str,
    sources: &[&str],
    local_bytes: Option<u32>,
) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let target = output.join("target");
    prepare_resident_target(
        root,
        &fixture,
        &target,
        CallPrecision::Binary32Wide,
        bindings,
        sources,
    )?;
    // These launches consume checked device owners. The fixture's generic
    // ODE event loop is outside the resident deployment.
    let manifest_path = target.join("target.toml");
    let mut manifest: toml::Table = fs::read_to_string(&manifest_path)?.parse()?;
    if let Some(bytes) = local_bytes {
        manifest.insert("cuda_local_arrays".into(), toml::Value::Boolean(true));
        manifest["specialization"]["local_budget_bytes"] = toml::Value::Integer(bytes.into());
    }
    manifest["files"]
        .as_array_mut()
        .context("resident CUDA target files")?
        .retain(|file| {
            file.get("template").and_then(toml::Value::as_str) != Some("model_ode.cu.jinja")
        });
    manifest.remove("completion_message");
    fs::write(manifest_path, toml::to_string(&manifest)?)?;
    compile_model(root, device, output, &fixture, model)
}

enum SearchBuild {
    Disabled,
    Cooperative,
    Clock(PathBuf, Vec<String>),
}

impl SearchBuild {
    fn prepare(root: &Path, args: &NewtonInitArgs, output: &Path) -> Result<Self> {
        if !args.search {
            return Ok(Self::Disabled);
        }
        if args.standalone_rollout || !args.reference_cooperative_search.is_empty() {
            return Ok(Self::Cooperative);
        }
        let (cubin, layout) = match args.replay_search_build.as_deref() {
            Some(path) => search_artifact(path)?,
            None => build_search(root, &args.device, &output.join("search"))?,
        };
        Ok(Self::Clock(cubin, layout))
    }

    fn append(&self, run: &mut Command) {
        match self {
            Self::Disabled => {}
            Self::Cooperative => {
                run.arg("--cooperative-search");
            }
            Self::Clock(cubin, layout) => {
                run.arg(cubin).args(layout);
            }
        }
    }
}

fn build_search(root: &Path, device: &Args, output: &Path) -> Result<(PathBuf, Vec<String>)> {
    let device = Args {
        output: output.to_path_buf(),
        ..device.clone()
    };
    let output = create_build(&device)?;
    let fixture = root.join("examples/benchmarks/agibot_speed");
    prepare_target(
        root,
        &fixture,
        &output.join("target"),
        &["newton_search_io.cu", "newton_search_layout.toml"],
        CallPrecision::Binary32Wide,
    )?;
    compile_model(root, &device, &output, &fixture, "Agibot089BlockedNewton")?;
    let generated = output.join("generated");
    checked(
        nvcc(&device, &generated, None)
            .args(["--fmad=false", "--ftz=false", "--cubin"])
            .arg(generated.join("newton_search_io.cu"))
            .arg("-o")
            .arg(output.join("newton_search.cubin")),
    )?;
    search_artifact(&output)
}

fn search_artifact(output: &Path) -> Result<(PathBuf, Vec<String>)> {
    let output = output.canonicalize()?;
    let cubin = output.join("newton_search.cubin");
    ensure!(
        cubin.is_file(),
        "missing search cubin at {}",
        cubin.display()
    );
    let layout: toml::Table =
        fs::read_to_string(output.join("generated/newton_search_layout.toml"))?.parse()?;
    let layout = super::policy_actor::layout_argument_values(
        &layout,
        &["y_stride", "p_stride", "workspace"],
    )?;
    Ok((cubin, layout))
}

#[derive(Clone, Copy)]
enum Format {
    Bool,
    F32,
    I32,
    WideI32,
    U64,
    F64,
    I64,
}

impl Format {
    fn numpy(self) -> (&'static str, usize) {
        match self {
            Self::Bool => ("|b1", 1),
            Self::F32 => ("<f4", 4),
            Self::I32 | Self::WideI32 => ("<i4", 4),
            Self::U64 => ("<u8", 8),
            Self::F64 => ("<f8", 8),
            Self::I64 => ("<i8", 8),
        }
    }
}

impl solver::Kernels<'_> {
    fn stage_fixture(
        &self,
        trace: &Path,
        target: &Path,
        args: &NewtonInitArgs,
        contacts: Option<&contact_trace::Artifacts>,
        collision: Option<&collision_trace::Artifacts>,
    ) -> Result<()> {
        if let Some(contacts) = contacts {
            contact_trace::stage(trace, target, contacts, !args.standalone_rollout)?;
        }
        if let Some(collision) = collision {
            let prefix = args
                .euler_build
                .as_deref()
                .context("collision replay needs the free prefix build")?;
            collision_trace::stage(
                trace,
                target,
                collision,
                prefix,
                args.live_contact_publication,
                !args.standalone_rollout,
            )?;
        }
        self.stage(target)?;
        stage_scatter_flags(target, args)
    }
}

fn stage_scatter_flags(target: &Path, args: &NewtonInitArgs) -> Result<()> {
    for (name, enabled) in [
        ("warp_gradient", args.warp_gradient),
        ("direct_scatter", args.direct_scatter),
        ("fused_scatter", args.fused_scatter),
        ("warp_contact_pack", args.warp_contact_pack),
        ("fit_scatter", args.fit_scatter),
    ] {
        let marker = target.join(name);
        if enabled {
            fs::write(marker, [])?;
        } else if marker.try_exists()? {
            fs::remove_file(marker)?;
        }
    }
    Ok(())
}

fn stage_trace(source: &Path, target: &Path, args: &NewtonInitArgs) -> Result<()> {
    let mut zip = ZipArchive::new(fs::File::open(source)?)?;
    rollout_batch::check_update_count(&mut zip, args.training_updates)?;
    if args.standalone_rollout || args.native_rollout {
        rollout_batch::check_horizon(&mut zip, args.rollout_decisions as usize)?;
    }
    fs::create_dir(target)?;
    if args.cooperative_search_throughput {
        fs::write(target.join("cooperative_search_throughput"), [])?;
    }

    use Format::*;
    for (name, format, shape) in [
        ("qacc_warmstart", F32, &[SAMPLES, DOFS][..]),
        ("nefc", WideI32, &[SAMPLES]),
        ("ne", I32, &[SAMPLES]),
        ("nf", I32, &[SAMPLES]),
    ] {
        write_field(&mut zip, target, name, format, shape)?;
    }
    if args.gradient {
        write_field(&mut zip, target, "deterministic", Bool, &[])?;
        ensure!(
            fs::read(target.join("deterministic.bin"))? == [1],
            "initial gradient replay requires deterministic Warp atomics"
        );
    }
    mass_topology::stage(&mut zip, target, args)?;
    if args.standalone_rollout || args.reference_line_search.is_some() {
        stage_line_search_settings(&mut zip, target)?;
    }
    if args.standalone_rollout {
        // Only model settings, state, controls, and end-to-end comparison values.
        fs::write(target.join("standalone_rollout"), [])?;
        if !args.scatter_capacity.is_empty() {
            let words: Vec<_> = args
                .scatter_capacity
                .iter()
                .flat_map(|v| v.to_le_bytes())
                .collect();
            fs::write(target.join("scatter_capacity.bin"), words)?;
        }
        rollout_batch::stage(&mut zip, target, args)?;
        fs::write(target.join("full_solver.bin"), [1])?;
        for (name, format, shape) in [
            ("iteration_limit", I64, &[][..]),
            ("post_line_hessian_slots", I64, &[]),
            ("post_line_hessian_support", I64, &[]),
            ("solver_niter", I32, &[SAMPLES]),
            ("qfrc_constraint", F32, &[SAMPLES, DOFS]),
            ("qacc", F32, &[SAMPLES, DOFS]),
        ] {
            write_field(&mut zip, target, name, format, shape)?;
        }
    } else {
        if args.native_rollout {
            fs::write(target.join("native_rollout"), [])?;
        }
        stage_solver_snapshots(&mut zip, target, args)?;
    }
    if let (Some(build), Some(inertia)) = (&args.euler_build, &args.euler_inertia) {
        let snapshots = !args.standalone_rollout;
        stage_euler_trace(&mut zip, target, build, inertia)?;
        if snapshots {
            write_field(&mut zip, target, "euler_damped_mass", F32, &[SAMPLES, 654])?;
        }
        if args.live_actuation {
            stage_actuation_trace(&mut zip, target, build, snapshots)?;
        }
        if args.live_dynamics {
            dynamics_trace::stage(&mut zip, target, build, snapshots)?;
        }
    }
    if !args.mjlab_update.is_empty() {
        rollout_batch::stage_mjlab_limits(target)?;
    }
    Ok(())
}

fn stage_solver_snapshots(
    zip: &mut ZipArchive<fs::File>,
    target: &Path,
    args: &NewtonInitArgs,
) -> Result<()> {
    use Format::*;
    for (name, format, shape) in [
        ("qacc_smooth", F32, &[SAMPLES, DOFS][..]),
        ("Ma_initial_vector", F32, &[SAMPLES, DOFS]),
        ("Ma_initial", F32, &[SAMPLES, DOFS]),
        ("M", F32, &[SAMPLES, 654]),
        ("J", F32, &[SAMPLES, 1, SPARSE]),
        ("J_colind", WideI32, &[SAMPLES, 1, SPARSE]),
        ("J_rowadr", I32, &[SAMPLES, ROWS]),
        ("J_rownnz", WideI32, &[SAMPLES, ROWS]),
        ("aref", F32, &[SAMPLES, ROWS]),
        ("Jaref_initial", F32, &[SAMPLES, ROWS]),
        ("D", F32, &[SAMPLES, ROWS]),
        ("frictionloss", F32, &[SAMPLES, ROWS]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    let force = zip.index_for_name("initial_force.npy").is_some();
    let state = zip.index_for_name("initial_state.npy").is_some();
    ensure!(
        force == state,
        "Newton snapshot should contain both initial row-force outputs or neither"
    );
    if force {
        write_field(zip, target, "initial_force", F32, &[SAMPLES, ROWS])?;
        write_field(zip, target, "initial_state", I32, &[SAMPLES, ROWS])?;
    }
    if args.gradient {
        ensure!(
            force,
            "gradient replay requires captured initial row forces"
        );
        stage_gradient_trace(zip, target)?;
    }
    if args.search {
        stage_search_trace(zip, target)?;
    }
    if args.reference_line_search.is_some() {
        write_field(zip, target, "initial_inertia_scale", F32, &[SAMPLES])?;
    }
    if args.reference_row_update.is_some() {
        write_field(zip, target, "type", I32, &[SAMPLES, ROWS])?;
    }
    if args.reference_gradient_update.is_some() {
        stage_gradient_update_trace(zip, target)?;
    }
    if args.reference_hessian_update.is_some() {
        stage_hessian_update_trace(zip, target)?;
    }
    if args.second_search {
        stage_second_search_trace(zip, target)?;
    }
    if !args.reference_convergence.is_empty() {
        stage_convergence_trace(zip, target)?;
    }
    if args.full_solve {
        stage_final_solve_trace(zip, target)?;
    }
    Ok(())
}

fn stage_euler_trace(
    zip: &mut ZipArchive<fs::File>,
    target: &Path,
    build: &Path,
    inertia: &Path,
) -> Result<()> {
    use Format::*;
    for (name, format, shape) in [
        ("euler_input_qpos", F32, &[SAMPLES, 68][..]),
        ("euler_input_qvel", F32, &[SAMPLES, DOFS]),
        ("euler_input_time", F32, &[SAMPLES]),
        ("euler_input_overflow", I32, &[SAMPLES]),
        ("euler_step_acceleration", F32, &[SAMPLES, DOFS]),
        ("euler_output_qpos", F32, &[SAMPLES, 68]),
        ("euler_output_qvel", F32, &[SAMPLES, DOFS]),
        ("euler_output_time", F32, &[SAMPLES]),
        ("euler_output_overflow", I32, &[SAMPLES]),
        ("euler_output_qacc_warmstart", F32, &[SAMPLES, DOFS]),
        ("euler_timestep", F32, &[1]),
        ("euler_warn_badqacc", Bool, &[]),
        ("dof_damping", F32, &[DOFS]),
        ("dof_dampingpoly", F32, &[DOFS, 2]),
        ("jnt_type", I32, &[44]),
        ("jnt_qposadr", I32, &[44]),
        ("jnt_dofadr", I32, &[44]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    if zip.file_names().any(|name| name == "implicitfast.npy") {
        write_field(zip, target, "implicitfast", Bool, &[])?;
    } else {
        // Older captures predate the implicitfast comparison and are always Euler.
        fs::write(target.join("implicitfast.bin"), [0])?;
    }
    fs::copy(build.join("euler.cubin"), target.join("euler.cubin"))?;
    fs::copy(inertia, target.join("inertia_abi.cubin"))?;
    Ok(())
}

fn stage_actuation_trace(
    zip: &mut ZipArchive<fs::File>,
    target: &Path,
    build: &Path,
    snapshots: bool,
) -> Result<()> {
    use Format::*;
    const MOTORS: usize = 31;
    const JOINTS: usize = 44;
    for (name, format, shape) in [
        ("ctrl", F32, &[SAMPLES, MOTORS][..]),
        ("qfrc_applied", F32, &[SAMPLES, DOFS]),
        ("jnt_actfrclimited", I32, &[JOINTS]),
        ("jnt_actgravcomp", I32, &[JOINTS]),
        ("jnt_actfrcrange", F32, &[JOINTS, 2]),
        ("dof_jntid", I32, &[DOFS]),
        ("actuator_ctrladr", I32, &[MOTORS]),
        ("actuator_trnid", I32, &[MOTORS, 2]),
        ("actuator_gainprm", F32, &[MOTORS, 10]),
        ("actuator_gear", F32, &[MOTORS, 6]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    if snapshots {
        for (name, format, shape) in [
            ("qfrc_bias", F32, &[SAMPLES, DOFS][..]),
            ("qfrc_passive", F32, &[SAMPLES, DOFS]),
            ("qfrc_gravcomp", F32, &[SAMPLES, DOFS]),
            ("qfrc_actuator", F32, &[SAMPLES, DOFS]),
            ("actuator_length", F32, &[SAMPLES, MOTORS]),
            ("actuator_velocity", F32, &[SAMPLES, MOTORS]),
            ("actuator_force", F32, &[SAMPLES, MOTORS]),
            ("actuator_moment", F32, &[SAMPLES, MOTORS]),
            ("moment_rownnz", I32, &[SAMPLES, MOTORS]),
            ("moment_rowadr", I32, &[SAMPLES, MOTORS]),
            ("moment_colind", I32, &[SAMPLES, MOTORS]),
        ] {
            write_field(zip, target, name, format, shape)?;
        }
    }
    fs::copy(
        build.join("actuation.cubin"),
        target.join("actuation.cubin"),
    )?;
    Ok(())
}

fn stage_final_solve_trace(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    for (name, format, shape) in [
        ("solver_niter", Format::I32, &[SAMPLES][..]),
        ("Ma", Format::F32, &[SAMPLES, DOFS]),
        ("force", Format::F32, &[SAMPLES, ROWS]),
        ("state", Format::I32, &[SAMPLES, ROWS]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    fs::write(target.join("full_solver.bin"), [1])?;
    Ok(())
}

fn stage_convergence_trace(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    use Format::*;
    for (name, format, shape) in [
        ("iteration_limit", I64, &[][..]),
        ("post_line_done", Bool, &[SAMPLES]),
        ("post_line_niter", I32, &[SAMPLES]),
        ("post_line_overflow", I32, &[SAMPLES]),
        ("qfrc_constraint", F32, &[SAMPLES, DOFS]),
        ("qacc", F32, &[SAMPLES, DOFS]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    Ok(())
}

fn stage_second_search_trace(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    for (name, shape) in [
        (
            "post_line_solved_hfactor",
            &[SAMPLES, GRADIENT_STORAGE, GRADIENT_STORAGE][..],
        ),
        ("post_line_solved_search", &[SAMPLES, DOFS]),
        ("post_line_solved_search_dot", &[SAMPLES]),
        ("post_line_solved_newton_decrement", &[SAMPLES]),
    ] {
        write_field(zip, target, name, Format::F32, shape)?;
    }
    if zip.index_for_name("cached_factor_count.npy").is_some() {
        stage_cached_factor_trace(zip, target)?;
    }
    Ok(())
}

fn stage_cached_factor_trace(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    write_field(zip, target, "cached_factor_count", Format::I64, &[])?;
    for (name, shape) in [
        (
            "cached_factor_factor",
            &[SAMPLES, GRADIENT_STORAGE, GRADIENT_STORAGE][..],
        ),
        ("cached_factor_grad", &[SAMPLES, GRADIENT_STORAGE]),
        ("cached_factor_search", &[SAMPLES, DOFS]),
        ("cached_factor_search_dot", &[SAMPLES]),
        ("cached_factor_newton_decrement", &[SAMPLES]),
    ] {
        write_field(zip, target, name, Format::F32, shape)?;
    }
    truncate_gradient(&target.join("cached_factor_grad.bin"))
}

fn stage_hessian_update_trace(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    use Format::*;
    for (name, format, shape) in [
        (
            "post_line_h",
            F32,
            &[SAMPLES, GRADIENT_STORAGE, GRADIENT_STORAGE][..],
        ),
        ("post_line_quad_changed_count", I32, &[SAMPLES]),
        ("post_line_hessian_slots", I64, &[]),
        ("post_line_hessian_support", I64, &[]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    Ok(())
}

fn stage_gradient_update_trace(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    use Format::*;
    for (name, format, shape) in [
        ("post_line_qfrc_constraint", F32, &[SAMPLES, DOFS][..]),
        ("post_line_grad", F32, &[SAMPLES, GRADIENT_STORAGE]),
        ("post_line_grad_dot", F32, &[SAMPLES]),
        ("post_line_grad_scale", F32, &[SAMPLES]),
        ("post_line_newton_decrement", F32, &[SAMPLES]),
        ("post_line_state_changed_count", I32, &[SAMPLES]),
        ("post_line_search_unchanged", Bool, &[SAMPLES]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    truncate_gradient(&target.join("post_line_grad.bin"))
}

fn stage_line_search_settings(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    for name in ["tolerance", "line_tolerance"] {
        write_field(zip, target, name, Format::F64, &[])?;
    }
    write_field(zip, target, "line_iteration_limit", Format::I64, &[])?;
    ensure!(
        fs::read(target.join("line_iteration_limit.bin"))? == 50_i64.to_le_bytes(),
        "expected a 50-iteration Newton line search archive"
    );
    Ok(())
}

fn stage_search_trace(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    const MATRIX: &[usize] = &[SAMPLES, GRADIENT_STORAGE, GRADIENT_STORAGE];
    for (name, shape) in [
        ("initial_h", MATRIX),
        ("initial_hfactor", MATRIX),
        ("initial_search", &[SAMPLES, DOFS][..]),
        ("initial_search_dot", &[SAMPLES]),
        ("initial_newton_decrement", &[SAMPLES]),
    ] {
        write_field(zip, target, name, Format::F32, shape)?;
    }
    Ok(())
}

fn stage_gradient_trace(zip: &mut ZipArchive<fs::File>, target: &Path) -> Result<()> {
    use Format::*;
    for (name, format, shape) in [
        ("jtdaj_adr", WideI32, &[SAMPLES, ROWS][..]),
        ("jtdaj_nrow", WideI32, &[SAMPLES, ROWS]),
        ("jtdaj_nblock", WideI32, &[SAMPLES]),
        ("dof_frictionadr", WideI32, &[SAMPLES, DOFS]),
        ("qfrc_smooth", F32, &[SAMPLES, DOFS]),
        ("initial_qfrc_constraint", F32, &[SAMPLES, DOFS]),
        ("initial_grad", F32, &[SAMPLES, GRADIENT_STORAGE]),
        ("initial_grad_dot", F32, &[SAMPLES]),
    ] {
        write_field(zip, target, name, format, shape)?;
    }
    // Warp stores this solver vector at the padded Cholesky width. Its
    // gradient publication covers only the live degrees of freedom.
    truncate_gradient(&target.join("initial_grad.bin"))
}

fn truncate_gradient(gradient: &Path) -> Result<()> {
    let payload = fs::read(gradient)?;
    let active = payload
        .chunks_exact(GRADIENT_STORAGE * size_of::<f32>())
        .flat_map(|row| row[..DOFS * size_of::<f32>()].iter().copied())
        .collect::<Vec<_>>();
    fs::write(gradient, active)?;
    Ok(())
}

fn write_field(
    zip: &mut ZipArchive<fs::File>,
    target: &Path,
    name: &str,
    format: Format,
    shape: &[usize],
) -> Result<()> {
    let payload = read_field(zip, name, format, shape)?;
    fs::write(target.join(format!("{name}.bin")), payload)?;
    Ok(())
}

fn read_field(
    zip: &mut ZipArchive<fs::File>,
    name: &str,
    format: Format,
    shape: &[usize],
) -> Result<Vec<u8>> {
    let mut entry = zip
        .by_name(&format!("{name}.npy"))
        .with_context(|| format!("missing field {name}"))?;
    let (descr, width) = format.numpy();
    let mut prefix = [0; 10];
    entry.read_exact(&mut prefix)?;
    ensure!(
        &prefix[..8] == b"\x93NUMPY\x01\x00",
        "unexpected NumPy format for {name}"
    );
    let header_size = usize::from(u16::from_le_bytes([prefix[8], prefix[9]]));
    let mut header = vec![0; header_size];
    entry.read_exact(&mut header)?;
    let tuple = shape
        .iter()
        .map(usize::to_string)
        .collect::<Vec<_>>()
        .join(", ");
    let comma = if shape.len() == 1 { "," } else { "" };
    let expected =
        format!("{{'descr': '{descr}', 'fortran_order': False, 'shape': ({tuple}{comma}), }}");
    ensure!(
        std::str::from_utf8(&header)?.trim() == expected,
        "unexpected shape or storage for {name}"
    );
    let mut payload = vec![0; shape.iter().product::<usize>() * width];
    entry.read_exact(&mut payload)?;
    ensure!(entry.read(&mut [0])? == 0, "extra data in {name}");
    if matches!(format, Format::WideI32) {
        payload = payload
            .as_chunks::<4>()
            .0
            .iter()
            .flat_map(|&word| i64::from(i32::from_le_bytes(word)).to_le_bytes())
            .collect();
    }
    Ok(payload)
}

#[cfg(test)]
mod tests;
