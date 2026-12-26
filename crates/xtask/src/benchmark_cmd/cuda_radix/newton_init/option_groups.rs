//! Groups of the Newton replay's options. Each group keeps its options'
//! names and rules on the command line; as a type of its own it gets a
//! parser of its own, which keeps the stack each generated parser needs small.

use std::path::PathBuf;

/// The pinned Warp cubins a replay is checked against.
#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(super) struct PinnedKernelArgs {
    /// Pinned Warp sparse Hessian seed cubin for the launch ABI audit.
    #[arg(long, requires_all = ["resident_hessian", "reference_hessian_groups"])]
    pub(super) reference_hessian_seed: Option<PathBuf>,
    /// Pinned Warp deterministic grouped Hessian cubin for the launch ABI audit.
    #[arg(long, requires_all = ["resident_hessian", "reference_hessian_seed"])]
    pub(super) reference_hessian_groups: Option<PathBuf>,
    /// Audit sparse Newton setup, including the two entries in the shared solver module.
    #[arg(long, value_names = ["DOF_CUBIN", "SOLVER_CUBIN", "GRADIENT_CUBIN"], num_args = 3,
          requires = "check", conflicts_with = "standalone_rollout")]
    pub(super) reference_setup: Vec<PathBuf>,
    /// Audit the initial sparse products against the pinned deterministic solver.
    #[arg(long, value_names = ["INERTIA_CUBIN", "JAREF_CUBIN", "INITIAL_ROWS_CUBIN"],
          num_args = 3, requires_all = ["reference_setup", "reference_row_update"],
          conflicts_with = "standalone_rollout")]
    pub(super) reference_initial_products: Vec<PathBuf>,
    /// Compare the live mass and Jacobian ray products against these pinned Warp cubins.
    #[arg(long, value_names = ["MASS_CUBIN", "JACOBIAN_CUBIN"], num_args = 2, requires = "resident_hessian")]
    pub(super) reference_ray: Vec<PathBuf>,
    /// Extend the resident graph through the first line search and check it against pinned Warp.
    #[arg(long, requires = "reference_ray")]
    pub(super) reference_line_search: Option<PathBuf>,
    /// Compare the row updates with the matching Warp kernel. Use the deterministic
    /// counter ABI with --row-counter and the ordinary atomic ABI otherwise.
    #[arg(long, group = "row_mode", requires = "reference_line_search")]
    pub(super) reference_row_update: Option<PathBuf>,
    /// Replay the retained and rebuilt gradients and audit the pinned Warp reset kernel.
    #[arg(long, requires = "reference_row_update")]
    pub(super) reference_gradient_update: Option<PathBuf>,
    /// Replay per-DOF gradients through the deterministic radix and binned reduction.
    #[arg(long, value_names = ["INITIAL_CUBIN", "STABLE_CUBIN"], num_args = 2, requires = "reference_gradient_update")]
    pub(super) reference_gradient_scatter: Vec<PathBuf>,
    /// Verify the deterministic constraint transpose with one block per world.
    #[arg(long, value_names = ["SEED_CUBIN", "BLOCK_CUBIN"], num_args = 2, requires = "reference_gradient_scatter")]
    pub(super) reference_force_transpose: Vec<PathBuf>,
    /// Replay the first incremental Hessian and audit the pinned deterministic Warp launch.
    #[arg(long, requires = "reference_gradient_update")]
    pub(super) reference_hessian_update: Option<PathBuf>,
    /// Compare live convergence and force recovery to the pinned Warp cubins.
    #[arg(long, value_names = ["DONE_CUBIN", "RECOVERY_CUBIN"], num_args = 2, requires = "second_search")]
    pub(super) reference_convergence: Vec<PathBuf>,
    /// Deploy the Modelica blocked Cholesky search with one CUDA warp per world.
    #[arg(long, value_names = ["INITIAL_CUBIN", "STABLE_CUBIN"], num_args = 2, requires_all = ["full_solve", "reference_force_transpose"])]
    pub(super) reference_cooperative_search: Vec<PathBuf>,
}

/// The stages a replay runs live on the device instead of from the trace.
#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(super) struct LiveStageArgs {
    /// Regenerate motor efforts, smooth force, and smooth acceleration on the device.
    #[arg(long, requires = "euler_build")]
    pub(super) live_actuation: bool,
    /// Regenerate the mass matrix, bias, and passive forces from the live pose.
    #[arg(long, requires = "live_actuation")]
    pub(super) live_dynamics: bool,
    /// Generate rigid contact row values from sparse Jacobians and captured contact records.
    #[arg(long, requires_all = ["live_dynamics", "resident_hessian"])]
    pub(super) live_contact_rows: bool,
    /// Generate contact coefficients and sparse columns from the resident motion axes.
    #[arg(long, requires = "live_contact_rows")]
    pub(super) live_contact_jacobian: bool,
    /// Allocate the ordered rigid contact rows and their sparse support on the GPU.
    #[arg(long, requires = "live_contact_jacobian")]
    pub(super) live_contact_allocation: bool,
    /// Assemble the loop, friction, and joint-limit constraints before contact packing.
    #[arg(long, requires = "live_contact_allocation")]
    pub(super) live_constraint_prefix: bool,
    /// Check native GJK, EPA and convex contact manifolds against Warp.
    #[arg(long, requires = "check")]
    pub(super) live_convex_gjk: bool,
    /// Set the Solve target's per-body local array budget when generating a convex cubin.
    #[arg(long, requires = "live_convex_gjk", conflicts_with = "replay_cubin", value_parser = clap::value_parser!(u32).range(1..))]
    pub(super) convex_local_bytes: Option<u32>,
    /// Compile and append Modelica mesh self-contacts to the live collision graph.
    #[arg(
        long,
        requires = "live_contact_publication",
        conflicts_with = "convex_cubin"
    )]
    pub(super) live_convex_contacts: bool,
    /// Reuse the narrowphase cubin from --live-convex-contacts or --live-convex-gjk.
    #[arg(long, requires = "live_contact_publication")]
    pub(super) convex_cubin: Option<PathBuf>,
    /// Drive plane-capsule contact geometry from the live pose and broadphase queue.
    #[arg(long, requires = "live_contact_allocation")]
    pub(super) live_collision_geometry: bool,
    /// Publish ordered contact geometry and material from the model on the GPU.
    #[arg(long, requires = "live_collision_geometry")]
    pub(super) live_contact_publication: bool,
}

/// The MJLab policy update replayed after the rollout.
#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(super) struct MjlabArgs {
    /// Verify one 24-decision MJLab PPO update using a 4.1 model trace and a 4.1 or 4.2 capture.
    #[arg(long, num_args = 3, value_names = ["BUILD", "CAPTURE", "CUBLAS_LT"],
        requires_all = ["standalone_rollout", "trace"],
        conflicts_with_all = ["ppo_epochs", "rollout_samples", "estimate_time", "calibrate_gradient"])]
    pub(super) mjlab_update: Vec<PathBuf>,
    /// Compile the policy, sampler and PPO with Newton. BUILD must be a fresh directory path.
    #[arg(long, num_args = 2, value_names = ["NVCC12", "CURAND_INCLUDE"], requires = "mjlab_update")]
    pub(super) build_mjlab_policy: Vec<PathBuf>,
    /// Time this many complete MJLab updates after verifying the ordered replay.
    #[arg(long, groups = ["atomic_learner", "atomic_timing"], requires = "mjlab_update",
        conflicts_with = "mjlab_recorded_physics", value_parser = clap::value_parser!(u32).range(1..=1000))]
    pub(super) mjlab_samples: Option<u32>,
    /// Consecutive live updates per sample with device RNG. Stay below 1,000 decisions.
    #[arg(long, requires = "mjlab_samples", value_parser = clap::value_parser!(u32).range(1..=41))]
    pub(super) mjlab_updates: Option<u32>,
    /// Time independent worlds initialized from the captured pose, with live sampling.
    #[arg(long, requires = "mjlab_updates",
        value_parser = clap::value_parser!(u32).range(4..=8192))]
    pub(super) mjlab_live_worlds: Option<u32>,
    /// Check same-width MJLab draws and shuffles. Deterministic captures also check ordered physics and PPO.
    #[arg(long, requires = "mjlab_updates")]
    pub(super) mjlab_check_sampling: Option<PathBuf>,
    /// Diagnose the MJLab update with recorded tick states in place of native Newton.
    #[arg(long, requires = "mjlab_update")]
    pub(super) mjlab_recorded_physics: bool,
}
