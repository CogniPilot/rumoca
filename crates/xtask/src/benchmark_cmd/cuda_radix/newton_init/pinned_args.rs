//! The pinned Warp kernels a Newton replay is checked against.

use std::path::PathBuf;

/// Options that name pinned Warp cubins. They are a group of their own, which
/// also keeps the argument parser generated for each group small.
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
