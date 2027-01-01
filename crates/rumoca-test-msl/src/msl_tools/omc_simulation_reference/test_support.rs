//! Shared fixtures for this module's tests.

use super::{Args, MslPaths, omc_services_package};
use std::path::Path;

/// The arguments of a one-worker run with a 30 s model budget.
pub(super) fn test_args() -> Args {
    Args {
        dry_run: false,
        batch_size: 1,
        force: false,
        workers: 1,
        omc_threads: 1,
        rumoca_sim_workers: None,
        rumoca_stage_workers: None,
        batch_timeout_seconds: 30,
        stop_time: 1.0,
        use_experiment_stop_time: false,
        max_models: 0,
        model_regex: None,
        balance_results_file: None,
        results_dir: None,
        target_models_file: None,
        library_root: None,
        trace_exclusions_file: None,
        reference_policy: Default::default(),
        rumoca_sim_ok_only: false,
        calibration_pass: false,
        stop_starting_after: None,
    }
}

/// Paths under `root` whose OMC session work directory cannot be created (it
/// lies under a regular file), so every session spawn fails before any `omc`
/// starts. The pinned `ModelicaServices` exists, so the pool's library loads
/// resolve.
pub(super) fn unspawnable_paths(root: &Path) -> MslPaths {
    let results_dir = root.join("results");
    let blocker = root.join("not-a-directory");
    std::fs::write(&blocker, "").expect("blocking file");
    let paths = MslPaths {
        repo_root: root.to_path_buf(),
        msl_dir: root.join("msl"),
        results_dir: results_dir.clone(),
        flat_dir: results_dir.join("omc_flat"),
        work_dir: results_dir.join("omc_work"),
        sim_work_dir: blocker.join("omc_sim_work"),
        omc_trace_dir: results_dir.join("sim_traces/omc"),
        rumoca_trace_dir: results_dir.join("sim_traces/rumoca"),
    };
    let services = omc_services_package(&paths);
    std::fs::create_dir_all(services.parent().expect("services dir")).expect("services dir");
    std::fs::write(&services, "package ModelicaServices end ModelicaServices;")
        .expect("services package");
    paths
}
