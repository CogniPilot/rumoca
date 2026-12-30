#![cfg(feature = "msl-full-test")]

//! Canonical MSL regression test harness.
//!
//! This integration test exposes a single MSL test entrypoint:
//! `test_msl_all` from `tests/msl_tests/balance_pipeline_core.rs`.
//!
//! Run with:
//! `cargo test --release --package rumoca-test-msl --features msl-full-test --test msl_tests balance_pipeline::balance_pipeline_core::test_msl_all -- --nocapture`
//!
//! # Per-model resource acceptance contract
//!
//! Every model attempt runs under six declared per-model ceilings. Each is
//! raise-only from the parity config (a config may buy a bigger budget for a
//! diagnostic lane; it cannot shrink the focused harness floors), and each overrun is loud, carries a typed
//! [`rumoca_worker::ModelFailureBucket`] with a named owner, and cannot hang:
//!
//! | ceiling | default | override | overrun bucket |
//! |---|---|---|---|
//! | per-phase compile wall | full: 20 s; focused: 10 s | `model_attempt_timeout_secs` | `Timeout` |
//! | simulation parent watchdog | full: 47 s; focused: 14 s | derived from solver budget + grace | `Timeout` |
//! | simulation/solver wall | full: 45 s; focused: 12 s | `sim_timeout_secs` | `Timeout` |
//! | worker resident+swap | 6 GiB | `model_worker_memory_mb` | `MemoryLimit` |
//! | total compile wall | 40 s | `model_compile_wall_limit_secs` | `ResourceBudget` |
//! | Solve-IR serialized size | 32 MB | `solve_ir_size_limit_mb` | `ResourceBudget` |
//!
//! A model is **accepted** when it fits all six. Nothing else about it is
//! judged here: shape, node kinds, op counts, and equation counts are all free.
//! `rumoca_test_msl::resource_budget` states the two `ResourceBudget` ceilings
//! in full, including why measurement stops at the ceiling rather than
//! discovering how far past it a model went.

use rumoca_compile::{
    compile::{
        CompiledSourceRoot, Dae, FailedPhase, PhaseResult, compile_phase_timing_stats,
        reset_compile_phase_timing_stats,
    },
    parsing::{LenientParseResult, parse_files_parallel_lenient},
};
use rumoca_core::{msl_cache_dir_from_manifest, workspace_root_from_manifest_dir};
use rumoca_phase_flatten::{flatten_phase_timing_stats, reset_flatten_phase_timing_stats};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::fs::{self, File};
use std::io::{self, Cursor, Read, Write};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::time::{Duration, Instant};
use walkdir::WalkDir;
use zip::read::ZipArchive;

fn check_release_mode() {
    #[cfg(debug_assertions)]
    {
        panic!(
            "\n\n\
            ╔══════════════════════════════════════════════════════════════════╗\n\
            ║  ERROR: MSL tests must be run in RELEASE mode!                   ║\n\
            ║                                                                  ║\n\
            ║  Debug mode is 10x+ slower and will take forever.                ║\n\
            ║                                                                  ║\n\
            ║  Please run with --release flag:                                 ║\n\
            ║  cargo test --release --package rumoca-test-msl --features   ║\n\
            ║  msl-full-test --test msl_tests                              ║\n\
            ║  balance_pipeline::balance_pipeline_core::test_msl_all       ║\n\
            ║  -- --nocapture                                              ║\n\
            ╚══════════════════════════════════════════════════════════════════╝\n\n"
        );
    }
}

const MSL_VERSION: &str = "v4.1.0";
const MSL_RELEASE_ZIP_URL: &str = "https://github.com/modelica/ModelicaStandardLibrary/releases/download/v4.1.0/ModelicaStandardLibrary_v4.1.0.zip";
const MSL_MODELICA_DIR_NAME: &str = "Modelica 4.1.0";

fn get_msl_cache_dir() -> PathBuf {
    // Relocatable (resolves from the runtime workspace) so a prebuilt Nix binary
    // finds target/msl in the real checkout, not the baked build sandbox.
    let cache_dir = balance_pipeline::msl_cache_dir();
    fs::create_dir_all(&cache_dir).expect("Failed to create MSL cache directory");
    cache_dir
}

fn get_msl_dir() -> PathBuf {
    get_msl_cache_dir().join(format!("ModelicaStandardLibrary-{}", &MSL_VERSION[1..]))
}

fn msl_cache_layout_valid(msl_dir: &Path) -> bool {
    msl_dir.join("Complex.mo").is_file()
        && msl_dir
            .join(MSL_MODELICA_DIR_NAME)
            .join("package.mo")
            .is_file()
}

fn msl_exists() -> bool {
    let msl_dir = get_msl_dir();
    msl_cache_layout_valid(&msl_dir)
}

fn reset_msl_cache_dir(msl_dir: &Path) -> io::Result<()> {
    if msl_dir.exists() {
        fs::remove_dir_all(msl_dir)?;
    }
    fs::create_dir_all(msl_dir)?;
    Ok(())
}

fn extract_msl_release_zip(data: &[u8], msl_dir: &Path) -> io::Result<()> {
    let cursor = Cursor::new(data);
    let mut archive = ZipArchive::new(cursor)
        .map_err(|error| io::Error::other(format!("Failed to open MSL zip: {error}")))?;

    for index in 0..archive.len() {
        let mut entry = archive
            .by_index(index)
            .map_err(|error| io::Error::other(format!("Failed to read MSL zip entry: {error}")))?;
        let relative_path = entry
            .enclosed_name()
            .ok_or_else(|| io::Error::other(format!("Invalid zip entry path: {}", entry.name())))?;
        let output_path = msl_dir.join(relative_path);

        if entry.is_dir() {
            fs::create_dir_all(&output_path)?;
            continue;
        }

        if let Some(parent) = output_path.parent() {
            fs::create_dir_all(parent)?;
        }

        let mut output = File::create(&output_path)?;
        io::copy(&mut entry, &mut output)?;
    }

    Ok(())
}

fn ensure_msl_downloaded() -> io::Result<PathBuf> {
    let msl_dir = get_msl_dir();

    if msl_exists() {
        println!("MSL {} already cached at {:?}", MSL_VERSION, msl_dir);
        return Ok(msl_dir);
    }

    println!("Downloading MSL {} from GitHub...", MSL_VERSION);

    let response = ureq::get(MSL_RELEASE_ZIP_URL)
        .call()
        .map_err(|e| io::Error::other(format!("Download failed: {}", e)))?;

    let len: usize = response
        .header("content-length")
        .and_then(|s| s.parse().ok())
        .unwrap_or(0);

    println!("Downloading {} bytes...", len);

    let mut data = Vec::with_capacity(len);
    response
        .into_reader()
        .read_to_end(&mut data)
        .map_err(|e| io::Error::other(format!("Read failed: {}", e)))?;

    println!(
        "Downloaded {} bytes, extracting official release zip...",
        data.len()
    );

    reset_msl_cache_dir(&msl_dir)?;
    extract_msl_release_zip(&data, &msl_dir)?;

    if !msl_cache_layout_valid(&msl_dir) {
        return Err(io::Error::other(format!(
            "Extracted MSL cache at '{}' is invalid: missing Complex.mo or {}",
            msl_dir.display(),
            msl_dir
                .join(MSL_MODELICA_DIR_NAME)
                .join("package.mo")
                .display()
        )));
    }

    println!("Extracted MSL to {:?}", msl_dir);
    Ok(msl_dir)
}

fn find_mo_files(msl_dir: &Path) -> Vec<PathBuf> {
    let has_modelica_versioned = msl_dir.join(MSL_MODELICA_DIR_NAME).is_dir();
    let has_modelica_services_versioned = msl_dir.join("ModelicaServices 4.1.0").is_dir();
    let has_modelica_reference_versioned = msl_dir.join("ModelicaReference 4.1.0").is_dir();
    let has_modelica_test_versioned = msl_dir.join("ModelicaTest 4.1.0").is_dir();
    let included = balance_pipeline::parity_config().included_libraries();

    WalkDir::new(msl_dir)
        .into_iter()
        .filter_map(|e| e.ok())
        .filter(|e| {
            let path = e.path();
            let path_str = path.to_string_lossy();
            let is_unversioned_alias = path
                .strip_prefix(msl_dir)
                .ok()
                .and_then(|relative| relative.components().next())
                .and_then(|component| component.as_os_str().to_str())
                .is_some_and(|top| {
                    (top == "Modelica" && has_modelica_versioned)
                        || (top == "ModelicaServices" && has_modelica_services_versioned)
                        || (top == "ModelicaReference" && has_modelica_reference_versioned)
                        || (top == "ModelicaTest" && has_modelica_test_versioned)
                });
            path.is_file()
                && path.extension().is_some_and(|ext| ext == "mo")
                && !path_str.contains("Obsolete")
                && !path_str.contains("ModelicaTestConversion")
                && path
                    .strip_prefix(msl_dir)
                    .is_ok_and(|relative| discovers_source(relative, &included))
                && !is_unversioned_alias
        })
        .map(|e| e.path().to_path_buf())
        .collect()
}

/// Libraries that may sit beside the MSL sources but join the discovered
/// model set only when a run names them (`--include-library`).
const OPT_IN_LIBRARIES: &[&str] = &["ModelicaTest", "Buildings"];

/// The opt-in library a top-level source directory holds (`Name` or the
/// versioned `Name x.y.z`), if any.
fn opt_in_library(top_package: &str) -> Option<&'static str> {
    OPT_IN_LIBRARIES.iter().copied().find(|library| {
        top_package == *library
            || top_package
                .strip_prefix(library)
                .is_some_and(|rest| rest.starts_with(' '))
    })
}

/// Whether the source at `relative` (to the MSL root) is discovered: every
/// file except one in an opt-in library the run does not include, or in an
/// included library's `Resources` tree, which holds tool inputs (FMU sources,
/// scripts, documentation) rather than library classes.
fn discovers_source(relative: &Path, included: &[String]) -> bool {
    let mut components = relative
        .components()
        .filter_map(|component| component.as_os_str().to_str());
    let Some(library) = components.next().and_then(opt_in_library) else {
        return true;
    };
    included.iter().any(|name| name == library)
        && !components.any(|component| component == "Resources")
}

#[test]
fn an_opt_in_library_is_discovered_only_when_included() {
    let discovers = |path: &str, included: &[&str]| {
        let included: Vec<String> = included.iter().map(|name| name.to_string()).collect();
        discovers_source(Path::new(path), &included)
    };
    for path in ["Buildings/package.mo", "Buildings 14.0.0/Fluid/package.mo"] {
        assert!(!discovers(path, &[]), "{path}");
        assert!(discovers(path, &["Buildings"]), "{path}");
        assert!(!discovers(path, &["ModelicaTest"]), "{path}");
    }
    for path in ["ModelicaTest/package.mo", "ModelicaTest 4.1.0/Math.mo"] {
        assert!(!discovers(path, &["Buildings"]), "{path}");
        assert!(discovers(path, &["ModelicaTest"]), "{path}");
    }
    for path in [
        "Modelica 4.1.0/package.mo",
        "ModelicaServices 4.1.0/package.mo",
        "Complex.mo",
        "BuildingsExtra/package.mo",
    ] {
        assert!(discovers(path, &[]), "{path}");
    }
}

#[test]
fn an_included_library_resources_tree_is_not_source() {
    let buildings = ["Buildings".to_string()];
    for path in [
        "Buildings/Resources/src/ThermalZones/EnergyPlus_9_6_0/FMUs/RoomModel.mo",
        "Buildings/Resources/Scripts/travis/SpawnTest.mo",
    ] {
        assert!(!discovers_source(Path::new(path), &buildings), "{path}");
    }
    assert!(discovers_source(
        Path::new("Buildings/Fluid/Movers/package.mo"),
        &buildings
    ));
    // The MSL's own tree is discovered exactly as before.
    assert!(discovers_source(
        Path::new("Modelica 4.1.0/Resources/Images/Media/UsersGuide/Demo.mo"),
        &buildings
    ));
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct InitializationBalanceCheck {
    deficit_before: i64,
    initial_equation_scalars: i64,
    initial_algorithm_scalars: i64,
    closure_used: i64,
    deficit_after: i64,
}

impl InitializationBalanceCheck {
    fn is_balanced(self) -> bool {
        self.deficit_after == 0
    }
}

fn initialization_balance_check(
    dae: &Dae,
    scalar_unknowns: i64,
    scalar_equations: i64,
) -> InitializationBalanceCheck {
    let deficit_before = (scalar_unknowns - scalar_equations).max(0);
    let initial_equation_scalars = dae.inspect(|view| {
        let residual_rows = view.initialization_equation_count() as i64;
        let structured_rows = (0..view.initialization_family_count())
            .map(|index| {
                view.initialization_family(index)
                    .expect("dense checked initialization family resolves")
                    .scalar_rows() as i64
            })
            .sum::<i64>();
        residual_rows + structured_rows
    });
    let initial_algorithm_scalars = 0;
    let initial_available = initial_equation_scalars + initial_algorithm_scalars;
    let closure_used = initial_available.min(deficit_before);
    InitializationBalanceCheck {
        deficit_before,
        initial_equation_scalars,
        initial_algorithm_scalars,
        closure_used,
        deficit_after: deficit_before - closure_used,
    }
}

fn categorize_flatten_error(error: &str) -> &'static str {
    if error.contains("undefined variable") || error.contains("Undefined variable") {
        "UndefinedVariable"
    } else if error.contains("incompatible connector") {
        "IncompatibleConnectors"
    } else if error.contains("flow variable not found") {
        "MissingFlowVariable"
    } else if error.contains("unsupported equation") {
        "UnsupportedEquation"
    } else if error.contains("internal") {
        "InternalError"
    } else {
        "Other"
    }
}

fn truncate_error(error: &str, max_len: usize) -> String {
    if error.len() > max_len {
        format!("{}...", &error[..max_len])
    } else {
        error.to_string()
    }
}

fn extract_undefined_var(error: &str) -> Option<String> {
    let patterns = ["undefined variable: ", "Undefined variable: "];
    for pat in patterns {
        if let Some(start) = error.find(pat) {
            let rest = &error[start + pat.len()..];
            let end = rest
                .find(|c: char| c.is_whitespace() || c == '\n')
                .unwrap_or(rest.len());
            return Some(rest[..end].to_string());
        }
    }
    None
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct MslModelResult {
    model_name: String,
    /// Filled at fan-in, including for classes that have no OMC run.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    compile_shard: Option<u32>,
    phase_reached: String,
    error: Option<String>,
    error_code: Option<String>,
    num_states: Option<usize>,
    num_algebraics: Option<usize>,
    num_f_x: Option<usize>,
    balance: Option<i64>,
    is_balanced: Option<bool>,
    is_partial: Option<bool>,
    #[serde(default)]
    class_type: Option<String>,
    #[serde(default)]
    scalar_equations: Option<usize>,
    #[serde(default)]
    scalar_unknowns: Option<usize>,
    #[serde(default)]
    initial_equation_scalars: Option<usize>,
    #[serde(default)]
    initial_algorithm_scalars: Option<usize>,
    #[serde(default)]
    initial_balance_deficit_before: Option<i64>,
    #[serde(default)]
    initial_closure_used: Option<usize>,
    #[serde(default)]
    initial_balance_deficit_after: Option<i64>,
    #[serde(default)]
    initial_balance_ok: Option<bool>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    compile_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    instantiate_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    typecheck_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    flatten_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    dae_seconds: Option<f64>,
    /// Whether the compile started from the worker's prepared resolution plan.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    strict_plan_warm: Option<bool>,
    /// The compiling worker's one-time source-root load and plan cost.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    worker_prepare_seconds: Option<f64>,
    /// Why the compiling worker could not build its resolution plan.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    strict_plan_error: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    compile_perf_profile_file: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ir_ast_file: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ir_flat_file: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_status: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_error: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_error_code: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_error_span: Option<rumoca_core::Span>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ic_status: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ic_error: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ic_error_span: Option<rumoca_core::Span>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ic_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_build_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ir_solve_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ir_solve_structural_dae_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ir_solve_lower_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    tensor_family_bodies: Option<usize>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    tensor_preserved_family_bodies: Option<usize>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    tensor_scalarized_family_rows: Option<usize>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    tensor_preservation_percent: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    tensor_preservation_error: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_backend_build_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_run_seconds: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_wall_seconds: Option<f64>,
    /// The simulation's solver, tolerances, output points, steps, and events.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_settings: Option<rumoca_worker::WorkerSimSettings>,
    /// Failed single-program shared-value proofs while simulating.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    shared_value_proof_failures: Option<u64>,
    /// Relation settles kept on a coordinate surface (ME-EVENT-008).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    relation_surface_settles: Option<u64>,
    /// Compile requests the execution backend declined.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    native_declines: Vec<rumoca_sim::SimNativeDecline>,
    /// The start solves repeated because a discrete value had moved, and which
    /// values had; absent when the start was solved once.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    repeated_start_solves: Option<rumoca_sim::RepeatedStartSolves>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_trace_file: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_perf_profile_file: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    sim_trace_error: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ir_dae_file: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ir_solve_file: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ir_solve_error: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    ir_solve_error_code: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    timeout_phase: Option<rumoca_worker::WorkerProgressPhase>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    timeout_seconds: Option<f64>,
    /// Component breakdown for an unbalanced (ED001) ToDae failure. Present
    /// only for balance failures; this is what makes the balance cohort
    /// distinguishable from every other ToDae failure.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    balance_detail: Option<Box<rumoca_compile::analysis::BalanceDetail>>,
    /// Machine-readable failure classification. Additive and optional: a result
    /// recorded before these fields existed, or a successful attempt, simply
    /// omits them, so historical `msl_results.json` baselines still parse.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    failure_phase: Option<rumoca_worker::WorkerProgressPhase>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    failure_bucket: Option<rumoca_worker::ModelFailureBucket>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    owner_category: Option<rumoca_worker::ModelFailureOwner>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    failure_error_code: Option<String>,
    /// The reducers the model's state selections ran, one line each, as the
    /// worker recorded them (`rumoca_worker::WorkerModelResult::selection_trace`).
    /// Absent when no reducer ran or the worker sent no row.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    selection_trace: Vec<String>,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
struct MslSchedulerTimings {
    #[serde(default)]
    selected_model_count: usize,
    #[serde(default)]
    requested_worker_threads: usize,
    #[serde(default)]
    effective_worker_threads: usize,
    #[serde(default)]
    worker_count: usize,
    #[serde(default)]
    pinned_worker_count: usize,
    #[serde(default)]
    cpu_token_capacity: usize,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    compile_memory_token_capacity_mb: Option<usize>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    compile_memory_model_cost_mb: Option<usize>,
    #[serde(default)]
    models_started: usize,
    #[serde(default)]
    max_active_workers: usize,
    #[serde(default)]
    cpu_token_wait_seconds: f64,
    #[serde(default)]
    compile_memory_token_wait_seconds: f64,
    #[serde(default)]
    active_model_wall_seconds: f64,
    #[serde(default)]
    worker_slot_wall_seconds: f64,
    #[serde(default)]
    worker_slot_idle_seconds: f64,
}

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
struct MslPhaseTimings {
    parse_seconds: f64,
    session_build_seconds: f64,
    frontend_compile_seconds: f64,
    compile_seconds: f64,
    #[serde(default)]
    compile_batch_size: usize,
    #[serde(default)]
    compile_chunk_count: usize,
    #[serde(default)]
    worker_threads: usize,
    #[serde(default)]
    scheduler: MslSchedulerTimings,
    #[serde(default)]
    compile_instantiate_seconds: f64,
    #[serde(default)]
    compile_typecheck_seconds: f64,
    #[serde(default)]
    compile_flatten_seconds: f64,
    #[serde(default)]
    compile_todae_seconds: f64,
    #[serde(default)]
    compile_instantiate_calls: u64,
    #[serde(default)]
    compile_typecheck_calls: u64,
    #[serde(default)]
    compile_flatten_calls: u64,
    #[serde(default)]
    compile_todae_calls: u64,
    #[serde(default)]
    flatten_connections_seconds: f64,
    #[serde(default)]
    flatten_connections_calls: u64,
    #[serde(default)]
    flatten_eval_fallback_seconds: f64,
    #[serde(default)]
    flatten_eval_fallback_calls: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    process_peak_rss_mb: Option<usize>,
    /// The runner's CPU model (see `rumoca_test_msl::host_profile`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    runner_cpu: Option<String>,
    /// What the runner charges for a subnormal multiply over a normal one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    subnormal_multiply_ratio: Option<f64>,
    render_and_write_seconds: f64,
    summarize_seconds: f64,
    core_pipeline_seconds: f64,
    /// The unix seconds the core pipeline started and finished: rumoca's
    /// timing window, set beside OMC's in the report (rule B's residual risk:
    /// the two windows are not the same minutes).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    window: Option<TimingWindow>,
}

/// A process phase's wall-clock window, in unix seconds.
#[derive(Debug, Clone, Copy, Default, PartialEq, Serialize, Deserialize)]
struct TimingWindow {
    started_unix_seconds: f64,
    finished_unix_seconds: f64,
}

impl TimingWindow {
    /// The window that ends now and lasted `seconds`.
    fn ending_now(seconds: f64) -> Option<Self> {
        let now = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .ok()?
            .as_secs_f64();
        Some(Self {
            started_unix_seconds: now - seconds,
            finished_unix_seconds: now,
        })
    }
}

#[test]
fn msl_cache_layout_valid_requires_complex_and_modelica_package() {
    let temp = tempfile::tempdir().expect("tempdir");
    let cache_root = temp.path().join("ModelicaStandardLibrary-4.1.0");
    fs::create_dir_all(&cache_root).expect("cache root");

    assert!(
        !msl_cache_layout_valid(&cache_root),
        "empty cache root must be rejected"
    );

    fs::write(
        cache_root.join("Complex.mo"),
        "within; encapsulated package Complex end Complex;",
    )
    .expect("complex package");
    assert!(
        !msl_cache_layout_valid(&cache_root),
        "Complex.mo alone must not mark the cache valid"
    );

    let modelica_dir = cache_root.join(MSL_MODELICA_DIR_NAME);
    fs::create_dir_all(&modelica_dir).expect("Modelica dir");
    fs::write(
        modelica_dir.join("package.mo"),
        "within; package Modelica end Modelica;",
    )
    .expect("Modelica package");

    assert!(
        msl_cache_layout_valid(&cache_root),
        "cache root with Complex.mo and Modelica package must be accepted"
    );
}

/// The machine-readable classification fields are optional in the record
/// shape: successful models carry none of them, so their absence must parse
/// as `None` rather than growing null columns or failing decode.
#[test]
fn model_results_without_classification_fields_parse_as_none() {
    let record = serde_json::json!({
        "model_name": "Modelica.A",
        "phase_reached": "ToDae",
        "error": "M failed in ToDae: unbalanced model",
        "error_code": "ED001",
        "num_states": null,
        "num_algebraics": null,
        "num_f_x": null,
        "balance": -2,
        "is_balanced": false,
        "is_partial": null,
    });
    let parsed: MslModelResult =
        serde_json::from_value(record).expect("record without classification fields parses");
    assert_eq!(parsed.failure_bucket, None);
    assert_eq!(parsed.owner_category, None);
    assert_eq!(parsed.failure_phase, None);
    assert_eq!(parsed.failure_error_code, None);
    // And a record without them serializes without them, so the schema does not
    // grow null columns for successful models.
    let re_encoded = serde_json::to_value(&parsed).expect("re-encodes");
    assert!(re_encoded.get("failure_bucket").is_none());
    assert!(re_encoded.get("owner_category").is_none());
}

/// The classification must survive a JSON round trip by *name*, because the
/// names are what triage tooling and archived sweeps group on.
#[test]
fn classification_fields_round_trip_by_name() {
    let mut worker_row = rumoca_worker::WorkerModelResult::phase_failure(
        "Modelica.A".to_string(),
        "Success",
        "",
        None,
    );
    worker_row.error = None;
    worker_row.set_failure_classification(
        rumoca_worker::ModelFailureClassification::new(
            rumoca_worker::WorkerProgressPhase::Sim,
            rumoca_worker::ModelFailureBucket::RuntimeManifoldProjection,
        ),
        Some("EX002".to_string()),
    );
    let encoded = serde_json::to_value(&worker_row).expect("worker row encodes");
    assert_eq!(encoded["failure_bucket"], "RuntimeManifoldProjection");
    assert_eq!(encoded["owner_category"], "Runtime");
    assert_eq!(encoded["failure_phase"], "Sim");
    assert_eq!(encoded["failure_error_code"], "EX002");

    let parsed: MslModelResult = serde_json::from_value(encoded).expect("harness record parses");
    assert_eq!(
        parsed.failure_bucket,
        Some(rumoca_worker::ModelFailureBucket::RuntimeManifoldProjection)
    );
    assert_eq!(
        parsed.owner_category,
        Some(rumoca_worker::ModelFailureOwner::Runtime)
    );
    let re_encoded = serde_json::to_value(&parsed).expect("harness record re-encodes");
    assert_eq!(re_encoded["failure_bucket"], "RuntimeManifoldProjection");
}

/// A bucket name the harness does not know must fail loudly rather than being
/// silently dropped: a producer/consumer skew has to be visible.
#[test]
fn an_unknown_classification_name_is_rejected_by_the_result_schema() {
    let record = serde_json::json!({
        "model_name": "Modelica.A",
        "phase_reached": "Success",
        "error": null,
        "error_code": null,
        "num_states": null,
        "num_algebraics": null,
        "num_f_x": null,
        "balance": null,
        "is_balanced": null,
        "is_partial": null,
        "failure_bucket": "SomethingFromTheFuture",
    });
    let error = serde_json::from_value::<MslModelResult>(record)
        .expect_err("an unknown bucket name must not parse");
    assert!(
        error.to_string().contains("unknown variant"),
        "unexpected error: {error}"
    );
}

mod balance_pipeline;
