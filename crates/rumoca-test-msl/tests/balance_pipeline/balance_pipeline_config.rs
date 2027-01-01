//! Per-invocation configuration for the MSL parity harness.
//!
//! `cargo test` cannot forward custom CLI arguments to a libtest harness, so
//! `cargo xtask verify msl-parity` writes this configuration to a fixed path
//! (`<workspace>/target/msl/parity-config.json`) before invoking the gate, and
//! the harness reads it once here. This keeps the user-facing surface a set of
//! documented `xtask` flags while the on-disk file is purely a private
//! xtask->harness channel (the libtest equivalent of an argv).
//!
//! Every field is optional: an absent or empty file yields the documented
//! defaults (a full root-examples parity run), so a bare
//! `cargo test -p rumoca-test-msl ...` Just Works with no config present.

use super::*;
use std::sync::OnceLock;

#[cfg(test)]
mod budget_tests;

#[derive(Debug, Clone, Copy, Deserialize)]
#[serde(rename_all = "kebab-case")]
enum MslParityBudgetProfile {
    Ci,
}

impl MslParityBudgetProfile {
    fn wall_budgets(self) -> (f64, f64) {
        match self {
            Self::Ci => (20.0, 45.0),
        }
    }
}

/// The rumoca-test-msl crate directory of the checkout containing `start`, if
/// any: the runtime answer a prebuilt harness needs, since the compile-time
/// `CARGO_MANIFEST_DIR` of a Nix-built binary names a build sandbox that no
/// longer exists.
pub(crate) fn workspace_crate_from(start: &std::path::Path) -> Option<PathBuf> {
    start.ancestors().find_map(|dir| {
        let is_workspace_root = dir.join("Cargo.toml").is_file()
            && fs::read_to_string(dir.join("Cargo.toml"))
                .map(|s| s.contains("[workspace]"))
                .unwrap_or(false);
        let crate_dir = dir.join("crates/rumoca-test-msl");
        (is_workspace_root && crate_dir.join("Cargo.toml").is_file()).then_some(crate_dir)
    })
}

/// The `rumoca-test-msl` crate directory, resolved at RUNTIME.
///
/// Every path the harness reads or writes (the parity config, sim-target JSONs,
/// the `target/msl` cache/results, the quality baselines) hangs off this. A
/// normal `cargo test` build bakes the correct `CARGO_MANIFEST_DIR`, but a
/// PREBUILT binary (built once by Nix/crane and run in a different checkout)
/// bakes the build-sandbox path — gone, or read-only in the Nix store, at
/// runtime. So resolve it from the runtime workspace instead: walk up from the
/// CWD to the `[workspace]` root and take `crates/rumoca-test-msl`. This equals
/// the baked value for in-tree `cargo test` (whose CWD is the crate dir, one hop
/// under the workspace root) and is correct for the prebuilt binary (whose CWD
/// the xtask sets to the workspace root). Falls back to the compile-time manifest
/// dir if the CWD isn't inside a rumoca workspace.
pub(crate) fn msl_crate_manifest_dir() -> PathBuf {
    std::env::current_dir()
        .ok()
        .and_then(|cwd| workspace_crate_from(&cwd))
        .unwrap_or_else(|| PathBuf::from(env!("CARGO_MANIFEST_DIR")))
}

/// `target/msl` cache dir under the runtime workspace (relocatable).
pub(crate) fn msl_cache_dir() -> PathBuf {
    msl_cache_dir_from_manifest(&msl_crate_manifest_dir().to_string_lossy())
}

/// The runtime workspace root (relocatable).
pub(crate) fn msl_workspace_root() -> PathBuf {
    workspace_root_from_manifest_dir(&msl_crate_manifest_dir().to_string_lossy())
}

/// Fixed config path shared with `cargo xtask verify msl-parity`.
pub(crate) fn parity_config_path() -> PathBuf {
    msl_cache_dir().join("parity-config.json")
}

/// Deserialized MSL parity configuration. All fields optional; `None` selects
/// the harness default for that knob.
#[derive(Debug, Default, Clone, Deserialize)]
#[serde(default, deny_unknown_fields)]
pub(crate) struct MslParityConfig {
    /// Explicit measurement profile; full root cohorts select CI by default.
    budget_profile: Option<MslParityBudgetProfile>,
    /// Results directory for JSON, markdown, trace, and debug artifacts. Relative
    /// paths are resolved from the workspace root.
    pub results_dir: Option<PathBuf>,
    /// `"root-examples"` (default) or `"default-simulation-targets"`.
    pub target_scope: Option<String>,
    /// `"full"` (default), `"short"`, or `"long"`.
    pub sim_set: Option<String>,
    /// Short/long lexical subset size (default [`SIM_SET_LIMIT_DEFAULT`]).
    pub sim_set_limit: Option<usize>,
    /// Explicit simulation-targets file (absolute, or relative to the
    /// workspace / harness crate).
    pub sim_targets_file: Option<PathBuf>,
    /// Isolated set of OMC-installed packages for a library survey.
    pub library_root: Option<PathBuf>,
    /// The same packages with OMC's tool-specific ModelicaServices.
    pub omc_library_root: Option<PathBuf>,
    /// Include ModelicaTest sources in the discovered model set (the same as
    /// naming `ModelicaTest` in `include_libraries`).
    pub include_modelica_test: Option<bool>,
    /// Opt-in libraries placed beside the MSL sources (`ModelicaTest`,
    /// `Buildings`) to include in the discovered model set.
    pub include_libraries: Option<Vec<String>>,
    /// Require every selected simulation target to simulate successfully; used
    /// by the focused CI ModelicaTest gate in place of the baseline gate.
    pub require_selected_targets_success: Option<bool>,
    /// Substring (or exact, see `sim_match_exact`) model-name subset filter.
    pub sim_match: Option<Vec<String>>,
    /// Treat `sim_match` entries as exact model names rather than substrings.
    pub sim_match_exact: Option<bool>,
    /// Cap on the number of models after subset filtering.
    pub sim_limit: Option<usize>,
    /// Compile/balance stage worker count (default: host-derived).
    pub stage_parallelism: Option<usize>,
    /// Per-model compile/simulation worker resident-plus-swap ceiling in MB
    /// (default [`rumoca_worker::MODEL_WORKER_MEMORY_LIMIT_MB_DEFAULT`]).
    pub model_worker_memory_mb: Option<usize>,
    /// Simulation worker count (default: at most four, memory-capped).
    pub sim_parallelism: Option<usize>,
    /// Per-sim-worker address-space cap in MB (default: uncapped).
    pub sim_worker_memory_mb: Option<usize>,
    /// Total simulation memory budget in MB; caps the sim worker count.
    pub sim_total_memory_mb: Option<usize>,
    /// Resolved quality baseline JSON file. Relative paths are resolved from
    /// the workspace root.
    pub quality_baseline_file: Option<PathBuf>,
    /// The raw promoted baseline asset the per-model rule judges against (the
    /// baseline promotion judges against). Relative paths are resolved from
    /// the workspace root.
    pub promoted_baseline_file: Option<PathBuf>,
    /// Opt into the generated simulation-targets file when no explicit file or
    /// committed file applies.
    pub generated_sim_targets_file: Option<bool>,
    /// 1-based shard index for a sharded parity run (`--shard m/n` → `m`). The
    /// model set (already ordered slowest-first) is striped round-robin so this
    /// shard keeps every `shard_count`-th model starting at `shard_index - 1`.
    pub shard_index: Option<usize>,
    /// Total shard count for a sharded parity run (`--shard m/n` → `n`).
    pub shard_count: Option<usize>,
    /// A re-measurement's one raised stage budget (rule B, step 5): that
    /// stage's budget is multiplied by `factor`; every other stage keeps its
    /// own.
    pub(crate) raised_stage: Option<RaisedStage>,
    /// Time each model with subnormal values flushed to zero, as timing-only
    /// worker requests that write no trace: the speed gauge's control run
    /// (`verify msl-remeasure`). Its rows are timings, never results.
    pub(crate) flush_subnormals_timing_only: Option<bool>,
    /// Re-run a shard's comparator tail on its results after `verify
    /// msl-remeasure` patched them (`test_msl_refresh_shard_parity`).
    pub(crate) refresh_parity: Option<bool>,
    /// Fan-in directory holding each shard's `shard-*/msl_results.json`. When
    /// set, the merge-and-gate entry loads + concatenates those partials,
    /// recomputes the full-set aggregates, and runs the quality gate once on the
    /// merged results (the un-sharded gate's job). Kept OUT of the shard/subset
    /// predicate so the merged run enforces the real baseline ratchet.
    pub merge_shards_dir: Option<PathBuf>,
    /// Per-model solver wall budget in seconds. Clamped to at least
    /// [`rumoca_worker::MSL_SIM_TIMEOUT_SECS`]: a config may only *raise* the
    /// focused floor; full-cohort defaults use the CI measurement profile.
    pub sim_timeout_secs: Option<f64>,
    /// Per-model Solve-IR lowering wall budget in seconds. Raise-only, as above.
    pub ir_solve_timeout_secs: Option<f64>,
    /// Per-model Solve-IR serialized-size ceiling in MB. Defaults to
    /// [`rumoca_test_msl::resource_budget::SOLVE_IR_SIZE_LIMIT_MB_DEFAULT`] and
    /// is raise-only: a smaller value is clamped back to the default so a
    /// mis-written config can never tighten the gate below its baseline. See
    /// that module for the full acceptance contract.
    pub solve_ir_size_limit_mb: Option<u64>,
    /// Per-model *total* compile wall ceiling in seconds (summed across compile
    /// phases, unlike `model_attempt_timeout_secs`, which is per phase).
    /// Defaults to
    /// [`rumoca_test_msl::resource_budget::MODEL_COMPILE_WALL_LIMIT_SECS_DEFAULT`]
    /// and is raise-only.
    pub model_compile_wall_limit_secs: Option<f64>,
    /// Per-model, per-phase wall budget in seconds. Full cohorts default to the
    /// CI profile; focused runs retain the raise-only floor. Each model receives
    /// exactly one attempt.
    pub model_attempt_timeout_secs: Option<f64>,
    /// Build the OMC reference for every simulation target instead of only the
    /// models rumoca already simulates. Needed by the long-budget event-cohort
    /// lane, where the point is to compare models that are *not* yet `sim_ok`.
    pub all_omc_targets: Option<bool>,
    /// `false` leaves the OMC reference and the trace comparison to a later
    /// run over the merged results (the re-measure's focused runs; see
    /// `MslParityUnmeasuredReason::OmcReferenceDeferred`).
    pub omc_reference: Option<bool>,
    /// No OMC simulation starts after this time (Unix seconds); passed to the
    /// OMC tool as `--stop-starting-after`.
    pub omc_stop_starting_after: Option<u64>,
}

impl MslParityConfig {
    /// The opt-in libraries this run includes: `include_libraries`, plus
    /// `ModelicaTest` when `include_modelica_test` is set.
    pub(crate) fn included_libraries(&self) -> Vec<String> {
        let mut libraries = self.include_libraries.clone().unwrap_or_default();
        if self.include_modelica_test == Some(true)
            && !libraries.iter().any(|library| library == "ModelicaTest")
        {
            libraries.push("ModelicaTest".to_string());
        }
        libraries
    }

    fn from_json(raw: &str) -> Result<Self, String> {
        let config: Self = serde_json::from_str(raw).map_err(|error| error.to_string())?;
        config.validate_budget_options().map_err(str::to_owned)?;
        Ok(config)
    }

    pub(super) fn simulation_timeout_override(&self) -> Option<f64> {
        raise_only_timeout(self.sim_timeout_secs, SIM_TIMEOUT_SECS).or_else(|| {
            (self.budget_profile.is_some() || !self.is_partial_run()).then(|| self.wall_budgets().1)
        })
    }

    pub(super) fn target_scope(&self) -> MslTargetScope {
        match self.target_scope.as_deref() {
            None | Some("root-examples") => MslTargetScope::RootExamples,
            Some("default-simulation-targets") => MslTargetScope::DefaultSimulationTargets,
            Some(other) => panic!(
                "invalid target_scope '{other}' in MSL parity config (expected 'root-examples' or 'default-simulation-targets')"
            ),
        }
    }

    pub(super) fn sim_set_mode(&self) -> SimSetMode {
        match self.sim_set.as_deref() {
            None | Some("full") => SimSetMode::Full,
            Some("short") => SimSetMode::Short,
            Some("long") => SimSetMode::Long,
            Some(other) => panic!(
                "invalid sim_set '{other}' in MSL parity config (expected 'full', 'short', or 'long')"
            ),
        }
    }

    pub(super) fn shard(&self) -> Option<(usize, usize)> {
        match (self.shard_index, self.shard_count) {
            (Some(index), Some(count)) if count >= 1 && index >= 1 && index <= count => {
                Some((index, count))
            }
            _ => None,
        }
    }

    pub(super) fn is_partial_run(&self) -> bool {
        self.target_scope() != MslTargetScope::RootExamples
            || self.sim_targets_file.is_some()
            || self.library_root.is_some()
            || self.sim_match.as_ref().is_some_and(|patterns| !patterns.is_empty())
            || self.sim_limit.is_some()
            || self.sim_set_mode() != SimSetMode::Full
            // Shards are partial; merge_shards_dir is a full-cohort fan-in.
            || self.shard().is_some()
    }

    fn validate_budget_options(&self) -> Result<(), &'static str> {
        if self.budget_profile.is_some()
            && (self.sim_timeout_secs.is_some()
                || self.model_attempt_timeout_secs.is_some()
                || self.ir_solve_timeout_secs.is_some())
        {
            return Err("budget_profile conflicts with explicit timeout fields");
        }
        Ok(())
    }

    pub(super) fn wall_budgets(&self) -> (f64, f64) {
        let defaults = self
            .budget_profile
            .or_else(|| (!self.is_partial_run()).then_some(MslParityBudgetProfile::Ci))
            .map_or(
                (MODEL_ATTEMPT_TIMEOUT_SECS, SIM_TIMEOUT_SECS),
                MslParityBudgetProfile::wall_budgets,
            );
        (
            raise_only_timeout(self.model_attempt_timeout_secs, MODEL_ATTEMPT_TIMEOUT_SECS)
                .unwrap_or(defaults.0),
            raise_only_timeout(self.sim_timeout_secs, SIM_TIMEOUT_SECS).unwrap_or(defaults.1),
        )
    }
}

/// Clamp explicit diagnostic overrides to the existing focused harness floors.
fn raise_only_timeout(configured: Option<f64>, floor: f64) -> Option<f64> {
    configured
        .filter(|value| value.is_finite() && *value > 0.0)
        .map(|value| value.max(floor))
}

/// Load (once) the MSL parity configuration from [`parity_config_path`]. A
/// missing file is the common case (local `cargo test`) and yields defaults; a
/// present-but-invalid file is a hard error so a mis-written config never runs
/// the wrong gate silently.
pub(crate) fn parity_config() -> &'static MslParityConfig {
    static CONFIG: OnceLock<MslParityConfig> = OnceLock::new();
    CONFIG.get_or_init(|| {
        let path = parity_config_path();
        let Ok(raw) = fs::read_to_string(&path) else {
            return MslParityConfig::default();
        };
        if raw.trim().is_empty() {
            return MslParityConfig::default();
        }
        match MslParityConfig::from_json(&raw) {
            Ok(config) => {
                println!("MSL parity config loaded from {}", path.display());
                config
            }
            Err(err) => panic!("invalid MSL parity config '{}': {err}", path.display()),
        }
    })
}

pub(crate) fn msl_results_dir() -> PathBuf {
    let Some(path) = parity_config().results_dir.as_ref() else {
        return get_msl_cache_dir().join("results");
    };
    if path.as_os_str().is_empty() {
        return get_msl_cache_dir().join("results");
    }
    if path.is_absolute() {
        return path.clone();
    }
    msl_workspace_root().join(path)
}

pub(crate) fn promoted_baseline_file() -> Option<PathBuf> {
    let path = parity_config().promoted_baseline_file.as_ref()?;
    if path.as_os_str().is_empty() {
        return None;
    }
    if path.is_absolute() {
        return Some(path.clone());
    }
    Some(msl_workspace_root().join(path))
}

/// One stage whose watchdog budget a re-measurement raises; the factor is
/// refused at load unless it is in 1..=3.
#[derive(Debug, Clone, Copy, PartialEq, serde::Deserialize)]
#[serde(deny_unknown_fields, try_from = "RaisedStageWire")]
pub(crate) struct RaisedStage {
    pub(crate) phase: rumoca_worker::WorkerProgressPhase,
    /// At least 1 and at most 3: the stage's budget times the shard's speed.
    pub(crate) factor: f64,
}

#[derive(serde::Deserialize)]
#[serde(deny_unknown_fields)]
struct RaisedStageWire {
    phase: rumoca_worker::WorkerProgressPhase,
    factor: f64,
}

impl TryFrom<RaisedStageWire> for RaisedStage {
    type Error = String;

    fn try_from(wire: RaisedStageWire) -> Result<Self, Self::Error> {
        if !(1.0..=3.0).contains(&wire.factor) {
            return Err(format!(
                "raised_stage.factor {} is outside 1..=3",
                wire.factor
            ));
        }
        Ok(Self {
            phase: wire.phase,
            factor: wire.factor,
        })
    }
}

/// Whether this run is the speed gauge's subnormal-flushed timing control.
pub(crate) fn flush_subnormals_timing_only() -> bool {
    parity_config().flush_subnormals_timing_only == Some(true)
}

pub(crate) fn quality_baseline_file_override() -> Option<PathBuf> {
    let path = parity_config().quality_baseline_file.as_ref()?;
    if path.as_os_str().is_empty() {
        return None;
    }
    if path.is_absolute() {
        return Some(path.clone());
    }
    Some(msl_workspace_root().join(path))
}

/// Fan-in directory (`--merge-shards <dir>`) holding each shard's
/// `shard-*/msl_results.json`. Relative paths resolve from the workspace root
/// (like [`msl_results_dir`]) so the value is independent of the test process's
/// CWD — the CI passes a workspace-root-relative `target/msl/shards`, but libtest
/// runs with CWD set to the crate directory.
pub(crate) fn merge_shards_dir() -> Option<PathBuf> {
    let path = parity_config().merge_shards_dir.as_ref()?;
    if path.as_os_str().is_empty() {
        return None;
    }
    if path.is_absolute() {
        return Some(path.clone());
    }
    Some(msl_workspace_root().join(path))
}
