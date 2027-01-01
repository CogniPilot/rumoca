mod corpus_pin;
mod embedded;
mod fuzz;
mod gate;
#[cfg(test)]
mod gate_tests;
mod kani;
mod library_survey;
mod msl_cargo_setup_timing;
mod msl_hotspots;
mod msl_local_run;
mod msl_quality_baseline;
mod msl_remeasure;
mod msl_results_cleanup;
mod parity_budgets;
mod parity_comparator;
mod parity_sweep;
#[cfg(test)]
mod parity_sweep_tests;
mod rf_reference;
mod robot_import;
mod template_runtime_groups;
#[cfg(test)]
mod template_runtime_tests;
#[cfg(test)]
pub(crate) mod tests;

use crate::benchmark_cmd as bench;
use crate::{
    lsp_benchmark_cmd, modelica_dependency_cache, run_status, test_cmd, vscode_cmd, wasm_smoke,
};
use anyhow::{Context, Result, ensure};
use clap::{Args, Subcommand, ValueEnum};
pub(crate) use gate::extract_snapshot;
use serde::Serialize;
use std::ffi::OsStr;
use std::fs;
use std::io::{Cursor, Read};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::mpsc::{self, RecvTimeoutError};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};
use template_runtime_groups::TEMPLATE_RUNTIME_GROUPS;

use corpus_pin::VerifyCorpusPinArgs;
use embedded::VerifyEmbeddedArgs;
use fuzz::VerifyFuzzArgs;
use msl_cargo_setup_timing::{
    MslCargoSetupStepMetadata, MslCargoSetupTimingStep, run_msl_cargo_setup_step,
    run_msl_cargo_setup_step_with, write_msl_cargo_setup_timing_report,
};
use msl_hotspots::run_msl_hotspot_flamegraphs;
#[cfg(test)]
use msl_hotspots::{
    MslHotspotModelResult, MslHotspotSummary, hottest_compile_model, hottest_sim_model,
};
use msl_local_run::{
    MSL_BUILD_PROFILE, MslTestBinaries, msl_test_binary_command, optimized_msl_artifact_build,
    run_optimized_msl_artifact_build,
};
use msl_quality_baseline::resolve_msl_quality_baseline;
use msl_results_cleanup::clean_msl_results_dir;
use parity_comparator::check_comparator_evidence;

pub(crate) const MSL_VERSION: &str = "4.1.0";
const MSL_FULL_TEST_FEATURE: &str = "msl-full-test";
const MSL_RELEASE_ZIP_URL: &str = "https://github.com/modelica/ModelicaStandardLibrary/releases/download/v4.1.0/ModelicaStandardLibrary_v4.1.0.zip";
const MSL_MODELICA_DIR_NAME: &str = "Modelica 4.1.0";
const MSL_MODELICA_SERVICES_DIR_NAME: &str = "ModelicaServices 4.1.0";

#[derive(Debug, Args, Clone)]
pub(crate) struct VerifyArgs {
    #[command(subcommand)]
    pub(crate) command: VerifyCommand,
}

#[derive(Debug, Args, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) struct VerifyEditorRuntimeArgs {
    /// On Ubuntu/Debian Linux hosts, install missing headless VS Code smoke prerequisites (`xvfb`, `xauth`) before running
    #[arg(long)]
    pub(crate) install_prereqs: bool,
    /// Fail (instead of skipping) when an editor runtime smoke prerequisite is missing; used by CI to enforce real runtime coverage
    #[arg(long)]
    pub(crate) require_runtimes: bool,
}

#[derive(Debug, Args, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) struct VerifySuiteArgs {
    /// Stop at the first failing step instead of running every step and
    /// reporting an aggregate pass/fail summary at the end
    #[arg(long)]
    pub(crate) early_exit: bool,
}

#[derive(Debug, Args, Clone, PartialEq, Eq, Default)]
pub(crate) struct VerifyKaniArgs {
    /// Prove only deterministic manifest stripe `m` of `n` (`--shard m/n`,
    /// 1-based). CI runs every stripe as a required matrix job.
    #[arg(long, value_name = "M/N")]
    shard: Option<String>,
}

impl VerifyKaniArgs {
    fn parse_shard(&self) -> Result<Option<(usize, usize)>> {
        let Some(raw) = self.shard.as_deref() else {
            return Ok(None);
        };
        let (index, count) = raw
            .split_once('/')
            .with_context(|| format!("invalid Kani shard `{raw}`; expected m/n"))?;
        let index = index
            .parse::<usize>()
            .with_context(|| format!("invalid Kani shard index `{index}`"))?;
        let count = count
            .parse::<usize>()
            .with_context(|| format!("invalid Kani shard count `{count}`"))?;
        ensure!(count > 0, "Kani shard count must be greater than zero");
        ensure!(
            (1..=count).contains(&index),
            "Kani shard index must be in 1..={count}, found {index}"
        );
        Ok(Some((index, count)))
    }
}

#[derive(Debug, Args, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) struct VerifyTemplateRuntimeArgs {
    /// Template backend group to verify. The default runs all backend groups.
    #[arg(long, value_enum, default_value_t = TemplateRuntimeBackend::All)]
    pub(crate) backend: TemplateRuntimeBackend,

    /// Fail when an external toolchain required by the selected backend is absent.
    #[arg(long)]
    pub(crate) require_external_tools: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum, Default)]
pub(crate) enum TemplateRuntimeBackend {
    #[default]
    All,
    Render,
    C,
    Casadi,
    Cuda,
    Fmi,
    Jax,
    Modelica,
    Rust,
    Wasm,
}

/// Arguments of `verify msl-ratchet`.
#[derive(Debug, Args, Clone, PartialEq, Eq)]
pub(crate) struct VerifyMslRatchetArgs {
    /// The full CI quality snapshot offered for promotion
    #[arg(long)]
    source: PathBuf,
    /// The published baseline, overwritten with the source when it improves
    #[arg(long)]
    baseline: PathBuf,
    /// The reviewed checked-in baseline of this commit (default: the tracked one)
    #[arg(long)]
    checked_in: Option<PathBuf>,
    /// The generated accuracy statement (default: the tracked one)
    #[arg(long)]
    accuracy_changes: Option<PathBuf>,
}

/// Arguments of `verify msl-promoted-asset`.
#[derive(Debug, Args, Clone, PartialEq, Eq)]
pub(crate) struct VerifyMslPromotedAssetArgs {
    /// Where to write the downloaded asset
    #[arg(long)]
    out: PathBuf,
}

/// Arguments of `verify msl-accuracy-changes`.
#[derive(Debug, Args, Clone, PartialEq, Eq)]
pub(crate) struct VerifyMslAccuracyChangesArgs {
    /// The MSL quality snapshot of this change's run
    #[arg(long)]
    source: PathBuf,
    /// The baseline the run is judged against
    #[arg(long)]
    baseline: PathBuf,
    /// The reviewed checked-in baseline of this commit (default: the tracked one)
    #[arg(long)]
    checked_in: Option<PathBuf>,
    /// Where to write the statement (default: the tracked one)
    #[arg(long)]
    out: Option<PathBuf>,
}

#[derive(Debug, Args, Clone, PartialEq, Eq, Default)]
#[command(args_conflicts_with_subcommands = true)]
pub(crate) struct VerifyMslParityArgs {
    /// Emit periodic CPU/disk/memory resource samples at this interval in seconds (0 disables monitoring)
    #[arg(long, default_value_t = 0)]
    monitor_interval_secs: u64,
    /// Remove any stale MSL results directory before running the gate
    #[arg(long)]
    clean_results: bool,
    /// Directory for MSL parity result JSON (defaults to `<root>/target/msl/results`)
    #[arg(long)]
    results_dir: Option<PathBuf>,
    /// Model selection scope: `root-examples` (default) or `default-simulation-targets`
    #[arg(long)]
    target_scope: Option<String>,
    /// Simulation set: `full` (default), `short`, or `long`
    #[arg(long)]
    sim_set: Option<String>,
    /// Short/long lexical subset size
    #[arg(long)]
    sim_set_limit: Option<usize>,
    /// Explicit simulation-targets JSON file (absolute or workspace-relative)
    #[arg(long)]
    sim_targets_file: Option<PathBuf>,
    #[command(flatten)]
    survey: library_survey::Options,
    /// Include ModelicaTest sources in the discovered model set
    #[arg(long)]
    include_modelica_test: bool,
    /// Include an opt-in library placed beside the MSL sources (repeatable;
    /// `ModelicaTest`, `Buildings`)
    #[arg(long = "include-library")]
    include_library: Vec<String>,
    /// Require every selected simulation target to simulate successfully (focused gate)
    #[arg(long)]
    require_selected_targets_success: bool,
    /// Restrict to models whose name matches one of these patterns (repeatable)
    #[arg(long = "sim-match")]
    sim_match: Vec<String>,
    /// Treat `--sim-match` values as exact model names instead of substrings
    #[arg(long)]
    sim_match_exact: bool,
    /// Cap the number of models after subset filtering
    #[arg(long)]
    sim_limit: Option<usize>,
    /// Compile/balance stage worker count (default: host-derived)
    #[arg(long)]
    stage_parallelism: Option<usize>,
    /// Per-model compile/simulation worker resident-plus-swap ceiling in MB
    #[arg(long)]
    model_worker_memory_mb: Option<usize>,
    /// Simulation worker count (default: at most four, memory-capped)
    #[arg(long)]
    sim_parallelism: Option<usize>,
    /// Per-sim-worker address-space cap in MB
    #[arg(long)]
    sim_worker_memory_mb: Option<usize>,
    /// Total simulation memory budget in MB (caps the sim worker count)
    #[arg(long)]
    sim_total_memory_mb: Option<usize>,
    #[command(flatten)]
    budgets: parity_budgets::MslParityBudgetArgs,
    /// Explicit MSL quality baseline JSON for baseline-relative gates
    #[arg(long)]
    quality_baseline: Option<PathBuf>,
    /// Use the checked-in MSL quality baseline instead of downloading the latest promoted asset
    #[arg(long)]
    no_remote_quality_baseline: bool,
    /// The promoted baseline asset this run fetched once (`verify
    /// msl-promoted-asset`), read instead of downloading it again, so every
    /// shard and the merge judge against the same baseline. Required in CI
    /// with `--shard` or `--merge-shards`.
    #[arg(long, value_name = "FILE")]
    promoted_asset: Option<PathBuf>,
    /// Run only shard `m` of `n` (`--shard m/n`, 1-based). The slowest-first
    /// model set is striped round-robin across shards so the slow/timeout tail
    /// spreads evenly. A shard skips the aggregate baseline ratchet; the fan-in
    /// `verify msl-parity --merge-shards <dir>` job runs the gate once on the
    /// merged results.
    #[arg(long, value_name = "M/N")]
    shard: Option<String>,
    /// Fan-in mode: merge the shard partials under DIR (`shard-*/msl_results.json`)
    /// into the full set and run the quality gate ONCE on the merged results.
    /// Used by the sharded MSL CI after all `--shard` jobs finish.
    #[arg(long, value_name = "DIR", conflicts_with = "shard")]
    merge_shards: Option<PathBuf>,
    /// Re-measure with one stage's budget multiplied (`PHASE=FACTOR`, the
    /// worker's phase name and 1..3, e.g. `Sim=2.46`); every other stage keeps
    /// its own. Used by `verify msl-remeasure` on a killed stage.
    #[arg(long, value_name = "PHASE=FACTOR", value_parser = msl_remeasure::parse_raised_stage)]
    raise_stage: Option<String>,
    /// Time each simulated model with subnormal values flushed to zero, as
    /// timing-only worker requests that write no trace: the speed gauge's
    /// control run, used by `verify msl-remeasure`. Its rows are timings only.
    #[arg(long, conflicts_with_all = ["merge_shards", "refresh_parity"])]
    flush_subnormals_timing_only: bool,
    /// Re-run a shard's comparator tail over results `verify msl-remeasure`
    /// patched, so every file the merge reads agrees with them.
    #[arg(long, conflicts_with = "merge_shards")]
    refresh_parity: bool,
    /// Run a prebuilt `msl_tests` libtest binary (built once by Nix/crane and
    /// shared through CI) instead of recompiling the workspace. The gate does its
    /// normal config/baseline setup, then executes this binary directly — no
    /// `cargo test`, so no workspace compile + LTO in the consuming job.
    #[arg(long, value_name = "PATH")]
    prebuilt_test_binary: Option<PathBuf>,
    /// Path to the prebuilt `rumoca-worker` binary the harness should spawn for
    /// isolated per-model compile/lower runs. Required by CI prebuilt harnesses;
    /// local `cargo test` resolves it through Cargo's normal test-binary env.
    #[arg(long, value_name = "PATH", requires = "prebuilt_test_binary")]
    prebuilt_model_worker: Option<PathBuf>,
    /// Path to the prebuilt `rumoca-sim-worker` binary the harness should spawn
    /// (used with `--prebuilt-test-binary` for the sim-running jobs; the harness
    /// resolves it via `CARGO_BIN_EXE_rumoca-sim-worker`). Not needed for the
    /// fan-in merge, which runs no simulations.
    #[arg(long, value_name = "PATH", requires = "prebuilt_test_binary")]
    prebuilt_sim_worker: Option<PathBuf>,
    /// Accept a cohort-shaped run whose OMC comparator produced no agreement
    /// bands. The run still prints "parity unmeasured: comparator did not run"
    /// and still reports no parity number; this only stops that from failing
    /// the command. Without it, an unmeasured cohort run is an error.
    #[arg(long)]
    allow_unmeasured_parity: bool,
    /// Time rumoca only and leave the OMC reference and the trace comparison
    /// to a later run over the merged results. The re-measure's focused runs
    /// pass it: the refresh that follows them compares every re-measured model
    /// once, so a focused OMC run would only be repeated there.
    #[arg(long, requires = "allow_unmeasured_parity")]
    no_omc_reference: bool,
    /// Start no OMC simulation after this time (Unix seconds); a model not
    /// started records why. CI passes it to the refresh after a re-measure.
    #[arg(long, value_name = "UNIX_SECS")]
    omc_stop_starting_after: Option<u64>,
    /// Hold a host-wide lock for the whole run, so two sweeps never overlap
    /// on one host
    #[arg(long)]
    serialize: bool,
    /// After the run, rerun each non-high model that ran out of a wall budget
    /// alone, with this budget in seconds, and write the merged band table
    #[arg(long, value_name = "SECS")]
    rerun_timeouts_alone: Option<u64>,
    #[command(subcommand)]
    action: Option<parity_sweep::MslParityAction>,
}

impl VerifyMslParityArgs {
    /// Serialize the harness-facing knobs into the JSON config that the libtest
    /// gate reads (the libtest equivalent of forwarding argv). Only explicitly
    /// set fields are written; absent fields fall back to the harness defaults.
    fn to_parity_config_json(&self) -> serde_json::Value {
        let mut config = serde_json::Map::new();
        if let Some(value) = &self.results_dir {
            config.insert(
                "results_dir".into(),
                value.to_string_lossy().into_owned().into(),
            );
        }
        self.survey.apply(&mut config);
        if let Some(value) = &self.target_scope {
            config.insert("target_scope".into(), value.clone().into());
        }
        if let Some(value) = &self.sim_set {
            config.insert("sim_set".into(), value.clone().into());
        }
        if let Some(value) = self.sim_set_limit {
            config.insert("sim_set_limit".into(), value.into());
        }
        if let Some(value) = &self.sim_targets_file {
            config.insert(
                "sim_targets_file".into(),
                value.to_string_lossy().into_owned().into(),
            );
        }
        if self.include_modelica_test {
            config.insert("include_modelica_test".into(), true.into());
        }
        if !self.include_library.is_empty() {
            config.insert(
                "include_libraries".into(),
                self.include_library.clone().into(),
            );
        }
        if self.requires_selected_targets_success() {
            config.insert("require_selected_targets_success".into(), true.into());
        }
        if !self.sim_match.is_empty() {
            config.insert("sim_match".into(), self.sim_match.clone().into());
        }
        if self.sim_match_exact {
            config.insert("sim_match_exact".into(), true.into());
        }
        if self.no_omc_reference {
            config.insert("omc_reference".into(), false.into());
        }
        if let Some(deadline) = self.omc_stop_starting_after {
            config.insert("omc_stop_starting_after".into(), deadline.into());
        }
        if let Some(value) = self.sim_limit {
            config.insert("sim_limit".into(), value.into());
        }
        if let Some(value) = self.stage_parallelism {
            config.insert("stage_parallelism".into(), value.into());
        }
        if let Some(value) = self.model_worker_memory_mb {
            config.insert("model_worker_memory_mb".into(), value.into());
        }
        if let Some(value) = self.sim_parallelism {
            config.insert("sim_parallelism".into(), value.into());
        }
        if let Some(value) = self.sim_worker_memory_mb {
            config.insert("sim_worker_memory_mb".into(), value.into());
        }
        if let Some(value) = self.sim_total_memory_mb {
            config.insert("sim_total_memory_mb".into(), value.into());
        }
        self.budgets.insert_into(&mut config);
        if let Some(value) = &self.quality_baseline {
            config.insert(
                "quality_baseline_file".into(),
                value.to_string_lossy().into_owned().into(),
            );
        }
        // Validated by `parse_shard` (called on the run path before this), so a
        // malformed `--shard` never reaches here as a silent no-op.
        if let Ok(Some((index, count))) = self.parse_shard() {
            config.insert("shard_index".into(), index.into());
            config.insert("shard_count".into(), count.into());
        }
        if let Some(dir) = &self.merge_shards {
            config.insert(
                "merge_shards_dir".into(),
                dir.to_string_lossy().into_owned().into(),
            );
        }
        if self.refresh_parity {
            config.insert("refresh_parity".into(), true.into());
        }
        if self.flush_subnormals_timing_only {
            config.insert("flush_subnormals_timing_only".into(), true.into());
        }
        if let Some((phase, factor)) = self
            .raise_stage
            .as_deref()
            .and_then(|raw| msl_remeasure::raised_stage_parts(raw).ok())
        {
            config.insert(
                "raised_stage".into(),
                serde_json::json!({ "phase": phase, "factor": factor }),
            );
        }
        serde_json::Value::Object(config)
    }

    /// Parse `--shard m/n` into a validated 1-based `(m, n)` pair, or `None` when
    /// unset. Errors on a malformed pair so a typo never silently runs the full
    /// set (or an empty shard).
    pub(crate) fn parse_shard(&self) -> Result<Option<(usize, usize)>> {
        let Some(raw) = self.shard.as_deref() else {
            return Ok(None);
        };
        let (m, n) = raw
            .split_once('/')
            .with_context(|| format!("--shard must be 'm/n', got '{raw}'"))?;
        let index: usize = m
            .trim()
            .parse()
            .with_context(|| format!("--shard index 'm' must be a positive integer, got '{m}'"))?;
        let count: usize = n
            .trim()
            .parse()
            .with_context(|| format!("--shard count 'n' must be a positive integer, got '{n}'"))?;
        anyhow::ensure!(
            count >= 1 && index >= 1 && index <= count,
            "--shard m/n requires 1 <= m <= n (n >= 1), got {index}/{count}"
        );
        Ok(Some((index, count)))
    }

    /// Whether this run accepts a cohort-shaped result with no OMC comparison.
    pub(crate) fn allows_unmeasured_parity(&self) -> bool {
        self.allow_unmeasured_parity
    }

    fn requires_selected_targets_success(&self) -> bool {
        self.require_selected_targets_success
    }

    fn uses_baseline_relative_quality_gate(&self) -> bool {
        if self.requires_selected_targets_success()
            || self.sim_targets_file.is_some()
            || !self.sim_match.is_empty()
            || self.sim_limit.is_some()
        {
            return false;
        }
        // A shard runs only its stripe, so it never enforces the aggregate
        // baseline gate — the fan-in merge job does that once on the full set.
        if self.shard.is_some() {
            return false;
        }
        if !matches!(self.target_scope.as_deref(), None | Some("root-examples")) {
            return false;
        }
        matches!(self.sim_set.as_deref(), None | Some("full"))
    }
}

/// Fixed path the libtest harness reads its per-invocation config from
/// (`<workspace>/target/msl/parity-config.json`), matching
/// `balance_pipeline_config::parity_config_path` on the harness side.
fn parity_config_path(root: &Path) -> PathBuf {
    root.join("target/msl/parity-config.json")
}

/// Exclusive ownership of the fixed xtask->libtest parity-config channel.
///
/// Libtest cannot receive these knobs through argv, so SPEC_0018 permits one
/// inspectable fixed-path file. The lock must outlive both writing and every
/// consumer: otherwise a concurrent focused run can replace the selected model
/// set while the first harness is starting and silently certify the wrong run.
struct ParityConfigLock {
    _file: fs::File,
}

impl ParityConfigLock {
    fn acquire(root: &Path) -> Result<Self> {
        let path = root.join("target/msl/parity-config.lock");
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent)
                .with_context(|| format!("failed to create {}", parent.display()))?;
        }
        let file = fs::OpenOptions::new()
            .read(true)
            .write(true)
            .create(true)
            .truncate(false)
            .open(&path)
            .with_context(|| format!("failed to open {}", path.display()))?;
        file.lock()
            .with_context(|| format!("failed to lock {}", path.display()))?;
        Ok(Self { _file: file })
    }
}

/// A shard writes the quality snapshot whose rule-B frame reads the promoted
/// asset, but enforces no baseline gate, so the baseline resolution above
/// never runs for it: give it the raw promoted asset here. Offline
/// (`--no-remote-quality-baseline`) nothing is passed and the harness falls
/// back to the checked-in baseline; in CI a failed download fails the shard.
fn shard_promoted_baseline(
    args: &VerifyMslParityArgs,
    download: impl FnOnce() -> Result<Option<PathBuf>>,
) -> Result<Option<PathBuf>> {
    if args.shard.is_none() || args.no_remote_quality_baseline {
        return Ok(None);
    }
    download()
}

/// Write the parity config to the fixed path before the libtest gate runs. The
/// file is rewritten every invocation so a previous run's config never leaks.
fn write_parity_config(root: &Path, args: &VerifyMslParityArgs) -> Result<()> {
    msl_quality_baseline::require_pinned_asset_in_ci(
        args,
        msl_quality_baseline::AssetSource::live().in_ci,
    )?;
    if let (Some(dir), Some(pinned)) = (&args.merge_shards, &args.promoted_asset) {
        msl_remeasure::check_shards_used_pinned_asset(dir, pinned)?;
    }
    let path = parity_config_path(root);
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)
            .with_context(|| format!("failed to create {}", parent.display()))?;
    }
    let mut config = args.clone();
    config.survey.resolve(root)?;
    let promoted = if args.quality_baseline.is_some() || args.uses_baseline_relative_quality_gate()
    {
        let resolved = resolve_msl_quality_baseline(root, args)?;
        config.quality_baseline = Some(resolved.selected);
        resolved.promoted_raw
    } else {
        shard_promoted_baseline(args, || {
            msl_quality_baseline::download_promoted_asset(
                root,
                &msl_quality_baseline::AssetSource::for_run(args.promoted_asset.as_deref()),
            )
        })?
    };
    let mut json = config.to_parity_config_json();
    // The per-model rule judges against the raw promoted asset, the baseline
    // promotion judges against, so both key the accuracy statement alike.
    if let (Some(promoted), Some(object)) = (promoted, json.as_object_mut()) {
        object.insert(
            "promoted_baseline_file".into(),
            promoted.to_string_lossy().into_owned().into(),
        );
    }
    let json = serde_json::to_string_pretty(&json)?;
    fs::write(&path, json).with_context(|| format!("failed to write {}", path.display()))?;
    Ok(())
}

#[derive(Debug, Subcommand, Clone, PartialEq, Eq)]
pub(crate) enum VerifyCommand {
    /// Fetch the pinned reference firmware into a separate estimator benchmark checkout.
    EstimatorSources { destination: PathBuf },
    /// Record source, capture, and result provenance for a native estimator comparison.
    EstimatorManifest(bench::manifest::Args),
    /// Compare time integrators with Diffsol or linear algebra with Faer and nalgebra.
    SolverBenchmark(bench::solvers::Args),
    /// Time 20 ms fixed and localized contact intervals in OpenModelica CPU code.
    ContactSensitivity(bench::contact_sensitivity::Args),
    /// Benchmark the Modelica DE440s reader against Ephemerides.jl.
    EphemerisBenchmark(bench::ephemeris::Args),
    /// Screen reference implementations and confirm paired neural-network timings.
    NeuralBenchmark { config: PathBuf, output: PathBuf },
    /// Compile and check the RTX 3090 execution time model against optional profiles.
    GpuExecutionTime(bench::gpu_execution_time::Args),
    /// Run the pinned MicroDuck CUDA replay and optionally compare it against Warp.
    MicroduckCuda(Box<bench::microduck_cuda::MicroduckCudaArgs>),
    /// Import and simulate articulated robots, optionally checking upstream references.
    RobotImport(robot_import::Args),
    /// Reproduce GPU PPO and ∇PO robot training comparisons, or verify saved results.
    RobotStudy(Box<bench::robot_study::Args>),
    /// Time cold Modelica-to-CUDA emission using a prepared robot study. No GPU needed.
    RobotCompile(Box<bench::robot_study::compile::Args>),
    /// Run the fixed robot benchmark and package verified evidence for comparison.
    RobotBench(Box<bench::robot_study::bench::Args>),
    /// Run pinned external NablaEngine, Warp and motion tracking references.
    Nabla(bench::nabla::Args),
    /// Acquire or reduce both process orders for the four-tick G1 forward workload.
    #[command(name = "g1-pair")]
    G1Pair(bench::nabla::g1::samples::Args),
    /// Check matching PPO workloads and print unsorted wall times and descriptive statistics.
    TrainingSamples(bench::training_samples::Args),
    /// Summarize a prespecified set of crossover PPO measurements by independent seed.
    TrainingStudy(bench::training_samples::study::Args),
    /// Compare live AgiBot or MicroDuck PPO captures, including behavior and optimizer state.
    TrainingDrift(bench::training_drift::Args),
    /// Run the pinned MicroDuck CPU replay and compare it against MuJoCo.
    MicroduckCpu(bench::microduck_cpu::Args),
    /// Report the archived paired MicroDuck CPU timings.
    MicroduckCpuHistory,
    /// Verify the retained renderer-free Hobie physics and shore replays.
    HobieReplay(bench::hobie_replay::Args),
    /// Run Pollen's alpha_walking release trainer with MuJoCo Warp 4.1.
    MicroduckPollen(bench::microduck_pollen::Args),
    /// Reproduce the original Velocity2 walking teacher from scratch on Warp 3.8.1.
    MicroduckTeacher(bench::microduck_pollen::TeacherArgs),
    /// Compile and compare the pinned AgiBot free and collision physics steps.
    AgibotSpeed(bench::agibot_speed::Args),
    /// Replay the captured SONIC 089 collision graphs with four worlds.
    AgibotWarpReplay(bench::agibot_warp_replay::Args),
    /// Measure the stock MJLab CUDA graph on the pinned SONIC 089 robot.
    MjlabAgibot(bench::mjlab_agibot::Args),
    #[command(flatten)]
    Cuda(bench::cuda_radix::CudaCommand),
    /// Check MicroDuck replay timing, trajectory agreement and an optional baseline.
    MicroduckSpeedGate(bench::microduck_speed::Args),
    /// Architecture-hardening gates (env-var registry, file-size, layering)
    Architecture,
    /// Rust formatting, traversal policy, and clippy
    Lint,
    /// The lint gate's warnings-denied clippy alone, for the host platform
    Clippy,
    /// Required bounded proofs under the repository-pinned Kani toolchain
    Kani(VerifyKaniArgs),
    /// Exercise the Modelica GUI at desktop, tablet and phone sizes without a display
    Gui,
    /// Workspace tests that mirror the main test matrix
    Workspace(test_cmd::WorkspaceArgs),
    /// Environment-dependent example template runtime checks
    TemplateRuntimes(VerifyTemplateRuntimeArgs),
    /// Compare the Modelica RF scene trace with the pinned Sionna RT reference.
    RfReference { trace: PathBuf },
    /// Run a benchmark adapter requiring an upstream Python API.
    PythonReference(bench::python_reference::PythonReferenceArgs),
    /// Fetch example Modelica library caches and compile example models
    Examples,
    /// Real VS Code extension-host MSL smoke check
    VscodeMsl(VerifyEditorRuntimeArgs),
    /// Full-MSL LSP timings plus headless VS Code and WASM runtime smoke
    LspMslCompletionTimings(lsp_benchmark_cmd::LspMslTimingsArgs),
    /// Real browser-hosted WASM editor MSL smoke check
    WasmEditorMsl,
    /// Real VS Code and WASM editor MSL smoke checks
    EditorMsl(VerifyEditorRuntimeArgs),
    /// Full local/CI verification suite, including the long MSL parity gate
    Full(VerifySuiteArgs),
    /// Risk-focused verification suite for local development
    Quick(VerifySuiteArgs),
    /// Verify the primary binaries build
    Binaries,
    /// Rustdoc/docs gate with warnings denied
    Docs,
    /// Plan, stage or report a nightly comparison with the OpenModelica suite
    #[command(subcommand)]
    LibrarySurvey(library_survey::Survey),
    /// Full MSL/OMC parity gate harness
    MslParity(Box<VerifyMslParityArgs>),
    /// Promote an MSL quality snapshot over the published baseline when it
    /// improves some ratchet metric and regresses none
    MslRatchet(VerifyMslRatchetArgs),
    /// Generate the statement of every model whose mean channel error rose
    /// against the baseline (or delete it when none rose)
    MslAccuracyChanges(VerifyMslAccuracyChangesArgs),
    /// Download the published MSL quality baseline (the release asset a
    /// promotion judges against), or fail; never a fallback
    MslPromotedAsset(VerifyMslPromotedAssetArgs),
    /// Re-measure a shard's watchdog-killed stages on the same runner, with
    /// only that stage's budget raised by the runner's speed
    MslRemeasure(msl_remeasure::VerifyMslRemeasureArgs),
    /// Pre-landing gate: CI's blocking steps over a committed snapshot
    Gate(gate::VerifyGateArgs),
    /// Generate real flamegraph SVGs for the hottest compile and sim models from the latest MSL run
    MslHotspots,
    /// Bounded libFuzzer run of the standalone `infra/fuzz/` parser fuzz target
    Fuzz(VerifyFuzzArgs),
    /// Blocking differential over the pinned real-model corpus: the RDD2 flight
    /// stack and the MSL canary roster, compiled and compared against their
    /// recorded behavior. Fails closed when the corpus is not on the machine.
    CorpusPin(VerifyCorpusPinArgs),
    /// Size and precision budget for the embedded flight artifacts: every
    /// emitted translation unit cross-compiled for Cortex-M7 hard float,
    /// weighed against the ceilings in `infra/verification/embedded-budget.json`
    /// and read for heap or double-precision symbols. Fails closed when the
    /// flight models or the ARM toolchain are not on the machine.
    Embedded(VerifyEmbeddedArgs),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct VerifyStep {
    label: &'static str,
    args: &'static [&'static str],
    include_in_full: bool,
    include_in_quick: bool,
}

const VERIFY_SUITE_STEPS: &[VerifyStep] = &[
    // Lint runs first so deterministic policy failures surface before the
    // heavier test/build steps.
    VerifyStep {
        label: "lint",
        args: &["verify", "lint"],
        include_in_full: true,
        include_in_quick: true,
    },
    // MSL parity is the highest-signal gate for compiler/simulator changes, so
    // it runs before lower-risk heavyweight surfaces. It runs two stage and
    // two simulation workers, as the CI shards do: the quality baseline's
    // speed ratios and timing margins were measured under that contention.
    VerifyStep {
        label: "MSL parity",
        args: &[
            "verify",
            "msl-parity",
            "--budget-profile",
            "ci",
            "--no-remote-quality-baseline",
            "--stage-parallelism",
            "2",
            "--sim-parallelism",
            "2",
        ],
        include_in_full: true,
        include_in_quick: true,
    },
    // The real-model differential runs next to MSL parity for the same reason:
    // it is the highest-signal evidence that a compiler change did not break
    // the models the top-level theorem is about. It fails closed when the
    // out-of-tree flight corpus is absent, so it is deliberately part of the
    // suite rather than an opt-in: a verification run that quietly measured no
    // real model is the outcome this gate exists to prevent.
    VerifyStep {
        label: "corpus pin",
        args: &["verify", "corpus-pin"],
        include_in_full: true,
        include_in_quick: true,
    },
    VerifyStep {
        label: "architecture/file-size gates",
        args: &["verify", "architecture"],
        include_in_full: true,
        include_in_quick: true,
    },
    VerifyStep {
        label: "workspace tests",
        args: &["verify", "workspace"],
        include_in_full: true,
        include_in_quick: true,
    },
    VerifyStep {
        label: "example smoke tests",
        args: &["verify", "examples"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "binary build",
        args: &["verify", "binaries"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "template runtime checks",
        args: &["verify", "template-runtimes"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "installed Python wheel and guide checks",
        args: &["python", "test", "--require-guide"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "coverage run",
        args: &["coverage", "run"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "coverage report",
        args: &["coverage", "report"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "coverage gate",
        args: &["coverage", "gate", "--changed-since", "origin/main"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "docs",
        args: &["verify", "docs"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "VS Code gate",
        args: &["vscode", "test"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "WASM gate",
        args: &["playground", "test"],
        include_in_full: true,
        include_in_quick: false,
    },
    VerifyStep {
        label: "full-MSL LSP/editor gate",
        args: &["verify", "lsp-msl-completion-timings"],
        include_in_full: true,
        include_in_quick: false,
    },
];

const MSL_RESOURCE_CPU_SAMPLE_INTERVAL: Duration = Duration::from_secs(30);
/// Floor on how often the *periodic* resource snapshot is printed. The monitor
/// loop still wakes on the (smaller) configured interval so shutdown stays
/// responsive, but the verbose snapshot is throttled to at most once per this
/// window to avoid flooding the long MSL-gate log.
const MSL_RESOURCE_PERIODIC_MIN_INTERVAL: Duration = Duration::from_secs(120);

#[derive(Debug, Clone, Copy)]
enum VerifySuite {
    Full,
    Quick,
}

impl VerifySuite {
    fn label(self) -> &'static str {
        match self {
            Self::Full => "verify full",
            Self::Quick => "verify quick",
        }
    }

    fn includes(self, step: &VerifyStep) -> bool {
        match self {
            Self::Full => step.include_in_full,
            Self::Quick => step.include_in_quick,
        }
    }
}

pub(crate) fn run(args: VerifyArgs, root: &Path) -> Result<()> {
    match args.command {
        VerifyCommand::EstimatorSources { destination } => bench::estimator_sources(&destination),
        VerifyCommand::NeuralBenchmark { config, output } => bench::neural::run(&config, &output),
        VerifyCommand::EstimatorManifest(args) => bench::manifest::run(root, &args),
        VerifyCommand::SolverBenchmark(args) => bench::solvers::run(root, &args),
        VerifyCommand::ContactSensitivity(args) => bench::contact_sensitivity::run(root, &args),
        VerifyCommand::EphemerisBenchmark(args) => bench::ephemeris::run(root, &args),
        VerifyCommand::GpuExecutionTime(args) => bench::gpu_execution_time::run(root, &args),
        VerifyCommand::MicroduckCuda(args) => bench::microduck_cuda::run(root, *args),
        VerifyCommand::RobotImport(args) => robot_import::run(root, &args),
        VerifyCommand::RobotStudy(args) => bench::robot_study::run(root, &args),
        VerifyCommand::RobotCompile(args) => bench::robot_study::compile::run(root, &args),
        VerifyCommand::RobotBench(args) => bench::robot_study::bench::run(root, &args),
        VerifyCommand::Nabla(args) => bench::nabla::run(&args),
        VerifyCommand::G1Pair(args) => bench::nabla::g1::samples::run(root, &args),
        VerifyCommand::TrainingSamples(args) => bench::training_samples::run(&args),
        VerifyCommand::TrainingStudy(args) => bench::training_samples::study::run(&args),
        VerifyCommand::TrainingDrift(args) => bench::training_drift::run(&args),
        VerifyCommand::MicroduckCpu(args) => bench::microduck_cpu::run(root, &args),
        VerifyCommand::MicroduckCpuHistory => bench::microduck_cpu::historical(root),
        VerifyCommand::HobieReplay(args) => bench::hobie_replay::run(&args),
        VerifyCommand::MicroduckPollen(args) => bench::microduck_pollen::run(root, &args),
        VerifyCommand::MicroduckTeacher(args) => bench::microduck_pollen::teacher(root, &args),
        VerifyCommand::AgibotSpeed(args) => bench::agibot_speed::run(root, &args),
        VerifyCommand::AgibotWarpReplay(args) => bench::agibot_warp_replay::run(root, &args),
        VerifyCommand::MjlabAgibot(args) => bench::mjlab_agibot::run(root, &args),
        VerifyCommand::Cuda(command) => command.run(root),
        VerifyCommand::MicroduckSpeedGate(args) => bench::microduck_speed::run(&args),
        VerifyCommand::Lint => run_lint_job(root),
        VerifyCommand::Clippy => test_cmd::run_workspace_clippy(root),
        VerifyCommand::Kani(args) => kani::run(root, &args),
        VerifyCommand::Gui => test_cmd::run_gui_tests(root),
        VerifyCommand::Workspace(args) => args.run(root),
        VerifyCommand::TemplateRuntimes(args) => run_template_runtime_checks(root, args),
        VerifyCommand::RfReference { trace } => rf_reference::run(root, &trace),
        VerifyCommand::PythonReference(args) => bench::python_reference::run(root, &args),
        VerifyCommand::Examples => run_examples_smoke(root),
        VerifyCommand::VscodeMsl(args) => run_vscode_editor_msl_smoke(root, args.install_prereqs),
        VerifyCommand::LspMslCompletionTimings(args) => run_lsp_msl_completion_timings(root, args),
        VerifyCommand::WasmEditorMsl => run_wasm_editor_msl_smoke(root),
        VerifyCommand::EditorMsl(args) => run_editor_msl_smoke(root, args.install_prereqs),
        VerifyCommand::Architecture => test_cmd::run_architecture_gates(root),
        VerifyCommand::Full(args) => run_verify_suite(root, VerifySuite::Full, args.early_exit),
        VerifyCommand::Quick(args) => run_verify_suite(root, VerifySuite::Quick, args.early_exit),
        VerifyCommand::Binaries => test_cmd::run_workspace_binary_build(root),
        VerifyCommand::Docs => test_cmd::run_workspace_docs(root),
        VerifyCommand::LibrarySurvey(command) => library_survey::run(root, command),
        VerifyCommand::MslParity(args) => parity_sweep::run(root, &args, &mut run_msl_quality_gate),
        VerifyCommand::MslRatchet(args) => msl_quality_baseline::run_ratchet(root, &args),
        VerifyCommand::MslAccuracyChanges(args) => {
            msl_quality_baseline::run_accuracy_changes(root, &args)
        }
        VerifyCommand::MslPromotedAsset(args) => msl_quality_baseline::run_promoted_asset(
            root,
            &args.out,
            msl_quality_baseline::AssetSource::live().get,
        ),
        VerifyCommand::MslRemeasure(args) => msl_remeasure::run(root, &args),
        VerifyCommand::Gate(args) => gate::run(root, &args),
        VerifyCommand::MslHotspots => run_msl_hotspot_flamegraphs(root),
        VerifyCommand::Fuzz(args) => fuzz::run(&args, root),
        VerifyCommand::CorpusPin(args) => corpus_pin::run(root, &args),
        VerifyCommand::Embedded(args) => embedded::run(root, &args),
    }
}

fn run_examples_smoke(root: &Path) -> Result<()> {
    modelica_dependency_cache::ensure_example_libraries(root, false)?;
    let mut cmd = Command::new("cargo");
    cmd.arg("test")
        .arg("--package")
        .arg("rumoca")
        .arg("--features")
        .arg("examples-smoke-tests")
        .arg("--test")
        .arg("suite_examples_smoke")
        .arg("--")
        .arg("--nocapture")
        .current_dir(root);
    run_status(cmd)
}

#[derive(Debug, Clone, Copy)]
struct TemplateRuntimeTestGroup {
    backend: TemplateRuntimeBackend,
    test: &'static str,
    filters: &'static [&'static str],
}

impl TemplateRuntimeTestGroup {
    fn matches(self, backend: TemplateRuntimeBackend) -> bool {
        backend == TemplateRuntimeBackend::All || self.backend == backend
    }
}

/// Cargo test-target names the template runtime gate drives, derived from the
/// group table so the artifact trimmer can never pin a stale target name.
fn template_runtime_test_stems() -> Vec<&'static str> {
    let mut stems: Vec<&'static str> = Vec::new();
    for group in TEMPLATE_RUNTIME_GROUPS {
        if !stems.contains(&group.test) {
            stems.push(group.test);
        }
    }
    stems
}

fn run_template_runtime_checks(root: &Path, args: VerifyTemplateRuntimeArgs) -> Result<()> {
    let _required_tools = RequiredExternalToolsMarker::new(root, args.require_external_tools)?;
    trim_template_runtime_artifacts(root)?;

    for group in TEMPLATE_RUNTIME_GROUPS
        .iter()
        .copied()
        .filter(|group| group.matches(args.backend))
    {
        run_template_runtime_group(root, group)?;
    }
    trim_template_runtime_artifacts(root)
}

struct RequiredExternalToolsMarker {
    path: PathBuf,
    created: bool,
}

impl RequiredExternalToolsMarker {
    fn new(root: &Path, required: bool) -> Result<Self> {
        let path = root.join("target/template-runtimes/strict");
        let created = required && !path.exists();
        if created {
            let parent = path
                .parent()
                .context("template-runtime strict marker must have a parent directory")?;
            fs::create_dir_all(parent)?;
            fs::write(&path, b"required by cargo xtask verify template-runtimes\n")?;
        }
        Ok(Self { path, created })
    }
}

impl Drop for RequiredExternalToolsMarker {
    fn drop(&mut self) {
        if self.created {
            let _ = fs::remove_file(&self.path);
        }
    }
}

fn run_template_runtime_group(root: &Path, group: TemplateRuntimeTestGroup) -> Result<()> {
    if group.filters.is_empty() {
        return run_template_runtime_test(root, group, None);
    }
    for filter in group.filters {
        run_template_runtime_test(root, group, Some(filter))?;
    }
    Ok(())
}

/// Parallel compile jobs for a template runtime test build. One job once kept
/// several whole-compiler test binaries from linking at the same time. Each group
/// now builds one test target; groups whose features enable the `rumoca` binary
/// also link it, so at most two large links overlap. Two jobs bound the build's
/// memory at twice its largest process (1.75 GB measured for the fmi build).
const TEMPLATE_RUNTIME_BUILD_JOBS: &str = "2";

fn run_template_runtime_test(
    root: &Path,
    group: TemplateRuntimeTestGroup,
    filter: Option<&str>,
) -> Result<()> {
    run_status(template_runtime_test_command(root, group, filter))
}

/// The tests build their Cargo hosts and components in `CARGO_TARGET_DIR`
/// when it is set, and in a fresh per-test directory otherwise, which rebuilt
/// the whole Wasmtime host once per test. Naming the build's own target
/// directory lets every test share those dependencies.
fn template_runtime_test_command(
    root: &Path,
    group: TemplateRuntimeTestGroup,
    filter: Option<&str>,
) -> Command {
    let mut cmd = Command::new("cargo");
    cmd.env("CARGO_TARGET_DIR", cargo_target_dir(root))
        .arg("test")
        .arg("--verbose")
        .arg("--jobs")
        .arg(TEMPLATE_RUNTIME_BUILD_JOBS)
        .arg("-p")
        .arg("rumoca")
        .args(template_runtime_features(group.backend))
        .arg("--test")
        .arg(group.test);
    if let Some(filter) = filter {
        cmd.arg(filter);
    }
    cmd.arg("--").arg("--nocapture").current_dir(root);
    cmd
}

/// The Cargo feature arguments a backend group's test build needs.
///
/// The Rust group expands `rumoca_macros::model!`, which runs this build's
/// `rumoca` executable. Cargo builds a binary for integration tests only when
/// its `required-features` are on, so that group also turns on every feature
/// the `rumoca` binary requires (pinned by
/// `rust_group_builds_the_rumoca_binary`).
fn template_runtime_features(backend: TemplateRuntimeBackend) -> &'static [&'static str] {
    if matches!(backend, TemplateRuntimeBackend::Rust) {
        return &[
            "--no-default-features",
            "--features",
            "template-runtime-tests,scheduled-sim,scenario-config,input-keyboard,transport-udp,transport-zenoh,viewer-web,process-control",
        ];
    }
    if matches!(
        backend,
        TemplateRuntimeBackend::Render
            | TemplateRuntimeBackend::Fmi
            | TemplateRuntimeBackend::Wasm
            | TemplateRuntimeBackend::Cuda
    ) {
        &[
            "--no-default-features",
            "--features",
            "template-runtime-tests,fmu-packaging",
        ]
    } else {
        &[
            "--no-default-features",
            "--features",
            "template-runtime-tests",
        ]
    }
}

fn trim_template_runtime_artifacts(root: &Path) -> Result<()> {
    let target_dir = cargo_target_dir(root);
    remove_dir_if_exists(&target_dir.join("debug").join("incremental"))?;

    let deps_dir = target_dir.join("debug").join("deps");
    if !deps_dir.is_dir() {
        return Ok(());
    }

    let test_stems = template_runtime_test_stems();
    for entry in fs::read_dir(&deps_dir)
        .with_context(|| format!("read Cargo deps directory {}", deps_dir.display()))?
    {
        let entry = entry.with_context(|| format!("read entry in {}", deps_dir.display()))?;
        let name = entry.file_name();
        let name = name.to_string_lossy();
        if test_stems.iter().any(|stem| name.starts_with(stem)) {
            remove_path(entry.path())?;
        }
    }
    Ok(())
}

pub(crate) fn cargo_target_dir(root: &Path) -> PathBuf {
    std::env::var_os("CARGO_TARGET_DIR")
        .map(PathBuf::from)
        .map(|path| {
            if path.is_absolute() {
                path
            } else {
                root.join(path)
            }
        })
        .unwrap_or_else(|| root.join("target"))
}

fn remove_dir_if_exists(path: &Path) -> Result<()> {
    if path.is_dir() {
        fs::remove_dir_all(path).with_context(|| format!("remove {}", path.display()))?;
    }
    Ok(())
}

fn remove_path(path: PathBuf) -> Result<()> {
    if path.is_dir() {
        fs::remove_dir_all(&path).with_context(|| format!("remove {}", path.display()))?;
    } else if path.exists() {
        fs::remove_file(&path).with_context(|| format!("remove {}", path.display()))?;
    }
    Ok(())
}

fn run_editor_msl_smoke(root: &Path, install_prereqs: bool) -> Result<()> {
    run_vscode_editor_msl_smoke(root, install_prereqs)?;
    run_wasm_editor_msl_smoke(root)
}

fn run_vscode_editor_msl_smoke(root: &Path, install_prereqs: bool) -> Result<()> {
    let msl_root = cached_msl_source_root(root)?;
    vscode_cmd::run_vscode_msl_smoke(root, &msl_root, install_prereqs)
}

fn run_wasm_editor_msl_smoke(root: &Path) -> Result<()> {
    let msl_root = cached_msl_source_root(root)?;
    wasm_smoke::run_wasm_browser_msl_smoke(root, &msl_root)
}

fn run_verify_suite(root: &Path, suite: VerifySuite, early_exit: bool) -> Result<()> {
    println!("Running `{}` suite...", suite.label());
    let steps: Vec<&VerifyStep> = VERIFY_SUITE_STEPS
        .iter()
        .filter(|step| suite.includes(step))
        .collect();

    // Default: run every step to the end so a single early failure does not
    // hide later results (and force a full re-run). `--early-exit` restores the
    // fail-fast behavior. Either way the suite fails if any step failed.
    let mut failures: Vec<(&str, anyhow::Error)> = Vec::new();
    let mut timing_steps = Vec::new();
    let suite_started = Instant::now();
    for step in steps {
        let step_outcome = run_timed_rum_step(root, step);
        timing_steps.push(step_outcome.timing);
        if let Some(error) = step_outcome.error {
            if early_exit {
                failures.push((step.label, error));
                break;
            }
            eprintln!("verify step `{}` FAILED: {error:#}", step.label);
            failures.push((step.label, error));
        }
    }
    let timing_report = VerifyTimingReport::new(suite, suite_started.elapsed(), timing_steps);
    write_verify_timing_report(root, &timing_report)?;

    if failures.is_empty() {
        println!("`{}` suite passed.", suite.label());
        return Ok(());
    }
    if early_exit && failures.len() == 1 {
        let (label, error) = failures.remove(0);
        return Err(error.context(format!("verify step `{label}` failed")));
    }

    let labels = failures
        .iter()
        .map(|(label, _)| *label)
        .collect::<Vec<_>>()
        .join(", ");
    anyhow::bail!(
        "`{}` suite failed: {} step(s) failed: {}",
        suite.label(),
        failures.len(),
        labels
    );
}

struct VerifyStepOutcome {
    timing: VerifyTimingStep,
    error: Option<anyhow::Error>,
}

fn run_timed_rum_step(root: &Path, step: &VerifyStep) -> VerifyStepOutcome {
    let started = Instant::now();
    match run_rum_step(root, step) {
        Ok(()) => VerifyStepOutcome {
            timing: VerifyTimingStep::new(step, "pass", started.elapsed()),
            error: None,
        },
        Err(error) => VerifyStepOutcome {
            timing: VerifyTimingStep::new(step, "fail", started.elapsed()),
            error: Some(error),
        },
    }
}

fn run_rum_step(root: &Path, step: &VerifyStep) -> Result<()> {
    println!(
        "Running {}: `cargo xtask {}`",
        step.label,
        step.args.join(" ")
    );
    let xtask_exe = wasm_smoke::resolve_xtask_cli_executable(root)?;
    let mut cmd = Command::new(xtask_exe);
    cmd.args(step.args).current_dir(root);
    run_status(cmd)
}

#[derive(Debug, Serialize)]
struct VerifyTimingReport {
    suite: String,
    success: bool,
    total_elapsed_seconds: f64,
    steps: Vec<VerifyTimingStep>,
}

impl VerifyTimingReport {
    fn new(suite: VerifySuite, elapsed: Duration, steps: Vec<VerifyTimingStep>) -> Self {
        Self {
            suite: suite.label().to_string(),
            success: steps.iter().all(|step| step.status == "pass"),
            total_elapsed_seconds: elapsed_seconds(elapsed),
            steps,
        }
    }
}

#[derive(Debug, Serialize)]
struct VerifyTimingStep {
    label: String,
    command: String,
    status: String,
    elapsed_seconds: f64,
}

impl VerifyTimingStep {
    fn new(step: &VerifyStep, status: &str, elapsed: Duration) -> Self {
        Self {
            label: step.label.to_string(),
            command: format!("cargo xtask {}", step.args.join(" ")),
            status: status.to_string(),
            elapsed_seconds: elapsed_seconds(elapsed),
        }
    }
}

fn elapsed_seconds(elapsed: Duration) -> f64 {
    elapsed.as_secs_f64()
}

fn write_verify_timing_report(root: &Path, report: &VerifyTimingReport) -> Result<()> {
    let output_dir = root.join("target/verify-timings");
    fs::create_dir_all(&output_dir)
        .with_context(|| format!("failed to create {}", output_dir.display()))?;
    let stem = report
        .suite
        .strip_prefix("verify ")
        .unwrap_or(report.suite.as_str());
    let json_path = output_dir.join(format!("{stem}.json"));
    let markdown_path = output_dir.join(format!("{stem}.md"));
    let json = serde_json::to_string_pretty(report).context("failed to serialize verify timing")?;
    fs::write(&json_path, json)
        .with_context(|| format!("failed to write {}", json_path.display()))?;
    fs::write(&markdown_path, render_verify_timing_markdown(report))
        .with_context(|| format!("failed to write {}", markdown_path.display()))?;
    println!(
        "Verify timing report written to {} and {}",
        json_path.display(),
        markdown_path.display()
    );
    Ok(())
}

fn render_verify_timing_markdown(report: &VerifyTimingReport) -> String {
    let mut lines = vec![
        format!("# {}", report.suite),
        String::new(),
        format!("- success: {}", report.success),
        format!(
            "- total_elapsed_seconds: {:.3}",
            report.total_elapsed_seconds
        ),
        String::new(),
        "| Step | Status | Seconds | Command |".to_string(),
        "|---|---:|---:|---|".to_string(),
    ];
    for step in &report.steps {
        lines.push(format!(
            "| {} | {} | {:.3} | `{}` |",
            step.label, step.status, step.elapsed_seconds, step.command
        ));
    }
    lines.push(String::new());
    lines.join("\n")
}

pub(crate) fn cached_msl_source_root(root: &Path) -> Result<PathBuf> {
    let msl_root = root.join(format!("target/msl/ModelicaStandardLibrary-{MSL_VERSION}"));
    if msl_cache_layout_valid(&msl_root) {
        return Ok(msl_root);
    }

    download_standard_msl_release(&msl_root)?;
    Ok(msl_root)
}

pub(crate) fn msl_cache_layout_valid(msl_root: &Path) -> bool {
    msl_root.join("Complex.mo").is_file()
        && msl_root
            .join(MSL_MODELICA_DIR_NAME)
            .join("package.mo")
            .is_file()
        && msl_root
            .join(MSL_MODELICA_SERVICES_DIR_NAME)
            .join("package.mo")
            .is_file()
}

fn download_standard_msl_release(msl_root: &Path) -> Result<()> {
    println!(
        "MSL {MSL_VERSION} cache missing or incomplete at {}; downloading official release zip...",
        msl_root.display()
    );

    let response = ureq::get(MSL_RELEASE_ZIP_URL)
        .call()
        .with_context(|| format!("failed to download MSL release from {MSL_RELEASE_ZIP_URL}"))?;
    let content_len = response
        .header("content-length")
        .and_then(|value| value.parse::<usize>().ok())
        .unwrap_or(0);
    let mut data = Vec::with_capacity(content_len);
    response
        .into_reader()
        .read_to_end(&mut data)
        .context("failed to read MSL release zip response")?;

    if msl_root.exists() {
        fs::remove_dir_all(msl_root)
            .with_context(|| format!("failed to remove stale MSL cache {}", msl_root.display()))?;
    }
    fs::create_dir_all(msl_root)
        .with_context(|| format!("failed to create MSL cache {}", msl_root.display()))?;
    extract_msl_release_zip(&data, msl_root)?;

    ensure!(
        msl_cache_layout_valid(msl_root),
        "downloaded MSL cache at {} is incomplete; expected Complex.mo, {}, and {}",
        msl_root.display(),
        msl_root
            .join(MSL_MODELICA_DIR_NAME)
            .join("package.mo")
            .display(),
        msl_root
            .join(MSL_MODELICA_SERVICES_DIR_NAME)
            .join("package.mo")
            .display()
    );
    println!("MSL {MSL_VERSION} cached at {}", msl_root.display());
    Ok(())
}

fn extract_msl_release_zip(data: &[u8], msl_root: &Path) -> Result<()> {
    let cursor = Cursor::new(data);
    let mut archive = zip::ZipArchive::new(cursor).context("failed to open MSL release zip")?;

    for index in 0..archive.len() {
        let mut entry = archive
            .by_index(index)
            .with_context(|| format!("failed to read MSL zip entry {index}"))?;
        let relative_path = entry
            .enclosed_name()
            .with_context(|| format!("invalid MSL zip entry path: {}", entry.name()))?;
        let output_path = msl_root.join(relative_path);

        if entry.is_dir() {
            fs::create_dir_all(&output_path).with_context(|| {
                format!("failed to create MSL directory {}", output_path.display())
            })?;
            continue;
        }

        if let Some(parent) = output_path.parent() {
            fs::create_dir_all(parent)
                .with_context(|| format!("failed to create MSL directory {}", parent.display()))?;
        }
        let mut output = fs::File::create(&output_path)
            .with_context(|| format!("failed to create MSL file {}", output_path.display()))?;
        std::io::copy(&mut entry, &mut output)
            .with_context(|| format!("failed to extract MSL file {}", output_path.display()))?;
    }

    Ok(())
}

fn run_lsp_msl_completion_timings(
    root: &Path,
    args: lsp_benchmark_cmd::LspMslTimingsArgs,
) -> Result<()> {
    let msl_root = cached_msl_source_root(root)?;
    lsp_benchmark_cmd::run_lsp_msl_completion_timings(root, &msl_root, args)
}

fn run_lint_policy_checks(root: &Path) -> Result<()> {
    let fmt_root = root.to_path_buf();
    let fmt_check = thread::spawn(move || test_cmd::run_workspace_fmt_check(&fmt_root));
    let policy_checks = thread::spawn(xtask::run_traversal_policy_check);
    let case_root = root.to_path_buf();
    let case_check = thread::spawn(move || xtask::run_path_case_check(&case_root));

    join_lint_policy_check("rustfmt", fmt_check)?;
    join_lint_policy_check("policy checks", policy_checks)?;
    join_lint_policy_check("path case check", case_check)
}

fn join_lint_policy_check(label: &str, handle: JoinHandle<Result<()>>) -> Result<()> {
    handle
        .join()
        .unwrap_or_else(|_| anyhow::bail!("{label} panicked"))?;
    Ok(())
}

fn run_lint_job(root: &Path) -> Result<()> {
    run_lint_policy_checks(root)?;
    test_cmd::run_workspace_clippy(root)
}

fn run_msl_quality_gate(root: &Path, args: &VerifyMslParityArgs) -> Result<()> {
    // Fail fast on a malformed `--shard m/n` before any expensive setup.
    args.parse_shard()?;
    let ci_env = MslCiEnvironment::from_args(root, args);
    ci_env.print_notice();
    ci_env.clean_stale_results()?;
    // Held through the libtest run and comparator-evidence check: the config is
    // an argv-equivalent channel, so changing it while any consumer is alive
    // would change the meaning of that invocation.
    let _parity_config_lock = ParityConfigLock::acquire(root)?;
    write_parity_config(root, args)?;
    let _cleanup = MslResultsCleanupGuard::new(ci_env.results_dir.clone(), ci_env.clean_results);
    let _monitor = MslResourceMonitor::start(ci_env.clone());
    let mut cargo_setup_steps = Vec::new();

    let merge_only = args.merge_shards.is_some();
    if !merge_only && args.survey.library_root.is_none() {
        modelica_dependency_cache::ensure_omc_services_library(root, false)?;
    }
    let test_target = if merge_only {
        "balance_pipeline::balance_pipeline_merge::test_msl_merge_and_gate"
    } else if args.refresh_parity {
        "balance_pipeline::balance_pipeline_merge::test_msl_refresh_shard_parity"
    } else {
        "balance_pipeline::balance_pipeline_core::test_msl_all"
    };
    let result = if let Some(binary) = args.prebuilt_test_binary.as_deref() {
        run_prebuilt_msl_test(
            root,
            binary,
            args.prebuilt_model_worker.as_deref(),
            args.prebuilt_sim_worker.as_deref(),
            test_target,
            &mut cargo_setup_steps,
        )
    } else {
        run_msl_quality_gate_cargo_commands(root, test_target, merge_only, &mut cargo_setup_steps)
    };
    let write_result = write_msl_cargo_setup_timing_report(&ci_env.results_dir, &cargo_setup_steps);
    if result.is_ok() {
        write_result?;
    } else if let Err(error) = write_result {
        eprintln!("failed to write MSL Cargo setup timing report: {error:#}");
    }
    result?;
    // Second, independent boundary: the harness gate can be skipped (shards,
    // focused runs), but "did anything get compared against OMC?" is answered
    // from what landed on disk, for every cohort-shaped run.
    check_comparator_evidence(&ci_env.results_dir, args.allows_unmeasured_parity())
}

/// Run a specific libtest from a prebuilt `msl_tests` binary (built once by
/// Nix/crane and shared through CI) instead of recompiling. The gate's config +
/// baseline setup has already run, so this only executes the binary with the
/// right test filter — no `cargo test`, hence no workspace compile + LTO in the
/// consuming job. Sim-running gates spawn `rumoca-sim-worker`, which the harness
/// resolves via `CARGO_BIN_EXE_rumoca-sim-worker`; point that at the prebuilt one.
fn run_prebuilt_msl_test(
    root: &Path,
    binary: &Path,
    model_worker: Option<&Path>,
    sim_worker: Option<&Path>,
    test_target: &str,
    cargo_setup_steps: &mut Vec<MslCargoSetupTimingStep>,
) -> Result<()> {
    let tools = prebuilt_sibling_binary(binary, "rumoca-msl-tools");
    let binaries = MslTestBinaries {
        test_binary: binary,
        model_worker,
        sim_worker,
        msl_tools: tools.as_deref(),
    };
    run_msl_test_binary(
        root,
        binaries,
        test_target,
        MslTestRunSource::Prebuilt,
        cargo_setup_steps,
    )
}

fn prebuilt_sibling_binary(binary: &Path, name: &str) -> Option<PathBuf> {
    let candidate = binary.parent()?.join(name);
    candidate.is_file().then_some(candidate)
}

fn run_msl_quality_gate_cargo_commands(
    root: &Path,
    test_target: &str,
    merge_only: bool,
    cargo_setup_steps: &mut Vec<MslCargoSetupTimingStep>,
) -> Result<()> {
    let target_dir = cargo_target_dir(root);

    // The merge-and-gate fan-in entry runs NO simulations: it loads the per-shard
    // `msl_results.json`, concatenates them, and runs the quality ratchet on the
    // merged aggregate. So it needs neither the optimized `rumoca-sim-worker` /
    // `rumoca-msl-tools` binaries (only the sharded sim run spawns those) nor an
    // optimized build of the harness. Building just the merge test in debug
    // avoids rebuilding the whole workspace in the fan-in job,
    // which otherwise runs sequentially after the shards and inflates the gate.
    if local_msl_run_plan(merge_only) == LocalMslRunPlan::ReleaseArtifacts {
        // Include the integration test and every spawned runtime in one Cargo
        // graph. The test's dev-dependencies participate in feature unification;
        // separate binary builds therefore cannot be reused reliably even when
        // their top-level feature flag matches this test.
        let build = optimized_msl_artifact_build(root);
        let artifacts = run_msl_cargo_setup_step_with(
            cargo_setup_steps,
            MslCargoSetupStepMetadata::new(
                "build optimized MSL artifacts",
                "build",
                "rumoca-worker + rumoca-test-msl",
                MSL_BUILD_PROFILE,
                vec![format!("rumoca-test-msl/{MSL_FULL_TEST_FEATURE}")],
                &target_dir,
            ),
            build,
            run_optimized_msl_artifact_build,
        )?;
        return run_msl_test_binary(
            root,
            artifacts.binaries(),
            test_target,
            MslTestRunSource::Optimized,
            cargo_setup_steps,
        );
    }

    let gate = debug_msl_merge_test_command(root, test_target);
    run_msl_cargo_setup_step(
        cargo_setup_steps,
        MslCargoSetupStepMetadata::new(
            "run debug MSL merge test",
            "test",
            "rumoca-test-msl",
            "debug",
            vec![MSL_FULL_TEST_FEATURE.to_string()],
            &target_dir,
        ),
        gate,
    )
}

fn debug_msl_merge_test_command(root: &Path, test_target: &str) -> Command {
    let mut command = Command::new("cargo");
    command
        .arg("test")
        .arg("--verbose")
        .arg("--package")
        .arg("rumoca-test-msl")
        .arg("--features")
        .arg(MSL_FULL_TEST_FEATURE)
        .arg("--test")
        .arg("msl_tests")
        .arg(test_target)
        .arg("--")
        .arg("--nocapture")
        .env("RUST_BACKTRACE", "full")
        .current_dir(root);
    command
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum LocalMslRunPlan {
    MergeOnly,
    ReleaseArtifacts,
}

fn local_msl_run_plan(merge_only: bool) -> LocalMslRunPlan {
    if merge_only {
        LocalMslRunPlan::MergeOnly
    } else {
        LocalMslRunPlan::ReleaseArtifacts
    }
}

#[derive(Debug, Clone, Copy)]
enum MslTestRunSource {
    Prebuilt,
    Optimized,
}

impl MslTestRunSource {
    fn label(self) -> &'static str {
        match self {
            Self::Prebuilt => "run prebuilt MSL test",
            Self::Optimized => "run optimized MSL test",
        }
    }

    fn profile(self) -> &'static str {
        match self {
            Self::Prebuilt => "prebuilt",
            Self::Optimized => MSL_BUILD_PROFILE,
        }
    }
}

fn run_msl_test_binary(
    root: &Path,
    binaries: MslTestBinaries<'_>,
    test_target: &str,
    source: MslTestRunSource,
    cargo_setup_steps: &mut Vec<MslCargoSetupTimingStep>,
) -> Result<()> {
    let target_dir = cargo_target_dir(root);
    let run = msl_test_binary_command(root, binaries, test_target)?;
    run_msl_cargo_setup_step(
        cargo_setup_steps,
        MslCargoSetupStepMetadata::new(
            source.label(),
            "run",
            "rumoca-test-msl",
            source.profile(),
            vec![MSL_FULL_TEST_FEATURE.to_string()],
            &target_dir,
        ),
        run,
    )
}

#[derive(Debug, Clone)]
struct MslCiEnvironment {
    root: std::path::PathBuf,
    results_dir: std::path::PathBuf,
    monitor_interval: Option<Duration>,
    clean_results: bool,
    github_actions: bool,
}

impl MslCiEnvironment {
    fn from_args(root: &Path, args: &VerifyMslParityArgs) -> Self {
        let results_dir = args
            .results_dir
            .clone()
            .unwrap_or_else(|| root.join("target/msl/results"));
        Self {
            root: root.to_path_buf(),
            results_dir,
            monitor_interval: (args.monitor_interval_secs > 0)
                .then(|| Duration::from_secs(args.monitor_interval_secs)),
            clean_results: args.clean_results,
            github_actions: std::env::var_os("GITHUB_ACTIONS").is_some(),
        }
    }

    fn print_notice(&self) {
        if !self.github_actions {
            return;
        }
        println!(
            "GitHub Actions note: workflow concurrency may cancel this job when a newer push or force-push reaches the same branch/PR, even if CPU, disk, and memory look healthy."
        );
    }

    fn clean_stale_results(&self) -> Result<()> {
        if !self.clean_results || !self.results_dir.is_dir() {
            return Ok(());
        }
        eprintln!(
            "Removing stale MSL results directory before run: {}",
            self.results_dir.display()
        );
        print_results_dir_summary("cleanup-start", &self.results_dir);
        clean_msl_results_dir(&self.results_dir).with_context(|| {
            format!(
                "failed to remove stale MSL results directory '{}'",
                self.results_dir.display()
            )
        })
    }
}

struct MslResultsCleanupGuard {
    results_dir: std::path::PathBuf,
    enabled: bool,
}

impl MslResultsCleanupGuard {
    fn new(results_dir: std::path::PathBuf, enabled: bool) -> Self {
        Self {
            results_dir,
            enabled,
        }
    }
}

impl Drop for MslResultsCleanupGuard {
    fn drop(&mut self) {
        if !self.enabled || !self.results_dir.is_dir() {
            return;
        }
        eprintln!(
            "Cleaning MSL results directory: {}",
            self.results_dir.display()
        );
        print_results_dir_summary("cleanup-before", &self.results_dir);
        if let Err(error) = clean_msl_results_dir(&self.results_dir) {
            eprintln!(
                "WARNING: failed to remove MSL results directory '{}': {error}",
                self.results_dir.display()
            );
            return;
        }
        eprintln!(
            "Removed MSL results directory: {}",
            self.results_dir.display()
        );
    }
}

struct MslResourceMonitor {
    config: MslCiEnvironment,
    stop: Option<mpsc::Sender<()>>,
    worker: Option<JoinHandle<()>>,
}

impl MslResourceMonitor {
    fn start(config: MslCiEnvironment) -> Self {
        print_resource_snapshot("initial", &config, true);
        let Some(interval) = config.monitor_interval else {
            return Self {
                config,
                stop: None,
                worker: None,
            };
        };

        let (stop, stop_receiver) = mpsc::channel();
        let config_for_worker = config.clone();
        let worker = thread::spawn(move || {
            run_resource_monitor_loop(stop_receiver, interval, config_for_worker);
        });
        Self {
            config,
            stop: Some(stop),
            worker: Some(worker),
        }
    }
}

impl Drop for MslResourceMonitor {
    fn drop(&mut self) {
        self.stop.take();
        if let Some(worker) = self.worker.take() {
            let _ = worker.join();
        }
        print_resource_snapshot("final", &self.config, true);
    }
}

fn run_resource_monitor_loop(
    stop: mpsc::Receiver<()>,
    interval: Duration,
    config: MslCiEnvironment,
) {
    let mut last_cpu_sample = Instant::now();
    let mut last_print: Option<Instant> = None;
    while let Err(RecvTimeoutError::Timeout) = stop.recv_timeout(interval) {
        // Throttle the (verbose) periodic snapshot to the floor, independent of
        // the wake interval, so a small `--monitor-interval-secs` does not spam.
        if last_print.is_some_and(|at| at.elapsed() < MSL_RESOURCE_PERIODIC_MIN_INTERVAL) {
            continue;
        }
        let include_cpu = last_cpu_sample.elapsed() >= MSL_RESOURCE_CPU_SAMPLE_INTERVAL;
        print_resource_snapshot("periodic", &config, include_cpu);
        last_print = Some(Instant::now());
        if include_cpu {
            last_cpu_sample = Instant::now();
        }
    }
}

fn print_resource_snapshot(phase: &str, config: &MslCiEnvironment, include_cpu: bool) {
    // Periodic snapshots fire on a timer for the whole (long) MSL gate, so keep
    // them to a compact memory/disk pulse; the full breakdown (per-result-entry
    // sizes, inode usage, host facts) is only emitted for the initial/final ones.
    let concise = phase == "periodic";
    eprintln!("== MSL Resource Snapshot ({phase}) ==");
    if !concise {
        log_command_output("date", "date", ["-Is"]);
        eprintln!("workspace_root={}", config.root.display());
        if let Some(interval) = config.monitor_interval {
            eprintln!("resource_monitor_interval_secs={}", interval.as_secs());
        }
        log_command_output("nproc", "nproc", std::iter::empty::<&str>());
    }
    log_command_output("free -h", "free", ["-h"]);
    log_command_output("df -h", "df", ["-h", ".", "/tmp"]);
    // `df` is the bounded disk-capacity monitor. Recursively walking the large
    // shared target trees here used to add minutes to otherwise focused gates.
    eprintln!(
        "target_msl_path={}",
        config.root.join("target/msl").display()
    );
    eprintln!("msl_results_path={}", config.results_dir.display());
    if !concise {
        log_command_output("uptime", "uptime", std::iter::empty::<&str>());
        log_command_output("df -ih", "df", ["-ih", ".", "/tmp"]);
        print_results_dir_summary("results-breakdown", &config.results_dir);
    }
    if !should_log_process_tables(config) {
        return;
    }
    log_top_processes("top-by-mem", "--sort=-%mem");
    if include_cpu {
        log_top_processes("top-by-cpu", "--sort=-%cpu");
    }
}

fn should_log_process_tables(config: &MslCiEnvironment) -> bool {
    !config.github_actions
}

fn print_results_dir_summary(label: &str, results_dir: &Path) {
    if !results_dir.is_dir() {
        return;
    }
    eprintln!("{label}:");
    let entries = match fs::read_dir(results_dir) {
        Ok(entries) => entries,
        Err(error) => {
            eprintln!("  failed to read '{}': {error}", results_dir.display());
            return;
        }
    };
    for entry in entries.flatten() {
        let path = entry.path();
        match entry.metadata() {
            Ok(metadata) if metadata.is_file() => {
                eprintln!("  file: {} bytes ({})", metadata.len(), path.display());
            }
            Ok(metadata) if metadata.is_dir() => {
                eprintln!("  dir: {}", path.display());
            }
            Ok(_) | Err(_) => eprintln!("  entry: {}", path.display()),
        }
    }
}

fn log_top_processes(label: &str, sort_flag: &str) {
    let output = Command::new("ps")
        .args(["-eo", "pid,ppid,%cpu,%mem,rss,vsz,etime,comm", sort_flag])
        .output();
    let Ok(output) = output else {
        return;
    };
    if !output.status.success() {
        return;
    }
    eprintln!("{label}:");
    for line in String::from_utf8_lossy(&output.stdout).lines().take(15) {
        eprintln!("  {line}");
    }
}

fn log_command_output<I, S>(label: &str, program: &str, args: I)
where
    I: IntoIterator<Item = S>,
    S: AsRef<OsStr>,
{
    let output = Command::new(program).args(args).output();
    let Ok(output) = output else {
        return;
    };
    if !output.status.success() {
        return;
    }
    let stdout = String::from_utf8_lossy(&output.stdout);
    if stdout.trim().is_empty() {
        return;
    }
    eprintln!("{label}:");
    for line in stdout.lines() {
        eprintln!("  {line}");
    }
}

/// Whether a checked-in manifest path names a location from a filesystem root.
///
/// `Path::is_absolute` cannot answer this for manifest data, because it
/// answers for the host: `/etc/passwd` is not absolute on Windows (it carries
/// no drive prefix) and `C:\Windows` is not absolute on Unix. Manifests are
/// host-independent data, so a rooted path must be refused the same way
/// everywhere rather than falling through to whichever diagnostic the running
/// platform happens to produce. Both rooted syntaxes are judged directly.
pub(crate) fn manifest_path_is_rooted(path: &str) -> bool {
    if path.starts_with('/') || path.starts_with('\\') {
        return true;
    }
    let mut chars = path.chars();
    matches!(
        (chars.next(), chars.next()),
        (Some(drive), Some(':')) if drive.is_ascii_alphabetic()
    )
}
