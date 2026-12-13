use anyhow::Result;
use std::env;
use std::path::{Path, PathBuf};
use std::process::Command;

use crate::{docs_cmd, run_status};

pub(crate) fn run_workspace_fmt_check(root: &Path) -> Result<()> {
    run_cargo(root, &["fmt", "--all", "--", "--check"])
}

/// Fast, deterministic architecture/policy/budget gates, grouped so they can run
/// in `verify quick` without the full integration-test sweep. Covers the existing
/// hardening/policy test targets in the `rumoca` crate:
/// - `architecture_hardening_test` — crate layering, file-size, and the
///   RUMOCA_* env-var registry (a regression here means a new unregistered env
///   var: remove it or route debug output through `--trace`).
/// - `suite_gates` — the umbrella binary holding `spec_budget_test` (SPEC set
///   size / per-spec budgets), `code_size_budget_test` (SPEC_0021 source size
///   guard), and `history_policy_test` (git-history policy).
///
/// Both targets link no `rumoca` library, which is what keeps this gate fast.
/// Add new architecture/policy checks as members of `tests/suite_gates/main.rs` so
/// they're grouped in one fast gate rather than only discovered by the full
/// workspace test run.
pub(crate) fn run_architecture_gates(root: &Path) -> Result<()> {
    run_cargo(
        root,
        &[
            "test",
            "-p",
            "rumoca",
            "--test",
            "architecture_hardening_test",
            "--test",
            "suite_gates",
        ],
    )
}

pub(crate) fn run_workspace_clippy(root: &Path) -> Result<()> {
    let mut cmd = Command::new("cargo");
    cmd.arg("clippy")
        .arg("--workspace")
        .arg("--all-targets")
        .arg("--all-features")
        .arg("--")
        .arg("-D")
        .arg("warnings")
        .current_dir(root);

    if let Some(python) = resolve_python_for_pyo3() {
        cmd.env("PYO3_PYTHON", python);
    }

    run_status(cmd)
}

pub(crate) fn run_workspace_docs(root: &Path) -> Result<()> {
    docs_cmd::check(root)
}

/// The two binding crates are excluded from the workspace test lane: they
/// need special targets (wasm32 / a Python interpreter) and are covered by the
/// dedicated playground/python jobs. This is the single source of truth shared
/// by the plain-`cargo test`, doctest, and nextest-shard paths so the three
/// can never drift apart.
pub(crate) const WORKSPACE_TEST_EXCLUDES: &[&str] = &[
    "--exclude",
    "rumoca-bind-python",
    "--exclude",
    "rumoca-bind-wasm",
];

/// Required Cargo-feature-selected regressions that plain workspace defaults
/// do not discover. CI stages the pinned MSL cache before this command.
pub(crate) const WORKSPACE_TEST_FEATURES: &[&str] = &["--features", "rumoca/msl-sim-tests"];

/// Host-run tests a crate keeps behind a Cargo feature so its default
/// (wasm32) package build stays lean: the native-program and rk45 simulation
/// paths of the `full-web` build (sim-rk45 carries the simulation, prebuilt
/// session and numerics rows, several of which compile the guide's models
/// against the pinned libraries). The coverage lane runs the whole workspace
/// without the binding excludes, so it is where these execute in CI.
pub(crate) const COVERAGE_TEST_FEATURES: &[&str] = &[
    "--features",
    "rumoca-bind-wasm/native-assignments,rumoca-bind-wasm/sim-rk45",
];

/// Unit + integration tests under nextest, then doctests. nextest schedules
/// individual tests across every core in isolated processes; plain
/// `cargo test` runs one binary at a time, so suites that serialize on an
/// in-process lock (LSP server tests, singleton sessions) collapse the whole
/// lane to one busy core. Measured on the 2026-07-30 tree: 4,831 tests in
/// 32.7s under nextest versus a many-minute serialized tail under libtest.
///
/// The feature-gated suites this OS runs (the example smoke tests everywhere;
/// on Linux also the heavy Solve regressions and the MSL harness unit tests)
/// are folded into this one nextest build: their features are test-only
/// markers, so the test profile compiles once instead of once per feature set.
pub(crate) fn run_workspace_tests(root: &Path) -> Result<()> {
    crate::modelica_dependency_cache::ensure_example_libraries(root, false)?;
    let features = combined_test_features(cfg!(target_os = "linux"));
    let mut args = vec!["nextest", "run", "--workspace"];
    args.extend_from_slice(WORKSPACE_TEST_EXCLUDES);
    args.extend_from_slice(&["--features", &features, "-E", MSL_SWEEP_DRIVERS_EXCLUDED]);
    run_cargo(root, &args)?;
    run_workspace_doctests(root)
}

/// The Cargo features of the one workspace test build: the workspace's own
/// feature-selected regressions, the example smoke tests, and on Linux the
/// heavy Solve regressions and the MSL harness unit tests. Each is an empty
/// marker that only enables test targets or tests, never library code.
pub(crate) fn combined_test_features(linux: bool) -> String {
    let mut features = vec!["rumoca/msl-sim-tests", "rumoca/examples-smoke-tests"];
    if linux {
        features.extend(["rumoca/heavy-solve-tests", "rumoca-test-msl/msl-full-test"]);
    }
    features.join(",")
}

/// The two MSL harness tests that are the MSL sweep itself, not unit tests;
/// the MSL jobs run them. Every other test of the build runs.
pub(crate) const MSL_SWEEP_DRIVERS_EXCLUDED: &str = "not (test(=balance_pipeline::balance_pipeline_core::test_msl_all) \
     | test(=balance_pipeline::balance_pipeline_merge::test_msl_merge_and_gate))";

/// The `rumoca-test-msl` harness unit tests that need no MSL cache: the
/// checked quality baseline, the quality gate and its migrations, the
/// selection, merge, and reporting helpers. They read only checked-in inputs,
/// never the ambient `target/msl/parity-config.json` of an earlier sweep; the
/// two cohort drivers they skip are the MSL sweep itself. The library tests
/// (band table, PR comment, speed report) run with the workspace.
pub(crate) const MSL_HARNESS_UNIT_TEST_ARGS: &[&str] = &[
    "test",
    "-p",
    "rumoca-test-msl",
    "--features",
    "msl-full-test",
    "--test",
    "msl_tests",
    "--",
    "--skip",
    "balance_pipeline::balance_pipeline_core::test_msl_all",
    "--skip",
    "balance_pipeline::balance_pipeline_merge::test_msl_merge_and_gate",
];

/// Doctests only. `cargo nextest` cannot run doctests, so the sharded CI lane
/// pairs its nextest partitions with exactly one invocation of this to preserve
/// the doctest coverage that plain `cargo test --workspace` provided.
pub(crate) fn run_workspace_doctests(root: &Path) -> Result<()> {
    let mut args = vec!["test", "--doc", "--workspace", "--verbose"];
    args.extend_from_slice(WORKSPACE_TEST_EXCLUDES);
    args.extend_from_slice(WORKSPACE_TEST_FEATURES);
    run_cargo(root, &args)
}

/// Run the workspace unit + integration tests under `cargo nextest`, sharded by
/// `--partition count:<partition>` (e.g. "1/4"). Excludes mirror
/// [`run_workspace_tests`]. Doctests are NOT included (nextest skips them) and
/// must be run separately via [`run_workspace_doctests`].
pub(crate) fn run_workspace_nextest_partition(root: &Path, partition: &str) -> Result<()> {
    let partition_arg = format!("count:{partition}");
    let mut args = vec!["nextest", "run", "--workspace", "--verbose"];
    args.extend_from_slice(WORKSPACE_TEST_EXCLUDES);
    args.extend_from_slice(WORKSPACE_TEST_FEATURES);
    args.push("--partition");
    args.push(&partition_arg);
    run_cargo(root, &args)
}

/// CLI options for `verify workspace`, co-located with the workspace-test
/// runners they dispatch to. With no flags this runs the full workspace suite
/// (unit + integration under nextest, then doctests), preserving exactly the
/// coverage plain `cargo test --workspace` provided. The flags let CI split
/// that lane across parallel shards without duplicating the load-bearing
/// crate-exclude list in YAML.
#[derive(Debug, clap::Args, Clone, PartialEq, Eq)]
pub(crate) struct WorkspaceArgs {
    /// Run only the unit + integration tests in this `count:M/N` nextest shard
    /// (e.g. `--nextest-partition 1/4`). Doctests are excluded (nextest skips
    /// them); pair with a single `--doc` run to keep doctest coverage.
    #[arg(long, value_name = "M/N", conflicts_with = "doc")]
    nextest_partition: Option<String>,
    /// Run only the workspace doctests (`cargo test --doc`).
    #[arg(long)]
    doc: bool,
}

impl WorkspaceArgs {
    /// Dispatch to the doctest-only, nextest-shard, or full-workspace path.
    pub(crate) fn run(&self, root: &Path) -> Result<()> {
        if self.doc {
            run_workspace_doctests(root)
        } else if let Some(partition) = self.nextest_partition.as_deref() {
            run_workspace_nextest_partition(root, partition)
        } else {
            run_workspace_tests(root)
        }
    }
}

pub(crate) fn run_workspace_binary_build(root: &Path) -> Result<()> {
    run_cargo(
        root,
        &[
            "build",
            "--verbose",
            "--bin",
            "rumoca",
            "--bin",
            "rumoca-lsp",
        ],
    )
}

fn run_cargo(root: &Path, args: &[&str]) -> Result<()> {
    let mut cmd = Command::new("cargo");
    cmd.args(args).current_dir(root);
    run_status(cmd)
}

fn resolve_python_for_pyo3() -> Option<PathBuf> {
    if let Some(from_env) = env::var_os("PYO3_PYTHON") {
        let path = PathBuf::from(from_env);
        if path.is_file() {
            return Some(path);
        }
    }

    resolve_from_path("python3").or_else(|| resolve_from_path("python"))
}

fn resolve_from_path(bin: &str) -> Option<PathBuf> {
    let path_var = env::var_os("PATH")?;
    for dir in env::split_paths(&path_var) {
        let candidate = dir.join(bin);
        if candidate.is_file() {
            return Some(candidate);
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    /// One build carries every test-only feature marker: the MSL simulation
    /// and example smoke markers everywhere, plus the heavy Solve and MSL
    /// harness markers on Linux, where those jobs run.
    #[test]
    fn the_combined_build_carries_each_test_feature_once() {
        assert_eq!(
            combined_test_features(false),
            "rumoca/msl-sim-tests,rumoca/examples-smoke-tests"
        );
        assert_eq!(
            combined_test_features(true),
            "rumoca/msl-sim-tests,rumoca/examples-smoke-tests,\
             rumoca/heavy-solve-tests,rumoca-test-msl/msl-full-test"
        );
    }
}
