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
pub(crate) fn run_workspace_tests(root: &Path, timings: bool) -> Result<()> {
    run_workspace_nextest(root, None, timings)?;
    run_workspace_doctests(root)
}

/// The nextest part of [`run_workspace_tests`]: every test, or one
/// partition. With `timings`, Cargo also writes its build report; the build
/// and the tests are the same.
fn run_workspace_nextest(root: &Path, partition: Option<&str>, timings: bool) -> Result<()> {
    crate::modelica_dependency_cache::ensure_example_libraries(root, false)?;
    let mut args = workspace_nextest_args(cfg!(target_os = "linux"), partition);
    if timings {
        args.push("--timings".to_string());
    }
    run_cargo(root, &args.iter().map(String::as_str).collect::<Vec<_>>())
}

/// The `cargo nextest` arguments of the one workspace test build's unit and
/// integration tests, all of them or one `count:M/N` partition: the same
/// crates, features and MSL-sweep filter either way, so a partitioned run
/// tests exactly a part of what the whole run tests.
fn workspace_nextest_args(linux: bool, partition: Option<&str>) -> Vec<String> {
    let mut args = vec!["nextest".to_string(), "run".to_string()];
    args.extend(workspace_test_selection(linux));
    args.extend(["-E".to_string(), MSL_SWEEP_DRIVERS_EXCLUDED.to_string()]);
    if let Some(partition) = partition {
        args.extend(["--partition".to_string(), format!("count:{partition}")]);
    }
    args
}

/// The crates and features of the one workspace test build, shared by its
/// nextest run and its doctests so both compile the same feature set.
fn workspace_test_selection(linux: bool) -> Vec<String> {
    let mut args = vec!["--workspace".to_string()];
    args.extend(WORKSPACE_TEST_EXCLUDES.iter().map(|arg| arg.to_string()));
    args.extend(["--features".to_string(), combined_test_features(linux)]);
    args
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
    let mut args = vec![
        "test".to_string(),
        "--doc".to_string(),
        "--verbose".to_string(),
    ];
    args.extend(workspace_test_selection(cfg!(target_os = "linux")));
    run_cargo(root, &args.iter().map(String::as_str).collect::<Vec<_>>())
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
    /// Have Cargo report how long each crate of the test build took, in
    /// `cargo-timings` under the target directory.
    #[arg(long, conflicts_with = "doc")]
    timings: bool,
}

impl WorkspaceArgs {
    /// Dispatch to the doctest-only, nextest-shard, or full-workspace path.
    pub(crate) fn run(&self, root: &Path) -> Result<()> {
        if self.doc {
            run_workspace_doctests(root)
        } else if let Some(partition) = self.nextest_partition.as_deref() {
            run_workspace_nextest(root, Some(partition), self.timings)
        } else {
            run_workspace_tests(root, self.timings)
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

    /// A partition runs the whole run's crates, features and MSL-sweep filter,
    /// and only adds which part it is.
    #[test]
    fn a_partition_selects_a_part_of_the_whole_run() {
        for linux in [false, true] {
            let whole = workspace_nextest_args(linux, None);
            let part = workspace_nextest_args(linux, Some("2/4"));
            assert_eq!(part[..whole.len()], whole[..]);
            assert_eq!(part[whole.len()..], ["--partition", "count:2/4"]);
            let selection = workspace_test_selection(linux);
            assert!(whole.windows(selection.len()).any(|args| args == selection));
            assert!(whole.contains(&MSL_SWEEP_DRIVERS_EXCLUDED.to_string()));
        }
    }
}
