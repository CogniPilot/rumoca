//! The `cargo` argument lists of `cargo xtask coverage run`: the instrumented
//! test run and its full and summary reports.

use crate::{CoverageRunArgs, test_cmd};

/// The `cargo` argument lists of a coverage run for `args`: the clean of old
/// coverage artifacts (none with `--no-clean`), the instrumented test run
/// (`--no-report`, so its raw profiles can be checked before they are merged;
/// it cleans nothing itself), the full report, and the summary report. The
/// whole workspace runs when no package is selected, the feature-gated host
/// tests always, and the artifacts land under `target/llvm-cov`.
pub(crate) struct CoverageCargoArgs {
    pub(crate) clean: Option<Vec<String>>,
    pub(crate) test: Vec<String>,
    pub(crate) full_report: Vec<String>,
    pub(crate) summary_report: Vec<String>,
}

pub(crate) fn cargo_args(args: &CoverageRunArgs) -> CoverageCargoArgs {
    let package_args = package_args(&args.packages);
    let mut full_args = vec!["llvm-cov".to_string()];
    if args.packages.is_empty() {
        full_args.push("--workspace".to_string());
    }
    full_args.extend(["--tests".to_string(), "--no-report".to_string()]);
    full_args.extend(
        test_cmd::COVERAGE_TEST_FEATURES
            .iter()
            .map(ToString::to_string),
    );
    full_args.extend(package_args.clone());
    let clean = (!args.no_clean).then(|| {
        ["llvm-cov", "clean", "--workspace"]
            .map(ToString::to_string)
            .to_vec()
    });
    let report = |extra: &[&str], output: &str| {
        let mut report_args = vec![
            "llvm-cov".to_string(),
            "report".to_string(),
            "--json".to_string(),
        ];
        report_args.extend(extra.iter().map(ToString::to_string));
        report_args.extend(["--output-path".to_string(), output.to_string()]);
        report_args.extend(package_args.clone());
        report_args
    };
    CoverageCargoArgs {
        clean,
        test: full_args,
        full_report: report(&[], "target/llvm-cov/workspace-full.json"),
        summary_report: report(
            &["--summary-only"],
            "target/llvm-cov/workspace-summary.json",
        ),
    }
}

/// `--package` arguments for the selected workspace packages.
fn package_args(packages: &[String]) -> Vec<String> {
    packages
        .iter()
        .flat_map(|package| ["--package".to_string(), package.clone()])
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_workspace_run_enables_the_feature_gated_host_tests() {
        let args = cargo_args(&CoverageRunArgs {
            no_clean: false,
            packages: Vec::new(),
        });
        assert_eq!(
            args.clean.as_deref(),
            Some(
                ["llvm-cov", "clean", "--workspace"]
                    .map(String::from)
                    .as_slice()
            )
        );
        assert_eq!(
            args.test,
            [
                "llvm-cov",
                "--workspace",
                "--tests",
                "--no-report",
                "--features",
                "rumoca-bind-wasm/native-assignments,rumoca-bind-wasm/sim-rk45",
            ]
        );
        assert_eq!(
            args.full_report,
            [
                "llvm-cov",
                "report",
                "--json",
                "--output-path",
                "target/llvm-cov/workspace-full.json",
            ]
        );
        assert_eq!(
            args.summary_report.last().map(String::as_str),
            Some("target/llvm-cov/workspace-summary.json")
        );
    }

    #[test]
    fn a_package_run_selects_each_package_in_every_command_and_keeps_artifacts() {
        let args = cargo_args(&CoverageRunArgs {
            no_clean: true,
            packages: vec!["rumoca-core".to_string(), "xtask".to_string()],
        });
        assert!(!args.test.contains(&"--workspace".to_string()));
        // `--no-clean` skips the clean step; cargo llvm-cov refuses it beside
        // `--no-report`, which cleans nothing anyway.
        assert_eq!(args.clean, None);
        assert!(!args.test.contains(&"--no-clean".to_string()));
        let packages = ["--package", "rumoca-core", "--package", "xtask"];
        for list in [&args.test, &args.full_report, &args.summary_report] {
            assert!(list.windows(4).any(|window| window == packages), "{list:?}");
        }
    }
}
