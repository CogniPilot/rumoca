use super::*;
use clap::Parser;

#[derive(Debug, Parser)]
struct Harness {
    #[command(flatten)]
    args: CoverageGateArgs,
}

fn parse(flags: &[&str]) -> Result<CoverageGateArgs, clap::Error> {
    Harness::try_parse_from(std::iter::once("gate").chain(flags.iter().copied()))
        .map(|harness| harness.args)
}

fn function(file: &str, line: u64, name: &str) -> ZeroExecutionFunction {
    ZeroExecutionFunction {
        file: file.to_string(),
        line,
        name: name.to_string(),
        package: "alpha".to_string(),
    }
}

const TWO_FILE_DIFF: &str = "\
diff --git a/crates/alpha/src/lib.rs b/crates/alpha/src/lib.rs
index 1111111..2222222 100644
--- a/crates/alpha/src/lib.rs
+++ b/crates/alpha/src/lib.rs
@@ -3,0 +4,3 @@ fn kept() {
+fn added() {
+++ b/not/a/header.rs
+}
@@ -20,2 +22,0 @@ fn other() {
@@ -40 +40 @@ fn edited() {
-    old();
+    new();
diff --git a/crates/alpha/src/gone.rs b/crates/alpha/src/gone.rs
deleted file mode 100644
--- a/crates/alpha/src/gone.rs
+++ /dev/null
@@ -1,2 +0,0 @@
-#[cfg_attr(coverage_nightly, coverage(off))]
-fn gone() {}
diff --git a/crates/beta/src/new.rs b/crates/beta/src/new.rs
new file mode 100644
--- /dev/null
+++ b/crates/beta/src/new.rs
@@ -0,0 +1,5 @@
+fn fresh() {}
+#[cfg_attr(coverage_nightly, coverage(off))]
+fn exempt() {}
";

#[test]
fn added_lines_come_from_new_side_hunks_only() {
    let added = parse_changed_code(TWO_FILE_DIFF);
    assert_eq!(
        added,
        AddedLines::from([
            (
                "crates/alpha/src/lib.rs".to_string(),
                vec![(4, 6), (40, 40)]
            ),
            ("crates/beta/src/new.rs".to_string(), vec![(1, 5)]),
        ]),
        "a deletion-only hunk, a deleted file, and an added line reading `++ b/...` add nothing"
    );
    assert_eq!(parse_changed_code(""), AddedLines::new());
    assert_eq!(added_range("-1,2 +7,0 @@"), None);
    assert_eq!(
        added_range("-1,2 +0,0 @@"),
        None,
        "emptying a file adds nothing"
    );
    assert_eq!(added_range("-1 +9 @@ fn x"), Some((9, 9)));
    assert_eq!(
        added_range("-1 +x,2 @@"),
        None,
        "a malformed header adds nothing"
    );
    assert_eq!(added_range("-1 @@"), None);
}

#[test]
fn closures_are_recognized_in_both_demangling_schemes() {
    assert!(is_closure("alpha::run::{closure#0}"));
    assert!(is_closure("alpha::run::{{closure}}"));
    assert!(!is_closure("alpha::run"));
    assert!(!is_closure("<alpha::Thing as core::fmt::Display>::fmt"));
}

#[test]
fn only_new_named_functions_without_executions_fail() {
    let functions = vec![
        function("crates/alpha/src/lib.rs", 50, "alpha::untouched"),
        function("crates/alpha/src/lib.rs", 5, "alpha::added::{closure#0}"),
        function("crates/beta/src/new.rs", 1, "beta::fresh"),
        function("crates/alpha/src/lib.rs", 4, "alpha::added"),
        function("crates/alpha/src/lib.rs", 4, "alpha::added"),
        function("crates/gamma/src/lib.rs", 4, "gamma::elsewhere"),
    ];
    let untested = new_functions_without_executions(&functions, &parse_changed_code(TWO_FILE_DIFF));
    assert_eq!(
        untested,
        [&functions[3], &functions[2]],
        "sorted by file and line, deduplicated, closures and untouched code excluded"
    );
}

#[test]
fn the_line_coverage_check_allows_only_the_configured_drop() {
    let baseline = WorkspaceLineCoverage {
        percent: 80.0,
        covered: 80,
        total: 100,
    };
    let at = |percent| {
        Some(WorkspaceLineCoverage {
            percent,
            covered: 0,
            total: 100,
        })
    };
    assert_eq!(
        compare_workspace_line_coverage(baseline, at(79.8), 0.25),
        None
    );
    let failure = compare_workspace_line_coverage(baseline, at(79.7), 0.25).expect("fails");
    assert!(failure.contains("current=79.70%"), "{failure}");
    assert!(compare_workspace_line_coverage(baseline, None, 0.25).is_some());
    assert!(render_line_coverage(baseline, at(81.0), 0.25).contains("| 80.00 | 81.00 | +1.00 |"));
    let missing = render_line_coverage(baseline, None, 0.25);
    assert!(missing.contains("| missing | n/a |") && missing.contains("FAIL"));
}

#[test]
fn the_cli_requires_a_change_source_and_rejects_the_retired_ratchets() {
    let since = parse(&["--changed-since", "origin/main"]).expect("parses");
    assert_eq!(since.changed_since.as_deref(), Some("origin/main"));
    assert!(!since.promote_baseline);
    assert_eq!(since.allowed_workspace_line_coverage_drop, 0.25);
    let diff = parse(&["--changed-diff", "change.diff", "--report-file", "r.md"]).expect("parses");
    assert_eq!(diff.changed_diff, Some(PathBuf::from("change.diff")));
    assert_eq!(diff.report_file, Some(PathBuf::from("r.md")));
    assert!(
        parse(&["--promote-baseline"])
            .expect("parses")
            .promote_baseline
    );

    assert!(parse(&[]).is_err(), "the gate needs the change it judges");
    assert!(parse(&["--changed-since", "a", "--changed-diff", "b"]).is_err());
    assert!(parse(&["--promote-baseline", "--changed-since", "a"]).is_err());
    for retired in [
        "--enforce-trim-regressions",
        "--allowed-zero-count-growth=2",
        "--allowed-dead-likely-growth=2",
        "--allowed-total-candidate-growth=2",
        "--allowed-needs-targeted-test-growth=2",
        "--package=alpha",
    ] {
        assert!(
            parse(&["--changed-since", "a", retired]).is_err(),
            "{retired} is retired"
        );
    }
}

/// A coverage output directory holding trim candidates, a line summary at
/// `percent`, and a baseline at 80%.
fn coverage_fixture(dir: &Path, candidates: &str, percent: f64) {
    fs::write(
        dir.join("Cargo.toml"),
        "[workspace]\nmembers=[\"crates/alpha\",\"crates/beta\"]\n",
    )
    .unwrap();
    for name in ["alpha", "beta"] {
        let folder = dir.join("crates").join(name);
        fs::create_dir_all(folder.join("src")).unwrap();
        fs::write(
            folder.join("Cargo.toml"),
            format!("[package]\nname='{name}'\nversion='1.0.0'\nedition='2024'\n"),
        )
        .unwrap();
        if name == "beta" {
            fs::write(folder.join("src/lib.rs"), "").unwrap();
        }
    }
    let output = dir.join("target/llvm-cov");
    fs::create_dir_all(&output).unwrap();
    fs::write(output.join("trim-candidates.json"), candidates).unwrap();
    let summary = serde_json::json!({
        "data": [{"totals": {"lines": {"covered": (percent * 100.0).round() as u64, "count": 10_000, "percent": percent}}}]
    });
    fs::write(output.join(DEFAULT_SUMMARY_FILE_NAME), summary.to_string()).unwrap();
    // Source-side inventory is independent of zero-count trim candidates.
    // A fixture without an instrumented record cannot claim a new function ran.
    let source = dir.join("crates/alpha/src/lib.rs");
    if !source.exists() {
        fs::create_dir_all(source.parent().unwrap()).unwrap();
        fs::write(source, "\n\n\nfn added() {}\n// closure fixture\n").unwrap();
    }
    let beta = dir.join("crates/beta/src/new.rs");
    fs::create_dir_all(beta.parent().unwrap()).unwrap();
    fs::write(beta, "fn fresh() {}\n#[cfg_attr(coverage_nightly, coverage(off))]\n/// Coverage exemption: host effect, fixture test job.\nfn exempt() {}\n").unwrap();
    use sha2::{Digest, Sha256};
    let scope = source_inventory::Scope {
        feature_args: vec![],
        host: "x86_64-unknown-linux-gnu".into(),
        source_commit: None,
        full_workspace: true,
        runbook_sha256: String::new(),
        cfg: vec![],
        packages: BTreeMap::from([
            ("crates/alpha".into(), vec![]),
            ("crates/beta".into(), vec![]),
        ]),
        full_sha256: String::new(),
        summary_sha256: format!("{:x}", Sha256::digest(summary.to_string().as_bytes())),
    };
    let mut measurements = vec![source_inventory::Measurement {
        file: "crates/beta/src/new.rs".into(),
        line: 1,
        column: 1,
        symbol: "beta::fresh".into(),
        executions: 1,
    }];
    if let Ok(payload) = serde_json::from_str::<Value>(candidates)
        && let Some(rows) = payload["candidates"].as_array()
    {
        for row in rows {
            if let (Some(file), Some(line), Some(symbol)) = (
                row["file"].as_str(),
                row["line"].as_u64(),
                row["demangled_function"].as_str(),
            ) {
                measurements.push(source_inventory::Measurement {
                    file: file.into(),
                    line: line as usize,
                    column: 1,
                    symbol: symbol.into(),
                    executions: 0,
                });
            }
        }
    }
    let evidence = source_inventory::Inventory {
        scope,
        measurements,
    };
    fs::write(
        output.join("coverage-instrumentation.json"),
        serde_json::to_vec(&evidence).unwrap(),
    )
    .unwrap();

    let baseline = serde_json::json!({
        "generated_by": GENERATED_BY,
        "generated_at_unix_secs": 0,
        "source_candidates_file": "target/llvm-cov/trim-candidates.json",
        "workspace_line_coverage_percent": 80.0,
        "workspace_lines_covered": 8,
        "workspace_lines_total": 10
    });
    let baseline_path = dir.join(DEFAULT_BASELINE_FILE_REL);
    fs::create_dir_all(baseline_path.parent().unwrap()).unwrap();
    fs::write(baseline_path, baseline.to_string()).unwrap();
}

const CANDIDATES: &str = r#"{"candidates": [
  {"package": "alpha", "file": "crates/alpha/src/lib.rs", "line": 4, "demangled_function": "alpha::added"},
  {"package": "alpha", "file": "crates/alpha/src/lib.rs", "line": 5, "demangled_function": "alpha::added::{closure#0}"},
  {"package": "alpha", "file": "crates/alpha/src/lib.rs", "line": 90, "demangled_function": "alpha::old"}
]}"#;

fn run_with_diff(dir: &Path, diff: &str) -> Result<()> {
    fs::write(dir.join("change.diff"), diff).unwrap();
    run(dir, &parse(&["--changed-diff", "change.diff"]).unwrap())
}

#[test]
fn coverage_report_uses_source_spans_even_when_only_an_attribute_changes() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    coverage_fixture(root, r#"{"candidates":[]}"#, 80.0);
    let source = r##"#![cfg_attr(coverage_nightly, feature(coverage_attribute))]
/// The exemption, `#[cfg_attr(coverage_nightly, coverage(off))]`.
const MARKER: &str = "coverage(off)";
const RAW: &str = r#"
+#[cfg_attr(coverage_nightly, coverage(off))]
#[cfg_attr(coverage_nightly, coverage(off))]
"#;
const TEXT: &str = "#[cfg_attr(coverage_nightly, coverage(off))]";
#[inline] #[cfg_attr(
    coverage_nightly,
    coverage(off)
)]
fn kept() {}
#[cfg_attr(unix, cfg_attr(coverage_nightly, coverage(off)))]
fn conditional() {}
macro_rules! m { () => {
    #[cfg_attr( coverage_nightly , coverage(off) )]
    fn generated() {}
} }
"##;
    fs::write(root.join("crates/alpha/src/lib.rs"), source).unwrap();
    let diff = "diff --git a/x b/x\n+++ b/crates/alpha/src/lib.rs\n@@ -1 +1,8 @@\n@@ -10 +10,2 @@\n@@ -14 +14 @@\n@@ -17 +17 @@\n";
    run_with_diff(root, diff).unwrap();
    let report = fs::read_to_string(root.join(DEFAULT_REPORT_FILE_REL)).unwrap();
    let expected = render_exemptions(&[
        "crates/alpha/src/lib.rs:9".into(),
        "crates/alpha/src/lib.rs:17".into(),
    ]);
    assert!(report.contains(&expected), "{report}");
}

#[test]
fn nested_cfg_attr_cannot_exempt_a_new_unmeasured_function() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    coverage_fixture(root, CANDIDATES, 80.0);
    fs::write(root.join("crates/alpha/src/lib.rs"),
        "/// Coverage exemption: host effect, fixture test job.\n#[cfg_attr(unix, cfg_attr(coverage_nightly, coverage(off)))]\nfn conditional() {}\n"
    ).unwrap();
    let diff = "diff --git a/x b/x\n+++ b/crates/alpha/src/lib.rs\n@@ -0,0 +1,3 @@\n";
    let error = run_with_diff(root, diff).expect_err("conditional marker grants no exemption");
    assert!(error.to_string().contains("lack execution evidence"));
    let report = fs::read_to_string(root.join(DEFAULT_REPORT_FILE_REL)).unwrap();
    assert!(report.contains("ConditionalUninstrumented"));
    assert!(report.contains(&render_exemptions(&[])));
}

#[test]
fn the_gate_fails_on_a_new_untested_function_and_reports_it() {
    let dir = tempfile::tempdir().unwrap();
    coverage_fixture(dir.path(), CANDIDATES, 80.0);
    let error = run_with_diff(dir.path(), TWO_FILE_DIFF).expect_err("new untested function");
    let message = error.to_string();
    assert!(message.contains("1 new function(s)"), "{message}");
    assert!(
        message.contains("crates/alpha/src/lib.rs:4 alpha::added"),
        "{message}"
    );
    assert!(!message.contains("line coverage"), "{message}");
    let report = fs::read_to_string(dir.path().join(DEFAULT_REPORT_FILE_REL)).unwrap();
    assert!(report.contains("| `crates/alpha/src/lib.rs:4` | `alpha::added` |"));
    assert!(
        report.contains("- `crates/beta/src/new.rs:2`\n"),
        "the reviewer sees every exemption the change adds: {report}"
    );
    assert!(
        report.contains("| `alpha` | 2 | 1 |"),
        "informational counts: {report}"
    );
}

#[test]
fn the_gate_passes_when_the_change_adds_no_untested_function() {
    let dir = tempfile::tempdir().unwrap();
    coverage_fixture(dir.path(), CANDIDATES, 80.0);
    // The change touches only line 5, which holds a closure.
    let diff = "diff --git a/x b/x\n+++ b/crates/alpha/src/lib.rs\n@@ -5 +5 @@\n";
    run_with_diff(dir.path(), diff).expect("closures and old code do not fail the gate");
    let report = fs::read_to_string(dir.path().join(DEFAULT_REPORT_FILE_REL)).unwrap();
    assert!(report.contains("| _none_ | - |"));
    assert!(report.contains("## Coverage exemptions the change adds\n\n"));
    assert!(report.contains("- _none_\n"));
}

#[test]
fn the_gate_fails_on_a_line_coverage_drop_and_on_bad_inputs() {
    let dir = tempfile::tempdir().unwrap();
    coverage_fixture(dir.path(), CANDIDATES, 70.0);
    let error = run_with_diff(dir.path(), "").expect_err("line coverage dropped");
    assert!(
        error
            .to_string()
            .contains("workspace line coverage regressed")
    );

    coverage_fixture(dir.path(), r#"{"candidates": [{"file": "x.rs"}]}"#, 80.0);
    let error = run_with_diff(dir.path(), "").expect_err("malformed candidate");
    assert!(
        error.to_string().contains("has a candidate without"),
        "{error}"
    );
    coverage_fixture(dir.path(), "{}", 80.0);
    let error = run_with_diff(dir.path(), "").expect_err("no candidates array");
    assert!(error.to_string().contains("no candidates array"), "{error}");

    coverage_fixture(dir.path(), CANDIDATES, 80.0);
    let error = run(
        dir.path(),
        &parse(&["--changed-diff", "absent.diff"]).unwrap(),
    )
    .expect_err("missing diff");
    assert!(error.to_string().contains("absent.diff"), "{error}");
    let mut no_change = parse(&["--promote-baseline"]).unwrap();
    no_change.promote_baseline = false;
    let error = run(dir.path(), &no_change).expect_err("no change source");
    assert!(error.to_string().contains("--changed-since"), "{error}");

    fs::remove_file(dir.path().join(DEFAULT_BASELINE_FILE_REL)).unwrap();
    let error = run_with_diff(dir.path(), "").expect_err("missing baseline");
    assert!(error.to_string().contains("--promote-baseline"), "{error}");
    let empty = tempfile::tempdir().unwrap();
    let error = run_with_diff(empty.path(), "").expect_err("missing candidates");
    assert!(error.to_string().contains("coverage report"), "{error}");
}

fn promotion_fixture(
    root: &Path,
    output: &Path,
    inventory: &mut source_inventory::Inventory,
) -> String {
    fs::write(root.join("Cargo.toml"),"[workspace]\nresolver='2'\nmembers=['crates/alpha','crates/beta','crates/rumoca-bind-wasm']\n").unwrap();
    for name in ["alpha", "beta", "rumoca-bind-wasm"] {
        let folder = root.join("crates").join(name);
        fs::create_dir_all(folder.join("src")).unwrap();
        fs::write(folder.join("Cargo.toml"),format!("[package]\nname='{name}'\nversion='1.0.0'\nedition='2024'\n[features]\nnative-assignments=[]\nsim-rk45=[]\n")).unwrap();
        if name != "alpha" {
            fs::write(folder.join("src/lib.rs"), "").unwrap();
        }
    }
    assert!(
        Command::new("cargo")
            .args(["generate-lockfile", "--offline"])
            .current_dir(root)
            .status()
            .unwrap()
            .success()
    );
    git(root, &["init", "-q", "-b", "main"]);
    git(root, &["add", "Cargo.toml", "Cargo.lock", "crates"]);
    git(root, &["commit", "-qm", "coverage fixture"]);
    let mut revision = xtask::git_at(root);
    revision.args(["rev-parse", "HEAD"]);
    let commit = crate::run_capture(revision).unwrap().trim().to_owned();
    let invocation = crate::coverage_run_cmd::cargo_args(&crate::CoverageRunArgs {
        packages: vec![],
        no_clean: false,
        timings: true,
    });
    let commands = invocation
        .clean
        .iter()
        .chain([
            &invocation.test,
            &invocation.full_report,
            &invocation.summary_report,
        ])
        .map(|args| format!("cargo {}", args.join(" ")))
        .collect::<Vec<_>>()
        .join("\n");
    fs::write(output.join("coverage-commands.txt"), commands).unwrap();
    inventory.scope.runbook_sha256 =
        source_inventory::digest(&output.join("coverage-commands.txt")).unwrap();
    inventory.scope.cfg = vec!["unix".into()];
    inventory.scope.feature_args = crate::test_cmd::COVERAGE_TEST_FEATURES
        .iter()
        .map(ToString::to_string)
        .collect();
    inventory.scope.full_sha256 = "1".repeat(64);
    inventory.scope.packages.insert(
        "crates/rumoca-bind-wasm".into(),
        vec!["native-assignments".into(), "sim-rk45".into()],
    );
    inventory.scope.source_commit = Some(commit.clone());
    let file = output.join("trim-candidates.json");
    let mut candidates = read_json(&file).unwrap();
    candidates["packages"] =
        serde_json::json!([{"package":"alpha"},{"package":"beta"},{"package":"rumoca-bind-wasm"}]);
    fs::write(file, candidates.to_string()).unwrap();
    commit
}

#[test]
fn release_profile_checks_the_measured_checkout_without_promoting_it() {
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    coverage_fixture(root, CANDIDATES, 82.5);
    let output = root.join("target/llvm-cov");
    let path = output.join("coverage-instrumentation.json");
    let mut inventory: source_inventory::Inventory =
        serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
    let commit = promotion_fixture(root, &output, &mut inventory);
    let bytes = serde_json::to_vec(&inventory).unwrap();
    fs::write(&path, &bytes).unwrap();
    let baseline = root.join(DEFAULT_BASELINE_FILE_REL);
    let original = fs::read(&baseline).unwrap();

    verify_profile(root, &output, &commit).expect("a complete release profile needs no promotion");
    let mismatch = verify_profile(root, &output, &"0".repeat(40)).unwrap_err();
    assert!(
        mismatch
            .to_string()
            .contains("instrumentation source mismatch")
    );
    assert_eq!(fs::read(&path).unwrap(), bytes);

    inventory.scope.feature_args = vec!["--all-features".into()];
    fs::write(&path, serde_json::to_vec(&inventory).unwrap()).unwrap();
    let error = verify_profile(root, &output, &commit).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("coverage profile evidence incomplete")
    );
    assert_eq!(fs::read(baseline).unwrap(), original);
    assert!(!output.join("coverage-ci-receipt.json").exists());
}

#[test]
fn promotion_records_only_the_workspace_line_coverage() {
    let dir = tempfile::tempdir().unwrap();
    coverage_fixture(dir.path(), CANDIDATES, 82.5);
    assert!(run(dir.path(), &parse(&["--promote-baseline"]).unwrap()).is_err());
    let output = dir.path().join("target/llvm-cov");
    let path = output.join("coverage-instrumentation.json");
    let mut inventory: source_inventory::Inventory =
        serde_json::from_slice(&fs::read(&path).unwrap()).unwrap();
    let commit = promotion_fixture(dir.path(), &output, &mut inventory);
    fs::write(&path, serde_json::to_vec(&inventory).unwrap()).unwrap();
    let receipt = serde_json::json!({
        "schema": 1, "source_commit": commit, "run_id": "123", "run_attempt": "1",
        "event": "push", "ref": "refs/heads/main", "success": true, "full_workspace": true,
        "candidate_sha256": source_inventory::digest(&output.join("trim-candidates.json")).unwrap(),
        "summary_sha256": source_inventory::digest(&output.join(DEFAULT_SUMMARY_FILE_NAME)).unwrap(),
        "instrumentation_sha256": source_inventory::digest(&path).unwrap(),
    });
    fs::write(output.join("coverage-ci-receipt.json"), receipt.to_string()).unwrap();
    run(dir.path(), &parse(&["--promote-baseline"]).unwrap())
        .expect("promotes verified CI fixture");
    let baseline = load_baseline(&dir.path().join(DEFAULT_BASELINE_FILE_REL)).unwrap();
    assert_eq!(baseline.workspace_line_coverage_percent, 82.5);
    assert_eq!(
        (
            baseline.workspace_lines_covered,
            baseline.workspace_lines_total
        ),
        (8250, 10000)
    );
    let raw = fs::read_to_string(dir.path().join(DEFAULT_BASELINE_FILE_REL)).unwrap();
    assert!(!raw.contains("packages"), "{raw}");

    fs::remove_file(
        dir.path()
            .join("target/llvm-cov")
            .join(DEFAULT_SUMMARY_FILE_NAME),
    )
    .unwrap();
    let error =
        run(dir.path(), &parse(&["--promote-baseline"]).unwrap()).expect_err("nothing to promote");
    assert!(
        error.to_string().contains("no workspace line coverage"),
        "{error}"
    );
}

fn git(repo: &Path, args: &[&str]) {
    let status = Command::new("git")
        .args([
            "-c",
            "user.name=Gate",
            "-c",
            "user.email=gate@fixture.invalid",
        ])
        .arg("-C")
        .arg(repo)
        .args(args)
        .status()
        .expect("git runs");
    assert!(status.success(), "git {args:?}");
}

#[test]
fn changed_since_diffs_the_rust_sources_from_the_merge_base() {
    let dir = tempfile::tempdir().unwrap();
    let repo = dir.path();
    git(repo, &["init", "-q", "-b", "main"]);
    fs::create_dir_all(repo.join("crates/alpha/src")).unwrap();
    fs::write(repo.join("crates/alpha/src/lib.rs"), "fn kept() {}\n").unwrap();
    git(repo, &["add", "-A"]);
    git(repo, &["commit", "-q", "-m", "base"]);
    git(repo, &["branch", "base"]);
    fs::write(
        repo.join("crates/alpha/src/lib.rs"),
        "fn kept() {}\n\nfn added() {}\n",
    )
    .unwrap();
    fs::write(repo.join("notes.txt"), "not Rust\n").unwrap();
    git(repo, &["add", "-A"]);
    git(repo, &["commit", "-q", "-m", "change"]);

    let diff = changed_code_diff(repo, "base", "HEAD").unwrap();
    assert!(!diff.contains("notes.txt"), "{diff}");
    assert_eq!(
        parse_changed_code(&diff),
        AddedLines::from([("crates/alpha/src/lib.rs".to_string(), vec![(2, 3)])])
    );
    let candidates = r#"{"candidates": [
      {"package": "alpha", "file": "crates/alpha/src/lib.rs", "line": 3, "demangled_function": "alpha::added"}
    ]}"#;
    coverage_fixture(repo, candidates, 80.0);
    let error = run(repo, &parse(&["--changed-since", "base"]).unwrap()).expect_err("untested");
    assert!(
        error.to_string().contains("lib.rs:3 alpha::added"),
        "{error}"
    );
    let report = fs::read_to_string(repo.join(DEFAULT_REPORT_FILE_REL)).unwrap();
    assert!(report.contains("- change: `base...HEAD`"), "{report}");

    let error = changed_code_diff(repo, "no-such-rev", "HEAD").expect_err("bad base");
    assert!(error.to_string().contains("no-such-rev...HEAD"), "{error}");
}

#[test]
fn resolve_path_keeps_absolute_paths_and_roots_relative_ones() {
    let root = Path::new("/repo");
    let absolute = PathBuf::from("/elsewhere/candidates.json");
    assert_eq!(
        resolve_path(root, Some(&absolute), "default.json"),
        absolute
    );
    assert_eq!(
        resolve_path(root, Some(&PathBuf::from("target/x.json")), "default.json"),
        Path::new("/repo/target/x.json")
    );
    assert_eq!(
        resolve_path(root, None, "target/llvm-cov/trim-candidates.json"),
        Path::new("/repo/target/llvm-cov/trim-candidates.json")
    );
}

#[test]
fn metadata_paths_are_relative_to_the_working_directory_when_inside_it() {
    let cwd = std::env::current_dir().unwrap();
    assert_eq!(path_metadata_string(&cwd.join("a/b.json")), "a/b.json");
    assert_eq!(
        path_metadata_string(Path::new("/elsewhere/b.json")),
        "/elsewhere/b.json"
    );
    assert!(unix_timestamp_seconds() > 0);
}

#[test]
fn the_gate_refuses_added_function_absent_from_both_candidate_and_llvm_inventories() {
    let dir = tempfile::tempdir().unwrap();
    coverage_fixture(dir.path(), r#"{"candidates":[]}"#, 80.0);
    let diff = "diff --git a/x b/x\n+++ b/crates/alpha/src/lib.rs\n@@ -3,0 +4 @@\n+fn added() {}\n";
    let error = run_with_diff(dir.path(), diff).expect_err("absence is not executed evidence");
    assert!(
        error.to_string().contains("lack execution evidence"),
        "{error}"
    );
    let report = fs::read_to_string(dir.path().join(DEFAULT_REPORT_FILE_REL)).unwrap();
    assert!(report.contains("added`: Uninstrumented"), "{report}");
}

#[test]
fn missing_coverage_package_cannot_erase_the_changed_source() {
    let dir = tempfile::tempdir().unwrap();
    coverage_fixture(dir.path(), CANDIDATES, 80.0);
    let path = dir
        .path()
        .join("target/llvm-cov/coverage-instrumentation.json");
    let mut value = read_json(&path).unwrap();
    value["scope"]["packages"]
        .as_object_mut()
        .unwrap()
        .remove("crates/alpha");
    fs::write(path, value.to_string()).unwrap();
    let err = run_with_diff(dir.path(), TWO_FILE_DIFF).unwrap_err();
    assert!(err.to_string().contains("package inventory"), "{err}");
}
