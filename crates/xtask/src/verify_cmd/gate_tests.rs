use super::VerifyCommand;
use super::gate::{
    GateStep, VerifyGateArgs, changed_packages, create_coverage_output, extract_snapshot,
    gate_steps, link_shared_caches, lock_host, resolve_rev, run, run_steps, upstream_main,
    write_changed_code_diff,
};
use clap::Parser;
use std::path::Path;

/// Run `git` in `repo` with a fixed identity, asserting success.
fn git(repo: &Path, args: &[&str]) -> String {
    let output = xtask::git_at(repo)
        .args([
            "-c",
            "user.name=Gate Fixture",
            "-c",
            "user.email=gate@fixture.invalid",
        ])
        .args(args)
        .output()
        .expect("git runs");
    assert!(output.status.success(), "git {args:?}: {output:?}");
    String::from_utf8_lossy(&output.stdout).trim().to_string()
}

fn write(path: &Path, text: &str) {
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, text).unwrap();
}

/// A repository on `main` with one commit adding `crates/alpha`, and the
/// commit hash.
fn fixture_repository(root: &Path) -> String {
    git(root, &["init", "-q", "-b", "main"]);
    write(
        &root.join("crates/alpha/Cargo.toml"),
        "[package]\nname = \"alpha\"\n",
    );
    git(root, &["add", "-A"]);
    git(root, &["commit", "-q", "-m", "alpha"]);
    git(root, &["rev-parse", "HEAD"])
}

#[test]
fn a_snapshot_holds_the_committed_tree_and_links_the_shared_caches() {
    let repo = tempfile::tempdir().unwrap();
    let head = fixture_repository(repo.path());
    write(
        &repo.path().join("crates/alpha/uncommitted.rs"),
        "// not in HEAD\n",
    );
    git(repo.path(), &["add", "-A"]);
    assert_eq!(resolve_rev(repo.path(), "HEAD").unwrap(), head);
    assert!(resolve_rev(repo.path(), "no-such-revision").is_err());

    let work = tempfile::tempdir().unwrap();
    let snapshot = work.path().join("snap");
    // A second extraction replaces the first.
    for _ in 0..2 {
        extract_snapshot(repo.path(), &head, &snapshot).unwrap();
    }
    assert!(snapshot.join("crates/alpha/Cargo.toml").is_file());
    assert!(!snapshot.join("crates/alpha/uncommitted.rs").exists());
    xtask::run_path_case_check(&snapshot).expect("lint can enumerate the archived revision");
    assert_eq!(git(&snapshot, &["ls-files"]), "crates/alpha/Cargo.toml");
    assert!(git(repo.path(), &["ls-files"]).contains("uncommitted.rs"));

    let root = work.path().join("root");
    std::fs::create_dir_all(root.join("target/msl")).unwrap();
    link_shared_caches(&root, &snapshot).unwrap();
    assert!(snapshot.join("target/msl").exists());
    assert!(snapshot.join("target/llvm-cov").is_dir());
    assert!(!snapshot.join("target/fmi-conformance").exists());
    // The coverage report directory exists before `cargo llvm-cov` writes to it.
    for _ in 0..2 {
        create_coverage_output(&snapshot).unwrap();
    }
    assert!(snapshot.join("target/llvm-cov").is_dir());
}

#[test]
fn changed_packages_are_the_snapshot_workspace_members_a_revision_touches() {
    let repo = tempfile::tempdir().unwrap();
    let base = fixture_repository(repo.path());
    let remote = repo.path().to_string_lossy().into_owned();
    assert_eq!(upstream_main(repo.path(), &remote), base);
    assert_eq!(
        upstream_main(repo.path(), "/no/such/remote"),
        "origin/main",
        "an unreadable upstream falls back to the tracking branch"
    );
    write(
        &repo.path().join("Cargo.toml"),
        "[workspace]\nmembers = [\"crates/beta\"]\n",
    );
    write(
        &repo.path().join("crates/beta/Cargo.toml"),
        "[package]\nname = \"beta-lib\"\nversion = \"0.1.0\"\n",
    );
    write(&repo.path().join("crates/beta/src/lib.rs"), "\n");
    write(
        &repo.path().join("crates/view/Cargo.toml"),
        "[workspace]\n[package]\nname = \"view\"\nversion = \"0.1.0\"\n",
    );
    write(&repo.path().join("crates/view/src/lib.rs"), "\n");
    write(&repo.path().join("crates/gone/lib.rs"), "\n");
    git(repo.path(), &["add", "-A"]);
    git(repo.path(), &["commit", "-q", "-m", "beta"]);
    let head = git(repo.path(), &["rev-parse", "HEAD"]);
    let snapshot = tempfile::tempdir().unwrap();
    extract_snapshot(repo.path(), &head, snapshot.path()).unwrap();
    // The viewer has its own workspace. Cargo at the snapshot root can
    // address only the member, by package name, once for both files.
    assert_eq!(
        changed_packages(repo.path(), &base, &head, snapshot.path()).unwrap(),
        ["beta-lib"]
    );
    // Cargo reports the manifests under the resolved path, as it does on
    // macOS for every temporary folder (`/var` is a link to `/private/var`).
    #[cfg(unix)]
    {
        let linked = tempfile::tempdir().unwrap();
        let link = linked.path().join("snapshot");
        std::os::unix::fs::symlink(snapshot.path(), &link).unwrap();
        assert_eq!(
            changed_packages(repo.path(), &base, &head, &link).unwrap(),
            ["beta-lib"],
            "a snapshot reached through a link"
        );
        let missing = snapshot.path().join("no-such-snapshot");
        let error = changed_packages(repo.path(), &base, &head, &missing).unwrap_err();
        assert!(
            error.to_string().starts_with("resolve snapshot"),
            "{error:#}"
        );
    }
}

fn step(name: &'static str, args: &[&str]) -> GateStep {
    GateStep {
        name,
        program: "git",
        args: args.iter().map(|arg| (*arg).to_string()).collect(),
        env: vec![("GATE_FIXTURE", "1")],
        host_lock: false,
    }
}

#[test]
fn steps_run_in_order_and_stop_at_the_first_failure() {
    let work = tempfile::tempdir().unwrap();
    let mut log = std::fs::File::create(work.path().join("gate.log")).unwrap();
    let steps = [
        step("version", &["--version"]),
        step("template", &["--version"]),
        step("broken", &["no-such-subcommand"]),
        step("never", &["--version"]),
    ];
    let failed = run_steps(&steps, work.path(), &work.path().join("target"), &mut log).unwrap();
    assert_eq!(failed, Some("broken"));
    let text = std::fs::read_to_string(work.path().join("gate.log")).unwrap();
    assert!(text.contains("### template ok") && text.contains("### broken FAILED"));
    assert!(
        !text.contains("### never"),
        "the gate stops at the first failure"
    );
    assert_eq!(
        run_steps(&steps[..2], work.path(), work.path(), &mut log).unwrap(),
        None
    );
}

#[test]
fn a_snapshot_without_a_workspace_fails_the_gate_at_its_first_step() {
    let repo = tempfile::tempdir().unwrap();
    fixture_repository(repo.path());
    let root = tempfile::tempdir().unwrap();
    let args = VerifyGateArgs {
        worktree: Some(repo.path().to_path_buf()),
        crates: vec!["alpha".into()],
        ..Default::default()
    };
    let error = run(root.path(), &args).expect_err("the fixture has no Cargo workspace");
    assert!(error.to_string().contains("`fmt`"), "{error}");
}

#[derive(Debug, Parser)]
struct Harness {
    #[command(subcommand)]
    command: VerifyCommand,
}

fn parse(args: &[&str]) -> Result<VerifyCommand, clap::Error> {
    Harness::try_parse_from(std::iter::once("verify").chain(args.iter().copied()))
        .map(|harness| harness.command)
}

#[test]
fn gate_parses_rev_worktree_coverage_crates_and_keep() {
    let VerifyCommand::Gate(args) = parse(&[
        "gate",
        "--rev",
        "abc123",
        "--coverage",
        "--crates",
        "rumoca-solver",
        "xtask",
        "--keep",
    ])
    .unwrap() else {
        panic!("gate");
    };
    assert_eq!(
        args,
        VerifyGateArgs {
            rev: Some("abc123".into()),
            worktree: None,
            coverage: true,
            crates: vec!["rumoca-solver".into(), "xtask".into()],
            keep: true,
        }
    );
    let VerifyCommand::Gate(args) = parse(&["gate", "--worktree", "/tmp/tree"]).unwrap() else {
        panic!("gate");
    };
    assert_eq!(
        args.worktree.as_deref(),
        Some(std::path::Path::new("/tmp/tree"))
    );
    assert!(
        parse(&["gate", "--rev", "a", "--worktree", "b"]).is_err(),
        "a revision and a worktree are exclusive"
    );
}

fn names(steps: &[GateStep]) -> Vec<&'static str> {
    steps.iter().map(|step| step.name).collect()
}

#[test]
fn gate_steps_follow_the_blocking_list_in_order() {
    let packages = vec!["rumoca-solver".to_string()];
    let steps = gate_steps(&packages, false);
    assert_eq!(
        names(&steps),
        [
            "fmt",
            "clippy",
            "lint",
            "workspace-tests",
            "msl-harness-tests",
            "doc",
            "template-runtime"
        ]
    );
    assert!(
        steps[1]
            .args
            .windows(2)
            .any(|pair| pair == ["--exclude", "rumoca-phase-instantiate"])
    );
    // Every crate's tests run, whatever the change touched, with only the
    // snapshot-only test skipped.
    assert!(steps[3].args.iter().any(|item| item == "--workspace"));
    assert!(!steps[3].args.iter().any(|item| item == "-p"));
    assert!(
        steps[3]
            .args
            .ends_with(&["--skip".to_string(), "commit_messages".to_string()])
    );
    // The MSL harness unit tests run with their feature and no environment.
    assert!(steps[4].env.is_empty());
    assert!(steps[4].args.iter().any(|item| item == "msl-full-test"));
    assert_eq!(steps[5].env, [("RUSTDOCFLAGS", "-D warnings")]);
    assert_eq!(steps[6].name, "template-runtime");
    // No changed crate: the workspace tests still run, but no docs.
    let unchanged = names(&gate_steps(&[], false));
    assert!(unchanged.contains(&"workspace-tests"));
    assert!(!unchanged.contains(&"doc"));
    // Coverage appends CI's run, report, and trim gate.
    let coverage = gate_steps(&packages, true);
    assert_eq!(
        names(&coverage)[7..],
        [
            "coverage-run",
            "coverage-summary",
            "coverage-report",
            "coverage-gate"
        ]
    );
    // A failing test fails the coverage run, as in CI.
    assert!(
        !coverage[7]
            .args
            .iter()
            .any(|item| item == "--ignore-run-fail")
    );
    // The gate judges the change the snapshot's diff file records.
    assert_eq!(
        coverage[10].args[coverage[10].args.len() - 2..],
        [
            "--changed-diff".to_string(),
            "target/llvm-cov/changed-code.diff".to_string()
        ]
    );
}

#[test]
fn the_changed_code_diff_records_the_revision_against_its_merge_base() {
    let repo = tempfile::tempdir().unwrap();
    let base = fixture_repository(repo.path());
    write(
        &repo.path().join("crates/alpha/src/lib.rs"),
        "fn added() {}\n",
    );
    git(repo.path(), &["add", "-A"]);
    git(repo.path(), &["commit", "-q", "-m", "add"]);
    let head = git(repo.path(), &["rev-parse", "HEAD"]);
    let snapshot = tempfile::tempdir().unwrap();
    create_coverage_output(snapshot.path()).unwrap();
    write_changed_code_diff(repo.path(), &base, &head, snapshot.path()).unwrap();
    let diff =
        std::fs::read_to_string(snapshot.path().join("target/llvm-cov/changed-code.diff")).unwrap();
    assert!(
        diff.contains("+++ b/crates/alpha/src/lib.rs\n@@ -0,0 +1 @@\n+fn added() {}"),
        "{diff}"
    );
    let error = write_changed_code_diff(repo.path(), "no-such-main", &head, snapshot.path())
        .expect_err("an unfetched main fails the gate before it builds");
    assert!(
        format!("{error:#}").contains("fetch main first"),
        "{error:#}"
    );
}

#[test]
fn a_missing_base_cannot_silently_skip_the_doc_step() {
    let repo = tempfile::tempdir().unwrap();
    let head = fixture_repository(repo.path());
    let error = changed_packages(repo.path(), "missing-base", &head, repo.path()).unwrap_err();
    assert!(error.to_string().contains("fetch main first"));
}

#[cfg(unix)]
#[test]
fn any_failed_template_or_incomplete_runtime_is_blocking() {
    for name in ["jax::ode", "casadi::ode", "c::ode"] {
        let work = tempfile::tempdir().unwrap();
        let mut log = std::fs::File::create(work.path().join("gate.log")).unwrap();
        let step = GateStep {
            name: "template-runtime",
            program: "sh",
            args: vec![
                "-c".into(),
                format!("printf 'test {name} ... FAILED\\ntest result: FAILED.\\n'; exit 101"),
            ],
            env: vec![],
            host_lock: false,
        };
        assert_eq!(
            run_steps(&[step], work.path(), work.path(), &mut log).unwrap(),
            Some("template-runtime"),
        );
    }
}

#[test]
fn only_the_coverage_steps_hold_the_host_lock() {
    for step in &gate_steps(&["alpha".to_string()], true) {
        assert_eq!(
            step.host_lock,
            step.name.starts_with("coverage"),
            "{}",
            step.name
        );
    }
    assert!(gate_steps(&[], false).iter().all(|step| !step.host_lock));
}

#[test]
fn the_host_lock_excludes_a_second_holder_until_released() {
    let work = tempfile::tempdir().unwrap();
    let path = work.path().join("coverage.lock");
    let held = lock_host(&path).unwrap();
    let other = std::fs::OpenOptions::new().write(true).open(&path).unwrap();
    assert!(other.try_lock().is_err(), "a second holder must wait");
    drop(held);
    // A sibling test that forks a child (git, for one) while the lock is held
    // shares its open file until that child execs, so the release can trail
    // the drop by a moment. It must come; it need not be instant.
    let released = (0..200).any(|_| {
        other.try_lock().is_ok() || {
            std::thread::sleep(std::time::Duration::from_millis(10));
            false
        }
    });
    assert!(released, "the lock is released with its file");
}

#[test]
fn repeated_revision_owns_distinct_snapshots_and_logs() {
    let source = tempfile::tempdir().unwrap();
    let rev = fixture_repository(source.path());
    let runs = tempfile::tempdir().unwrap();
    let first = super::gate::reserve_run(runs.path(), &rev).unwrap();
    let second = super::gate::reserve_run(runs.path(), &rev).unwrap();
    assert_ne!(first.path(), second.path());
    for (run, message) in [(&first, "first"), (&second, "second")] {
        extract_snapshot(source.path(), &rev, &run.path().join("snap")).unwrap();
        write(&run.path().join("snap/live"), message);
        write(&run.path().join("gate.log"), message);
    }
    drop(second);
    for file in ["snap/live", "gate.log"] {
        assert_eq!(
            std::fs::read_to_string(first.path().join(file)).unwrap(),
            "first"
        );
    }
}
