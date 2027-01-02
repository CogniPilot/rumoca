pub(crate) mod cargo_target_directory;

use super::{
    LocalMslRunPlan, MSL_FULL_TEST_FEATURE, MslCargoSetupTimingStep, MslCiEnvironment,
    MslHotspotModelResult, MslHotspotSummary, ParityConfigLock, VERIFY_SUITE_STEPS,
    VerifyMslAccuracyChangesArgs, VerifyMslParityArgs, VerifyMslRatchetArgs, VerifySuite,
    VerifyTimingReport, VerifyTimingStep, debug_msl_merge_test_command, hottest_compile_model,
    hottest_sim_model, local_msl_run_plan, msl_cache_layout_valid, msl_quality_baseline,
    prebuilt_sibling_binary, render_verify_timing_markdown, run_resource_monitor_loop,
    should_log_process_tables, write_msl_cargo_setup_timing_report, write_verify_timing_report,
};
use std::path::PathBuf;
use std::sync::mpsc;
use std::thread;
use std::time::{Duration, Instant};

fn step_argvs(suite: VerifySuite) -> Vec<Vec<&'static str>> {
    VERIFY_SUITE_STEPS
        .iter()
        .filter(|step| suite.includes(step))
        .map(|step| step.args.to_vec())
        .collect()
}

#[test]
fn cargo_target_dir_resolves_the_owned_build_path() {
    cargo_target_directory::in_cargo_target_directory(
        "verify_cmd::tests::cargo_target_dir_resolves_the_owned_build_path",
        |root, expected| assert_eq!(super::cargo_target_dir(root), expected),
    );
}

#[test]
fn canonical_parity_steps_use_the_ci_measurement_budgets() {
    use clap::Parser;

    for suite in [VerifySuite::Quick, VerifySuite::Full] {
        let steps = step_argvs(suite);
        let mut argv = vec!["xtask"];
        argv.extend(&steps[1]);
        let parsed = crate::Cli::try_parse_from(argv).expect("canonical parity command");
        let crate::Commands::Verify(super::VerifyArgs {
            command: super::VerifyCommand::MslParity(args),
        }) = parsed.command
        else {
            panic!("canonical step must invoke MSL parity");
        };
        let config = args.to_parity_config_json();
        assert_eq!(config.get("budget_profile"), Some(&serde_json::json!("ci")));
        assert!(config.get("sim_timeout_secs").is_none());
        assert!(config.get("model_attempt_timeout_secs").is_none());
    }
}

/// The subnormal-flushed timing control reaches the harness config only when
/// asked, and never with a merge or a comparator refresh.
#[test]
fn the_flushed_timing_control_reaches_the_harness_only_when_asked() {
    use clap::Parser;

    let parse = |extra: &[&str]| {
        let mut argv = vec!["xtask", "verify", "msl-parity", "--sim-match", "Modelica.A"];
        argv.extend(extra);
        crate::Cli::try_parse_from(argv).map(|parsed| {
            let crate::Commands::Verify(super::VerifyArgs {
                command: super::VerifyCommand::MslParity(args),
            }) = parsed.command
            else {
                panic!("msl-parity parses as msl-parity");
            };
            args.to_parity_config_json()
        })
    };
    let plain = parse(&[]).expect("plain run");
    assert!(plain.get("flush_subnormals_timing_only").is_none());
    let flushed = parse(&["--flush-subnormals-timing-only"]).expect("control run");
    assert_eq!(
        flushed.get("flush_subnormals_timing_only"),
        Some(&serde_json::json!(true))
    );
    assert!(parse(&["--flush-subnormals-timing-only", "--refresh-parity"]).is_err());
}

#[test]
fn parity_config_lock_serializes_fixed_path_harness_configuration() {
    let temp = tempfile::tempdir().expect("tempdir");
    let first = ParityConfigLock::acquire(temp.path()).expect("first lock");
    let root = temp.path().to_path_buf();
    let (started_tx, started_rx) = mpsc::channel();
    let (acquired_tx, acquired_rx) = mpsc::channel();
    let waiter = thread::spawn(move || {
        started_tx.send(()).expect("announce lock attempt");
        let second = ParityConfigLock::acquire(&root).expect("second lock");
        acquired_tx.send(()).expect("announce acquisition");
        drop(second);
    });

    started_rx.recv().expect("waiter started");
    assert_eq!(
        acquired_rx.recv_timeout(Duration::from_millis(100)),
        Err(mpsc::RecvTimeoutError::Timeout),
        "a concurrent parity invocation must wait while the config is live"
    );
    drop(first);
    acquired_rx
        .recv_timeout(Duration::from_secs(1))
        .expect("waiter acquires after the first invocation finishes");
    waiter.join().expect("waiter exits");
}

#[test]
fn concurrent_parity_cleanup_waits_for_live_evidence_owner() {
    let temp = tempfile::tempdir().expect("tempdir");
    let first = ParityConfigLock::acquire(temp.path()).expect("first lock");
    let results = temp.path().join("target/msl/results");
    std::fs::create_dir_all(&results).unwrap();
    let sentinel = results.join("msl_results.json");
    std::fs::write(&sentinel, "live evidence").unwrap();
    let args = VerifyMslParityArgs {
        clean_results: true,
        ..Default::default()
    };
    let second_env = MslCiEnvironment::from_args(temp.path(), &args);
    let (started_tx, started_rx) = mpsc::channel();
    let (done_tx, done_rx) = mpsc::channel();
    let waiter = thread::spawn(move || {
        started_tx.send(()).unwrap();
        let lease = second_env.acquire_and_clean().unwrap();
        done_tx.send(()).unwrap();
        drop(lease);
    });
    started_rx.recv().unwrap();
    assert_eq!(
        done_rx.recv_timeout(Duration::from_millis(100)),
        Err(mpsc::RecvTimeoutError::Timeout)
    );
    assert_eq!(std::fs::read_to_string(&sentinel).unwrap(), "live evidence");
    drop(first);
    done_rx.recv_timeout(Duration::from_secs(1)).unwrap();
    waiter.join().unwrap();
    assert!(!sentinel.exists());
}

#[test]
fn separate_worktrees_sharing_one_output_wait_for_its_owner() {
    let first_root = tempfile::tempdir().unwrap();
    let second_root = tempfile::tempdir().unwrap();
    let output = tempfile::tempdir().unwrap();
    let results = output.path().join("shared");
    let first_env = MslCiEnvironment::from_args(
        first_root.path(),
        &VerifyMslParityArgs {
            results_dir: Some(results.clone()),
            ..Default::default()
        },
    );
    let first = first_env.acquire_and_clean().unwrap();
    std::fs::create_dir_all(&results).unwrap();
    let sentinel = results.join("msl_results.json");
    std::fs::write(&sentinel, "live shared evidence").unwrap();
    let second_env = MslCiEnvironment::from_args(
        second_root.path(),
        &VerifyMslParityArgs {
            clean_results: true,
            results_dir: Some(results),
            ..Default::default()
        },
    );
    let (started_tx, started_rx) = mpsc::channel();
    let (done_tx, done_rx) = mpsc::channel();
    let waiter = thread::spawn(move || {
        started_tx.send(()).unwrap();
        let lease = second_env.acquire_and_clean().unwrap();
        done_tx.send(()).unwrap();
        drop(lease);
    });
    started_rx.recv().unwrap();
    assert_eq!(
        done_rx.recv_timeout(Duration::from_millis(100)),
        Err(mpsc::RecvTimeoutError::Timeout)
    );
    assert_eq!(
        std::fs::read_to_string(&sentinel).unwrap(),
        "live shared evidence"
    );
    drop(first);
    done_rx.recv_timeout(Duration::from_secs(1)).unwrap();
    waiter.join().unwrap();
    assert!(!sentinel.exists());
}

#[test]
fn quick_suite_runs_format_tests_architecture_and_msl_parity() {
    let steps = step_argvs(VerifySuite::Quick);
    assert_eq!(
        steps,
        vec![
            vec!["verify", "lint"],
            vec![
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
            vec!["verify", "corpus-pin"],
            vec!["verify", "architecture"],
            vec!["verify", "workspace"],
        ]
    );
    assert!(!steps.contains(&vec!["verify", "examples"]));
    assert!(!steps.contains(&vec!["verify", "binaries"]));
    assert!(!steps.contains(&vec!["verify", "template-runtimes"]));
    assert!(!steps.contains(&vec!["verify", "docs"]));
    assert!(!steps.contains(&vec!["vscode", "test"]));
    assert!(!steps.contains(&vec!["coverage", "run"]));
    assert!(!steps.contains(&vec!["playground", "test"]));
    assert!(!steps.contains(&vec!["verify", "lsp-msl-completion-timings"]));
}

#[test]
fn full_suite_runs_msl_parity_before_lower_signal_heavy_gates() {
    let steps = step_argvs(VerifySuite::Full);
    assert_eq!(
        steps.get(1),
        Some(&vec![
            "verify",
            "msl-parity",
            "--budget-profile",
            "ci",
            "--no-remote-quality-baseline",
            "--stage-parallelism",
            "2",
            "--sim-parallelism",
            "2",
        ])
    );
    assert!(steps.contains(&vec!["verify", "architecture"]));
    assert!(steps.contains(&vec!["verify", "workspace"]));
    assert!(steps.contains(&vec!["verify", "examples"]));
    assert!(steps.contains(&vec!["verify", "binaries"]));
    assert!(steps.contains(&vec!["verify", "generated-c"]));
    assert!(steps.contains(&vec!["verify", "template-runtimes"]));
    assert!(steps.contains(&vec!["python", "test", "--require-guide"]));
    assert!(steps.contains(&vec!["coverage", "run"]));
    assert!(steps.contains(&vec!["playground", "test"]));
    assert!(steps.contains(&vec!["verify", "lsp-msl-completion-timings"]));
    assert!(steps.contains(&vec![
        "verify",
        "msl-parity",
        "--budget-profile",
        "ci",
        "--no-remote-quality-baseline",
        "--stage-parallelism",
        "2",
        "--sim-parallelism",
        "2",
    ]));
}

#[test]
fn focused_msl_match_does_not_imply_selected_target_success_gate() {
    let args = VerifyMslParityArgs {
        sim_match: vec!["Modelica.Blocks.Examples.BooleanNetwork1".to_string()],
        sim_match_exact: true,
        ..VerifyMslParityArgs::default()
    };
    let config = args.to_parity_config_json();

    assert!(config.get("require_selected_targets_success").is_none());
    assert_eq!(
        config
            .get("sim_match_exact")
            .and_then(serde_json::Value::as_bool),
        Some(true)
    );
    assert!(!args.requires_selected_targets_success());
    assert!(!args.uses_baseline_relative_quality_gate());
}

#[test]
fn explicit_selected_target_success_gate_is_forwarded() {
    let args = VerifyMslParityArgs {
        require_selected_targets_success: true,
        ..VerifyMslParityArgs::default()
    };
    let config = args.to_parity_config_json();

    assert_eq!(
        config
            .get("require_selected_targets_success")
            .and_then(serde_json::Value::as_bool),
        Some(true)
    );
    assert!(args.requires_selected_targets_success());
}

#[test]
fn msl_parity_config_forwards_model_worker_memory_ceiling() {
    let args = VerifyMslParityArgs {
        model_worker_memory_mb: Some(6144),
        ..VerifyMslParityArgs::default()
    };
    let config = args.to_parity_config_json();

    assert_eq!(
        config
            .get("model_worker_memory_mb")
            .and_then(serde_json::Value::as_u64),
        Some(6144)
    );
}

#[test]
fn verify_timing_markdown_preserves_step_order() {
    let report = VerifyTimingReport::new(
        VerifySuite::Quick,
        Duration::from_millis(1500),
        vec![
            VerifyTimingStep {
                label: "lint".to_string(),
                command: "cargo xtask verify lint".to_string(),
                status: "pass".to_string(),
                elapsed_seconds: 0.5,
            },
            VerifyTimingStep {
                label: "workspace tests".to_string(),
                command: "cargo xtask verify workspace".to_string(),
                status: "fail".to_string(),
                elapsed_seconds: 1.0,
            },
        ],
    );

    let markdown = render_verify_timing_markdown(&report);
    assert!(markdown.contains("# verify quick"));
    assert!(markdown.contains("- success: false"));
    assert!(
        markdown.find("| lint | pass | 0.500 |").unwrap()
            < markdown.find("| workspace tests | fail | 1.000 |").unwrap()
    );
}

#[test]
fn verify_timing_report_writes_fixed_target_artifacts() {
    let root = tempfile::tempdir().expect("temp root");
    let report = VerifyTimingReport::new(
        VerifySuite::Quick,
        Duration::from_secs(1),
        vec![VerifyTimingStep {
            label: "lint".to_string(),
            command: "cargo xtask verify lint".to_string(),
            status: "pass".to_string(),
            elapsed_seconds: 1.0,
        }],
    );

    write_verify_timing_report(root.path(), &report).expect("write timing report");

    let json_path = root.path().join("target/verify-timings/quick.json");
    let markdown_path = root.path().join("target/verify-timings/quick.md");
    assert!(json_path.is_file());
    assert!(markdown_path.is_file());
    let json = std::fs::read_to_string(json_path).expect("read timing json");
    assert!(json.contains(r#""suite": "verify quick""#));
    let markdown = std::fs::read_to_string(markdown_path).expect("read timing markdown");
    assert!(markdown.contains("| lint | pass | 1.000 |"));
}

#[test]
fn msl_cargo_setup_timing_report_writes_fixed_result_artifacts() {
    let root = tempfile::tempdir().expect("temp root");
    let results_dir = root.path().join("target/msl/results");
    let steps = vec![
        MslCargoSetupTimingStep {
            label: "build release MSL artifacts".to_string(),
            cargo_action: "build".to_string(),
            package: "rumoca-worker + rumoca-test-msl".to_string(),
            profile: "release".to_string(),
            features: vec![format!("rumoca-test-msl/{MSL_FULL_TEST_FEATURE}")],
            target_dir: root.path().join("target").display().to_string(),
            command: "\"cargo\" \"build\"".to_string(),
            status: "pass".to_string(),
            elapsed_seconds: 0.2,
        },
        MslCargoSetupTimingStep {
            label: "run release MSL test".to_string(),
            cargo_action: "run".to_string(),
            package: "rumoca-test-msl".to_string(),
            profile: "release".to_string(),
            features: vec!["msl-full-test".to_string()],
            target_dir: root.path().join("target").display().to_string(),
            command: "\"target/release/deps/msl_tests-abc\"".to_string(),
            status: "fail".to_string(),
            elapsed_seconds: 1.3,
        },
    ];

    write_msl_cargo_setup_timing_report(&results_dir, &steps)
        .expect("write MSL Cargo setup timing report");

    let json_path = results_dir.join("msl_cargo_setup_timing.json");
    let markdown_path = results_dir.join("msl_cargo_setup_timing.md");
    assert!(json_path.is_file());
    assert!(markdown_path.is_file());
    let json = std::fs::read_to_string(json_path).expect("read setup timing json");
    assert!(json.contains(r#""success": false"#));
    assert!(json.contains(r#""label": "build release MSL artifacts""#));
    assert!(json.contains(r#""package": "rumoca-worker + rumoca-test-msl""#));
    assert!(json.contains("rumoca-test-msl/msl-full-test"));
    assert!(json.contains(r#""features": ["#));
    let markdown = std::fs::read_to_string(markdown_path).expect("read setup timing markdown");
    assert!(markdown.contains("# MSL Cargo Setup Timing"));
    assert!(markdown.contains("| run release MSL test | fail | 1.300 | rumoca-test-msl |"));
    assert!(markdown.contains("| release | msl-full-test |"));
}

#[test]
fn prebuilt_sibling_binary_finds_tools_next_to_msl_tests() {
    let root = tempfile::tempdir().expect("tempdir");
    let bin_dir = root.path().join("bin");
    std::fs::create_dir_all(&bin_dir).expect("mkdir bin");
    let msl_tests = bin_dir.join("msl_tests");
    let tools = bin_dir.join("rumoca-msl-tools");
    std::fs::write(&msl_tests, "").expect("write msl_tests");
    std::fs::write(&tools, "").expect("write tools");

    assert_eq!(
        prebuilt_sibling_binary(&msl_tests, "rumoca-msl-tools"),
        Some(tools)
    );
}

#[test]
fn local_msl_run_plan_keeps_merge_and_release_paths_distinct() {
    assert_eq!(local_msl_run_plan(true), LocalMslRunPlan::MergeOnly);
    assert_eq!(local_msl_run_plan(false), LocalMslRunPlan::ReleaseArtifacts);

    let root = PathBuf::from("/workspace");
    let command = debug_msl_merge_test_command(&root, "suite::test_merge");
    assert_eq!(
        command
            .get_args()
            .map(|arg| arg.to_string_lossy().into_owned())
            .collect::<Vec<_>>(),
        [
            "test",
            "--verbose",
            "--package",
            "rumoca-test-msl",
            "--features",
            "msl-full-test",
            "--test",
            "msl_tests",
            "suite::test_merge",
            "--",
            "--nocapture",
        ]
    );
    assert_eq!(command.get_current_dir(), Some(root.as_path()));
}

#[test]
fn hotspot_selection_uses_max_compile_and_sim_wall_times() {
    let summary = MslHotspotSummary {
        model_results: vec![
            MslHotspotModelResult {
                model_name: "A".to_string(),
                compile_seconds: Some(1.5),
                sim_wall_seconds: Some(8.0),
            },
            MslHotspotModelResult {
                model_name: "B".to_string(),
                compile_seconds: Some(3.0),
                sim_wall_seconds: Some(2.0),
            },
            MslHotspotModelResult {
                model_name: "C".to_string(),
                compile_seconds: None,
                sim_wall_seconds: Some(9.0),
            },
        ],
    };

    assert_eq!(hottest_compile_model(&summary), Some(("B", 3.0)));
    assert_eq!(hottest_sim_model(&summary), Some(("C", 9.0)));
}

#[test]
fn msl_cache_layout_requires_editor_smoke_packages() {
    let temp = tempfile::tempdir().expect("tempdir");
    let msl_root = temp.path();
    std::fs::write(msl_root.join("Complex.mo"), "").expect("write Complex.mo");
    std::fs::create_dir_all(msl_root.join("Modelica 4.1.0")).expect("mkdir Modelica");
    std::fs::write(msl_root.join("Modelica 4.1.0/package.mo"), "").expect("write Modelica package");

    assert!(
        !msl_cache_layout_valid(msl_root),
        "ModelicaServices is required by editor MSL smoke asset preparation"
    );

    std::fs::create_dir_all(msl_root.join("ModelicaServices 4.1.0"))
        .expect("mkdir ModelicaServices");
    std::fs::write(msl_root.join("ModelicaServices 4.1.0/package.mo"), "")
        .expect("write ModelicaServices package");

    assert!(msl_cache_layout_valid(msl_root));
}

#[test]
fn msl_ci_environment_cleans_stale_results_before_run() {
    let temp = tempfile::tempdir().expect("tempdir");
    let results_dir = temp.path().join("results");
    std::fs::create_dir_all(&results_dir).expect("mkdir");
    std::fs::write(results_dir.join("stale.json"), "{}").expect("write stale file");
    let env = MslCiEnvironment {
        root: PathBuf::from(temp.path()),
        results_dir: results_dir.clone(),
        monitor_interval: None,
        clean_results: true,
        github_actions: false,
    };
    env.clean_stale_results().expect("cleanup should succeed");
    assert!(
        !results_dir.exists(),
        "pre-run cleanup should remove stale results directory"
    );
}

/// The preservation rules have to hold through the flag that actually
/// invokes them: a wipe that spared the cohort table in isolation but ran
/// unconditionally from `--clean-results` would still delete it on every run.
#[test]
fn msl_ci_environment_preserves_the_cohort_table_through_the_clean_results_flag() {
    let temp = tempfile::tempdir().expect("tempdir");
    let results_dir = temp.path().join("results");
    std::fs::create_dir_all(&results_dir).expect("mkdir");
    std::fs::write(
        results_dir.join("msl_band_table.json"),
        "{\"schema\":\"a\"}",
    )
    .expect("write band table");
    std::fs::write(results_dir.join("msl_results.json"), "{}").expect("write stale results");
    let env = MslCiEnvironment {
        root: PathBuf::from(temp.path()),
        results_dir: results_dir.clone(),
        monitor_interval: None,
        clean_results: true,
        github_actions: false,
    };

    env.clean_stale_results().expect("cleanup should succeed");

    assert!(
        results_dir.join("msl_band_table.json").is_file(),
        "the previous certification's cohort evidence must survive --clean-results"
    );
    assert!(
        !results_dir.join("msl_results.json").exists(),
        "everything the run regenerates must still be wiped"
    );
}

/// With the flag off, nothing is removed at all — the wipe is opt-in, so a
/// run that never asked for it cannot lose a certification.
#[test]
fn msl_ci_environment_removes_nothing_when_clean_results_is_off() {
    let temp = tempfile::tempdir().expect("tempdir");
    let results_dir = temp.path().join("results");
    std::fs::create_dir_all(&results_dir).expect("mkdir");
    std::fs::write(results_dir.join("msl_results.json"), "{}").expect("write results");
    let env = MslCiEnvironment {
        root: PathBuf::from(temp.path()),
        results_dir: results_dir.clone(),
        monitor_interval: None,
        clean_results: false,
        github_actions: false,
    };

    env.clean_stale_results().expect("cleanup should succeed");

    assert!(results_dir.join("msl_results.json").is_file());
}

#[test]
fn msl_resource_snapshot_skips_process_tables_on_github_actions() {
    let temp = tempfile::tempdir().expect("tempdir");
    let env = MslCiEnvironment {
        root: PathBuf::from(temp.path()),
        results_dir: temp.path().join("results"),
        monitor_interval: None,
        clean_results: false,
        github_actions: true,
    };

    assert!(!should_log_process_tables(&env));
}

#[test]
fn msl_resource_snapshot_keeps_process_tables_for_local_runs() {
    let temp = tempfile::tempdir().expect("tempdir");
    let env = MslCiEnvironment {
        root: PathBuf::from(temp.path()),
        results_dir: temp.path().join("results"),
        monitor_interval: None,
        clean_results: false,
        github_actions: false,
    };

    assert!(should_log_process_tables(&env));
}

#[test]
fn msl_resource_monitor_shutdown_interrupts_the_sampling_wait() {
    let temp = tempfile::tempdir().expect("tempdir");
    let env = MslCiEnvironment {
        root: PathBuf::from(temp.path()),
        results_dir: temp.path().join("results"),
        monitor_interval: Some(Duration::from_secs(30)),
        clean_results: false,
        github_actions: true,
    };
    let (stop, stop_receiver) = mpsc::channel();
    let worker = thread::spawn(move || {
        run_resource_monitor_loop(stop_receiver, Duration::from_secs(30), env);
    });
    let started = Instant::now();

    drop(stop);
    worker.join().expect("resource monitor should stop cleanly");

    assert!(
        started.elapsed() < Duration::from_secs(1),
        "monitor shutdown must not wait for the next sampling interval"
    );
}

/// The Kani shard grammar is `m/n`, 1-based, and fail-closed: a malformed or
/// out-of-range stripe must abort rather than silently proving the wrong
/// slice of the manifest (or none of it) while CI reports the matrix green.
#[test]
fn kani_shard_parsing_accepts_only_one_based_stripes() {
    use super::VerifyKaniArgs;

    let shard = |raw: &str| VerifyKaniArgs {
        shard: Some(raw.to_string()),
    };

    assert_eq!(
        VerifyKaniArgs::default().parse_shard().expect("no shard"),
        None,
        "an absent shard means the whole manifest"
    );
    assert_eq!(shard("1/1").parse_shard().expect("full run"), Some((1, 1)));
    assert_eq!(shard("2/3").parse_shard().expect("stripe"), Some((2, 3)));

    for raw in ["2", "a/3", "2/b", "0/3", "4/3", "1/0"] {
        assert!(
            shard(raw).parse_shard().is_err(),
            "`{raw}` must be rejected, not clamped or ignored"
        );
    }
}

#[test]
fn a_shard_is_given_the_raw_promoted_asset_its_snapshot_frames_against() {
    use std::cell::Cell;
    let asset = PathBuf::from("/runner/work/rumoca/target/msl/baselines/msl_quality_baseline.json");
    let calls = Cell::new(0);
    let download = || {
        calls.set(calls.get() + 1);
        Ok(Some(asset.clone()))
    };
    let shard = VerifyMslParityArgs {
        shard: Some("3/4".to_string()),
        ..VerifyMslParityArgs::default()
    };
    assert_eq!(
        super::shard_promoted_baseline(&shard, download).unwrap(),
        Some(asset.clone())
    );
    assert_eq!(calls.get(), 1);
    // Offline: nothing passed, no download; the harness uses the checked-in file.
    let offline = VerifyMslParityArgs {
        no_remote_quality_baseline: true,
        ..shard.clone()
    };
    assert_eq!(
        super::shard_promoted_baseline(&offline, download).unwrap(),
        None
    );
    // Not a shard: this path does not apply.
    let focused = VerifyMslParityArgs::default();
    assert_eq!(
        super::shard_promoted_baseline(&focused, download).unwrap(),
        None
    );
    assert_eq!(calls.get(), 1);
    // A download that fails (in CI) fails the shard instead of falling back.
    let failed = super::shard_promoted_baseline(&shard, || anyhow::bail!("CI never falls back"));
    assert!(
        failed
            .unwrap_err()
            .to_string()
            .contains("CI never falls back")
    );
}

/// The checked-in quality baseline of this commit, in the source tree.
fn checked_in_quality_baseline() -> (PathBuf, PathBuf) {
    let root = crate::util::workspace_root_from_manifest_dir(env!("CARGO_MANIFEST_DIR"));
    let checked_in = root.join(msl_quality_baseline::MSL_QUALITY_BASELINE_FALLBACK_REL);
    (root, checked_in)
}

/// `verify msl-ratchet` judges the offered snapshot against the published
/// baseline it is given, and leaves that baseline as it was when nothing
/// improved; a published baseline it cannot read is an error naming it.
#[test]
fn the_ratchet_command_judges_the_published_baseline_it_is_given() {
    let (root, checked_in) = checked_in_quality_baseline();
    let dir = tempfile::tempdir().expect("tempdir");
    let published = dir.path().join("published.json");
    std::fs::copy(&checked_in, &published).expect("published copy");
    let before = std::fs::read(&published).expect("published bytes");
    let args = VerifyMslRatchetArgs {
        source: checked_in.clone(),
        baseline: published.clone(),
        checked_in: Some(checked_in),
        accuracy_changes: Some(dir.path().join("msl_accuracy_changes.json")),
    };
    msl_quality_baseline::run_ratchet(&root, &args).expect("the ratchet decides");
    assert_eq!(std::fs::read(&published).expect("published bytes"), before);

    let missing = VerifyMslRatchetArgs {
        baseline: dir.path().join("never-published.json"),
        ..args
    };
    let error = format!(
        "{:#}",
        msl_quality_baseline::run_ratchet(&root, &missing).unwrap_err()
    );
    assert!(error.contains("never-published.json"), "{error}");
}

/// `verify msl-accuracy-changes` writes no statement when no model's error
/// rose against the baseline, and deletes a statement left from before.
#[test]
fn the_accuracy_changes_command_deletes_the_statement_when_nothing_rose() {
    let (root, checked_in) = checked_in_quality_baseline();
    let dir = tempfile::tempdir().expect("tempdir");
    let out = dir.path().join("msl_accuracy_changes.json");
    std::fs::write(&out, "{}").expect("a statement from before");
    let args = VerifyMslAccuracyChangesArgs {
        source: checked_in.clone(),
        baseline: checked_in.clone(),
        checked_in: Some(checked_in),
        out: Some(out.clone()),
    };
    msl_quality_baseline::run_accuracy_changes(&root, &args).expect("the statement is generated");
    assert!(!out.exists(), "a statement with no rise is deleted");
    msl_quality_baseline::run_accuracy_changes(&root, &args).expect("and stays absent");
    assert!(!out.exists());
}

/// In CI a shard and the merge must be given the promoted asset their run
/// fetched once; a focused run, or any run off CI, may download its own.
#[test]
fn shards_and_the_merge_in_ci_require_the_run_s_pinned_asset() {
    let shard = VerifyMslParityArgs {
        shard: Some("1/4".into()),
        ..VerifyMslParityArgs::default()
    };
    let merge = VerifyMslParityArgs {
        merge_shards: Some(PathBuf::from("target/msl/shards")),
        ..VerifyMslParityArgs::default()
    };
    for judged in [&shard, &merge] {
        let error = super::msl_quality_baseline::require_pinned_asset_in_ci(judged, true)
            .unwrap_err()
            .to_string();
        assert!(error.contains("--promoted-asset"), "{error}");
        super::msl_quality_baseline::require_pinned_asset_in_ci(judged, false).unwrap();
        let pinned = VerifyMslParityArgs {
            promoted_asset: Some(PathBuf::from("promoted.json")),
            ..judged.clone()
        };
        super::msl_quality_baseline::require_pinned_asset_in_ci(&pinned, true).unwrap();
        // The nightly lane judges against the checked-in baseline and reads
        // no promoted asset, so it has none to pin.
        let checked_in = VerifyMslParityArgs {
            no_remote_quality_baseline: true,
            ..judged.clone()
        };
        super::msl_quality_baseline::require_pinned_asset_in_ci(&checked_in, true).unwrap();
    }
    super::msl_quality_baseline::require_pinned_asset_in_ci(&VerifyMslParityArgs::default(), true)
        .unwrap();
}
