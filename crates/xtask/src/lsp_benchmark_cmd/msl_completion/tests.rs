use super::*;
use crate::verify_cmd::tests::cargo_target_directory::in_cargo_target_directory;

#[test]
fn built_lsp_binary_selects_only_the_configured_cargo_artifact() {
    in_cargo_target_directory(
        "lsp_benchmark_cmd::msl_completion::tests::built_lsp_binary_selects_only_the_configured_cargo_artifact",
        |root, target| {
            let expected = target.join("debug").join(exe_name("rumoca-lsp"));
            let default = root.join("target/debug").join(exe_name("rumoca-lsp"));
            if default != expected {
                fs::create_dir_all(default.parent().unwrap()).unwrap();
                fs::write(&default, "wrong build root").unwrap();
            }
            let error = built_lsp_binary(root).unwrap_err();
            assert_eq!(
                error.to_string(),
                format!("missing rumoca-lsp binary at {}", expected.display())
            );
            fs::create_dir_all(expected.parent().unwrap()).unwrap();
            fs::write(&expected, "selected Cargo artifact").unwrap();
            let actual = built_lsp_binary(root).unwrap();
            assert_eq!(actual, expected);
            assert_eq!(
                fs::read_to_string(actual).unwrap(),
                "selected Cargo artifact"
            );
        },
    );
}

fn read_json(path: &Path) -> Value {
    serde_json::from_slice(&fs::read(path).unwrap()).unwrap()
}

fn latest_attempt(store: &Path) -> PathBuf {
    let latest = read_json(&store.join("latest-attempt.json"));
    store.join(latest["runDirectory"].as_str().unwrap())
}

#[test]
fn failed_second_probe_cannot_replace_the_previous_runs_files() {
    let root = tempdir().unwrap();
    let store = root.path().join("target/lsp-msl-benchmark");
    let published = store.join("lsp-msl-completion-report.json");
    publication::run(root.path(), |dir| {
        fs::write(dir.join("first.jsonl"), "old")?;
        Ok(initial_report(vec!["old".into()]))
    })
    .unwrap();
    let first = fs::read(&published).unwrap();
    let previous = latest_attempt(&store);
    let failure = publication::run(root.path(), |dir| {
        assert_eq!(latest_attempt(&store), dir);
        assert_eq!(read_json(&dir.join("attempt.json"))["status"], "incomplete");
        fs::write(dir.join("first.jsonl"), "new")?;
        anyhow::bail!("second probe missing")
    })
    .unwrap_err();
    assert_eq!(failure.to_string(), "second probe missing");
    let failed = latest_attempt(&store);
    assert_eq!(read_json(&failed.join("attempt.json"))["status"], "failed");
    assert_eq!(
        fs::read_to_string(failed.join("first.jsonl")).unwrap(),
        "new"
    );
    assert_eq!(
        fs::read_to_string(previous.join("first.jsonl")).unwrap(),
        "old"
    );
    assert_eq!(fs::read(&published).unwrap(), first);

    publication::run(root.path(), |_| Ok(initial_report(vec!["next".into()]))).unwrap();
    let current = latest_attempt(&store);
    assert_ne!(current, previous);
    assert_eq!(read_json(&published)["modelicaPaths"][0], "next");
    assert_eq!(
        fs::read(&published).unwrap(),
        fs::read(current.join("attempt.json")).unwrap()
    );
    assert_eq!(fs::read(previous.join("attempt.json")).unwrap(), first);
}

#[test]
fn budget_miss_preserves_samples_without_promoting_the_attempt() {
    let root = tempdir().unwrap();
    let store = root.path().join("target/lsp-msl-benchmark");
    let published = store.join("lsp-msl-completion-report.json");
    publication::run(root.path(), |_| Ok(initial_report(Vec::new()))).unwrap();
    let first = fs::read(&published).unwrap();
    let mut samples = [1; WARM_LATENCY_SAMPLE_COUNT];
    samples[2] = LOCAL_COMPLETION_TARGET_MS + 1;
    samples[14] = LOCAL_COMPLETION_TARGET_MS + 2;
    publication::run(root.path(), |_| {
        let mut report = initial_report(Vec::new());
        report
            .lsp_api_validation
            .warm_latency_snapshot
            .measurements
            .push(build_warm_latency_measurement(
                "local completion",
                LOCAL_COMPLETION_TARGET_MS,
                &samples,
                None,
                Some("class_interface"),
            )?);
        Ok(report)
    })
    .unwrap();
    let result = read_json(&latest_attempt(&store).join("attempt.json"));
    assert_eq!(result["status"], "budgetMiss");
    let row = &result["lspApiValidation"]["warmLatencySnapshot"]["measurements"][0];
    assert_eq!(row["rawSamplesMs"], json!(samples));
    assert_eq!(row["p95Ms"], LOCAL_COMPLETION_TARGET_MS + 1);
    assert_eq!(row["withinBudget"], false);
    assert_eq!(fs::read(&published).unwrap(), first);
}
