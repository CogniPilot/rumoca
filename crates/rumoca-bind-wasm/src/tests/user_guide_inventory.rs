//! Finite execution owners for the exact guide fence inventory.

use super::user_guide_sources::{markdown_fences, repository_root};
use serde_json::Value;
use sha2::{Digest, Sha256};

fn profile_owner(profile: &Value, language: &str, page: &str) -> Result<&'static str, String> {
    let class = profile["classification"]
        .as_str()
        .ok_or("missing classification")?;
    let owner = profile["owner"].as_str().ok_or("missing owner")?;
    let allowed = match (language, class) {
        ("bash", "executable-rl-command") | ("python", "executable-rl-context")
            if matches!(page, "simulation/canyon-run.md" | "simulation/cartpole.md") =>
        {
            "python-rl-guide"
        }
        ("bash", "project-template" | "executable-command" | "executable-tool") => "cli-context",
        ("bash", "executable-benchmark") => "neural-benchmark",
        ("bash", "environment-setup") => "package-install",
        ("toml", "configuration-context") => "guide-toml",
        ("toml", "cargo-manifest") => "guide-cargo",
        ("toml", "target-manifest") => "guide-target-manifest",
        ("toml", "target-policy") => "guide-target-policy",
        ("bash", "executable-import") if page == "simulation/importing-robots.md" => "robot-import",
        ("js", "executable-visualizer") => "book-browser",
        ("python" | "sh" | "julia", "control-lab")
            if page == "simulation/f16-control-design.md" =>
        {
            "f16-control-lab"
        }
        ("rust", "executable-context") => "opt-rhs",
        ("python", "executable-context") if page == "simulation/stdio-session.md" => "cli-stdio",
        ("python" | "cmake", "executable-context") => "python-guide",
        ("text", "executable-notebook") if page == "tools/python.md" => "python-guide",
        ("text", "explanatory-output") => "displayed-output",
        ("xml", "explanatory-output") => "metadata-output",
        ("json", "explanatory-output") => "protocol-output",
        _ => {
            return Err(format!(
                "unsupported guide classification {language}/{class}"
            ));
        }
    };
    if owner != allowed {
        return Err(format!(
            "{language}/{class} requires {allowed}, got {owner}"
        ));
    }
    if profile["scope"]
        .as_str()
        .is_none_or(|scope| scope.is_empty())
    {
        return Err("missing proof scope".to_owned());
    }
    Ok(allowed)
}

fn require_source(path: &str, marker: &str) {
    let text = std::fs::read_to_string(repository_root().join(path))
        .unwrap_or_else(|error| panic!("required guide owner {path}: {error}"));
    assert!(
        text.contains(marker),
        "required guide owner {path} lost {marker}"
    );
}

fn require_neural_benchmark() {
    require_source(
        "crates/rumoca-bind-python/tests/benchmark_test.py",
        "def run_actual_benchmark(",
    );
    require_source(
        "crates/rumoca-bind-python/tests/wheel_test.py",
        "\"guide_test.py\", \"guide_scenario_test.py\", \"benchmark_test.py\"",
    );
    require_source(".github/workflows/ci.yml", "export_args=(--require-guide)");
    require_source(
        ".github/workflows/ci.yml",
        "cargo xtask python test --wheel",
    );
}

fn require_browser_owner() {
    require_source(
        "packages/playground/tests/browser_launcher.mjs",
        "info.isFallbackAdapter",
    );
    for script in [
        "book_live_smoke.mjs",
        "fixedwing_book_smoke.mjs",
        "interactive_scenario_parameters_smoke.mjs",
        "user_guide_scenarios_smoke.mjs",
    ] {
        require_source(
            &format!("packages/playground/tests/{script}"),
            "launchGuideBrowser",
        );
    }
    require_source(
        "packages/playground/tests/user_guide_scenarios_smoke.mjs",
        "linked-scenarios.json",
    );
    require_source(
        "packages/playground/tests/user_guide_browser.mjs",
        "\"user_guide_scenarios_smoke.mjs\"",
    );
    require_source(
        "packages/playground/tests/book_live_smoke.mjs",
        "All mandatory book checks passed",
    );
    require_source(
        "packages/playground/tests/user_guide_browser.mjs",
        "\"book_live_smoke.mjs\", \"fixedwing_book_smoke.mjs\"",
    );
    require_source(
        ".github/workflows/ci.yml",
        "node packages/playground/tests/user_guide_browser.mjs",
    );
}

/// A guide config-fragment owner: `test` in the config fragment tests, which
/// the playground gate runs.
fn require_config_fragment_owner(test: &str) {
    require_source(
        "crates/rumoca-bind-wasm/src/tests/user_guide_config_fragment_tests.rs",
        test,
    );
    require_source(
        "crates/rumoca-bind-wasm/src/tests.rs",
        "mod user_guide_config_fragment_tests;",
    );
    require_source(".github/workflows/ci.yml", "cargo xtask playground test");
}

fn require_execution_owner(owner: &str) {
    match owner {
        "neural-benchmark" => require_neural_benchmark(),
        "cli-context" => {
            require_source(
                "crates/rumoca/tests/suite_examples_smoke/guide_cli_contexts.rs",
                "fn cli_commands_use_declared_teaching_contexts(",
            );
            require_source(
                "crates/rumoca/tests/suite_examples_smoke/main.rs",
                "mod guide_cli_contexts;",
            );
            require_examples_in_ci();
        }
        "package-install" => {
            require_source(
                "crates/rumoca/tests/suite_examples_smoke/guide_cli_contexts.rs",
                "fn bash_sources_have_valid_syntax(",
            );
            require_source(".github/workflows/ci.yml", "build-python-wheels:");
        }
        "cli-stdio" => {
            require_source(
                "crates/rumoca/tests/suite_examples_smoke/guide_cli_contexts.rs",
                "fn stdio_controller_follows_the_sampled_curve(",
            );
            require_source(
                "crates/rumoca/tests/suite_examples_smoke/main.rs",
                "mod guide_cli_contexts;",
            );
            require_examples_in_ci();
        }
        "guide-toml" => require_config_fragment_owner(
            "fn user_guide_toml_fragments_parse_in_their_documented_configuration_context(",
        ),
        "guide-cargo" => require_config_fragment_owner(
            "fn user_guide_cargo_excerpts_name_a_workspace_crate_from_this_repository(",
        ),
        "guide-target-manifest" => require_config_fragment_owner(
            "fn user_guide_target_manifest_excerpts_parse_as_a_dae_target(",
        ),
        "guide-target-policy" => require_config_fragment_owner(
            "fn user_guide_target_policy_excerpts_parse_in_a_solve_target(",
        ),
        "robot-import" => {
            require_source(
                "crates/xtask/src/verify_cmd/robot_import.rs",
                "(\"hcdf\", \"linkage.hcdf\", \"MassLoop\"),",
            );
            require_source(
                ".github/workflows/ci.yml",
                "cargo xtask verify robot-import",
            );
        }
        "opt-rhs" => {
            require_source(
                "crates/rumoca-opt/src/tests.rs",
                "fn user_guide_rhs_fit_uses_the_authored_neural_model(",
            );
            require_source(".github/workflows/ci.yml", "cargo xtask verify workspace");
        }
        "python-rl-guide" => {
            require_source(
                "crates/rumoca-bind-python/tests/guide_rl_test.py",
                "def test_rl_guide_fences(",
            );
            require_source(
                "crates/rumoca-bind-python/tests/wheel_test.py",
                "tests.append(\"guide_rl_test.py\")",
            );
            require_source(".github/workflows/ci.yml", "export_args=(--require-guide)");
        }
        "python-guide" => {
            require_source(
                "crates/rumoca-bind-python/tests/guide_scenario_test.py",
                "def test_guide_cmake_fences(",
            );
            require_source(
                "crates/rumoca-bind-python/tests/guide_test.py",
                "def test_guide_python_fences(",
            );
            require_source(
                "crates/rumoca-bind-python/tests/guide_test.py",
                "def test_guide_notebook_cell(",
            );
            require_source(
                "crates/rumoca-bind-python/tests/wheel_test.py",
                "\"guide_test.py\", \"guide_scenario_test.py\"",
            );
            require_source("crates/xtask/src/python_cmd.rs", "--require-guide");
            require_source(
                "crates/xtask/src/verify_cmd.rs",
                "&[\"python\", \"test\", \"--require-guide\"]",
            );
            require_source(".github/workflows/ci.yml", "export_args=(--require-guide)");
            require_source(
                ".github/workflows/ci.yml",
                "cargo xtask python test --wheel",
            );
        }
        "f16-control-lab" => {
            require_source("packages/playground/labs/f16/build.mjs", "checkGuideCells(");
            require_source(
                ".github/workflows/ci.yml",
                "node packages/playground/labs/f16/build.mjs",
            );
        }
        "book-browser" => require_browser_owner(),
        "displayed-output" | "metadata-output" | "protocol-output" => {}
        _ => panic!("unregistered guide owner {owner}"),
    }
}

fn check_model_contexts(inventory: &Value) {
    let contexts = inventory["contexts"]
        .as_object()
        .expect("authored CLI contexts");
    assert_eq!(contexts.len(), 2, "review new teaching model contexts");
    let fences = markdown_fences();
    for (key, model) in [
        ("stdio-plant", "Plant"),
        ("first-hanging-mass", "HangingMass"),
    ] {
        let entry = &contexts[key];
        let page = entry["page"].as_str().unwrap();
        let fence = fences
            .iter()
            .find(|fence| {
                fence.page == repository_root().join("docs/user-guide/src").join(page)
                    && entry["source_sha256"] == source_digest(&fence.source)
            })
            .expect("authored model context must identify an actual fence");
        assert_eq!(fence.language, "modelica");
        assert_eq!(fence.model_name().as_deref(), Some(model));
        assert_eq!(entry["source_line_count"], fence.source_line_count);
    }
}

/// The key an example is inventoried under: its content, not its line, so
/// that prose added above an example leaves the inventory valid.
fn source_digest(source: &str) -> String {
    format!("{:x}", Sha256::digest(source.as_bytes()))
}

#[test]
fn user_guide_other_language_inventory_rejects_unclassified_or_changed_examples() {
    let inventory =
        std::fs::read_to_string(repository_root().join(
            "crates/rumoca-bind-wasm/src/tests/fixtures/user_guide/non-modelica-inventory.json",
        ))
        .unwrap();
    let inventory: Value = serde_json::from_str(&inventory).unwrap();
    assert_eq!(inventory["schema"], 3);
    check_model_contexts(&inventory);
    let entries = inventory["entries"].as_array().unwrap();
    let fences: Vec<_> = markdown_fences()
        .into_iter()
        .filter(|fence| fence.language != "modelica")
        .collect();
    assert_eq!(fences.len(), 164, "review newly added guide contexts");
    assert_eq!(
        entries.len(),
        fences.len(),
        "every fence needs an execution owner"
    );
    let mut owners = std::collections::BTreeSet::new();
    for (fence, entry) in fences.into_iter().zip(entries) {
        let source_root = repository_root().join("docs/user-guide/src");
        let page = fence
            .page
            .strip_prefix(source_root)
            .unwrap()
            .to_str()
            .unwrap();
        assert_eq!(entry["page"], page);
        assert_eq!(
            entry["source_sha256"],
            source_digest(&fence.source),
            "{page}:{}",
            fence.line
        );
        assert_eq!(entry["source_line_count"], fence.source_line_count);
        assert_eq!(entry["language"], fence.language);
        let key = entry["profile"].as_str().expect("classified example");
        let owner = profile_owner(&inventory["profiles"][key], &fence.language, page)
            .unwrap_or_else(|error| panic!("{page}:{}: {error}", fence.line));
        if fence.source.starts_with("%%modelica ") {
            assert_eq!(key, "executable-notebook-text");
            assert_eq!(owner, "python-guide");
        }
        owners.insert(owner);
    }
    for owner in owners {
        require_execution_owner(owner);
    }
}

#[test]
fn user_guide_inventory_rejects_unknown_or_missing_execution_owners() {
    let rl = serde_json::json!({"classification":"executable-rl-context", "owner":"python-rl-guide", "scope":"exact displayed source and safe function contexts; no native training"});
    assert_eq!(
        profile_owner(&rl, "python", "simulation/canyon-run.md"),
        Ok("python-rl-guide")
    );
    assert!(profile_owner(&rl, "python", "tools/python.md").is_err());
    assert!(profile_owner(&rl, "bash", "simulation/cartpole.md").is_err());
    let notebook = serde_json::json!({"classification":"executable-notebook", "owner":"python-guide", "scope":"actual IPython cell"});
    assert_eq!(
        profile_owner(&notebook, "text", "tools/python.md"),
        Ok("python-guide")
    );
    assert!(profile_owner(&notebook, "text", "simulation/running.md").is_err());
    let syntax_only = serde_json::json!({"classification":"executable-benchmark", "owner":"cli-context", "scope":"syntax alone"});
    assert!(profile_owner(&syntax_only, "bash", "language/neural-odes.md").is_err());
    let profile = serde_json::json!({"classification": "executable-context", "owner": "someone", "scope": "not proof"});
    assert!(profile_owner(&profile, "python", "tools/python.md").is_err());
    let profile = serde_json::json!({"classification": "executable-context", "scope": "not proof"});
    assert!(profile_owner(&profile, "python", "tools/python.md").is_err());
    let profile = serde_json::json!({"classification": "placeholder", "owner": "displayed-output", "scope": "not proof"});
    assert!(profile_owner(&profile, "python", "tools/python.md").is_err());
    assert!(profile_owner(&serde_json::Value::Null, "bash", "tools/cli.md").is_err());
}

/// The example smoke tests (the guide's CLI contexts) run in CI as part of the
/// one workspace test build: ci.yml runs `verify workspace`, and that build
/// carries the examples-smoke-tests feature.
fn require_examples_in_ci() {
    require_source(".github/workflows/ci.yml", "cargo xtask verify workspace");
    require_source(
        "crates/xtask/src/test_cmd.rs",
        "\"rumoca/examples-smoke-tests\"",
    );
}
