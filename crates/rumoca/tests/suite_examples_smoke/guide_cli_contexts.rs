//! Guide CLI contracts, selected by `cargo xtask verify examples`.

mod teaching_projects;

use std::path::{Path, PathBuf};
use std::process::Command;

use serde::Deserialize;

#[derive(Deserialize)]
struct Entry {
    page: String,
    source_sha256: String,
    profile: String,
    argv: Vec<Vec<String>>,
}

impl Entry {
    /// The page and the start of the content digest the example is
    /// inventoried under.
    fn location(&self) -> String {
        format!("{} ({})", self.page, &self.source_sha256[..12])
    }
}

fn repository_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")
}

fn python() -> Command {
    let mut command = Command::new("python");
    command.env("PYTHONDONTWRITEBYTECODE", "1");
    command
}

fn entries(mode: &str) -> Vec<Entry> {
    let output = python()
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/suite_examples_smoke/guide_cli_contexts/inventory_probe.py"),
        )
        .arg(repository_root())
        .arg(mode)
        .output()
        .expect("Python is a required example-smoke prerequisite");
    assert!(
        output.status.success(),
        "stdout:\n{}\nstderr:\n{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    serde_json::from_slice(&output.stdout).expect("validated source span inventory")
}

// Every reviewed bash span has a declared handler. New commands must be assigned
// a teaching context or their real execution owner, rather than silently skipped.
fn reviewed(entry: &Entry) -> bool {
    matches!(
        (entry.page.as_str(), entry.profile.as_str()),
        (
            "codegen/custom-targets.md"
                | "codegen/optimal-control.md"
                | "language/support-status.md"
                | "simulation/inspect.md",
            "project-template-bash"
        ) | (
            "codegen/compute-identification.md"
                | "codegen/targets.md"
                | "fea/aca01.md"
                | "getting-started/first-model.md"
                | "simulation/bouncing-ball.md"
                | "simulation/canyon-run.md"
                | "simulation/cartpole.md"
                | "simulation/hardware.md"
                | "simulation/interactive.md"
                | "simulation/policy-training.md"
                | "simulation/reusable-booster-landing.md"
                | "simulation/running.md"
                | "simulation/scenario-tomls.md"
                | "simulation/stdio-session.md",
            "executable-command-bash"
        ) | (
            "codegen/galec-efmi.md"
                | "getting-started/quickstart.md"
                | "language/libraries.md"
                | "simulation/ecs-worlds.md"
                | "tools/cli.md",
            "project-template-bash" | "executable-command-bash"
        ) | (
            "simulation/importing-robots.md",
            "project-template-bash" | "robot-import-bash"
        ) | (
            "language/neural-odes.md",
            "executable-command-bash" | "executable-benchmark-bash"
        ) | (
            "tools/fmt-lint.md",
            "project-template-bash" | "executable-tool-bash"
        ) | (
            "getting-started/installation.md" | "tools/python.md" | "simulation/canyon-run.md",
            "environment-setup-bash"
        ) | (
            "simulation/canyon-run.md" | "simulation/cartpole.md",
            "executable-rl-command-bash"
        )
    )
}

#[test]
fn bash_sources_have_valid_syntax() {
    assert_eq!(entries("syntax").len(), 100);
}

#[test]
fn cli_commands_use_declared_teaching_contexts() {
    let entries = entries("argv");
    let mut parsed = 0;
    for entry in &entries {
        let owner = execution_owner(entry);
        eprintln!("{}: {owner}", entry.location());
        assert!(matches!(
            entry.profile.as_str(),
            "project-template-bash"
                | "environment-setup-bash"
                | "executable-command-bash"
                | "executable-tool-bash"
                | "executable-benchmark-bash"
                | "executable-rl-command-bash"
                | "robot-import-bash"
        ));
        for argv in &entry.argv {
            let result = rumoca::cli::parse_args(argv.iter().cloned());
            if argv == &["--help"] || argv == &["--version"] {
                assert!(
                    result.is_err(),
                    "Clap displays help/version without dispatch"
                );
            } else {
                assert!(result.is_ok(), "{} {argv:?}: {result:?}", entry.location());
            }
            parsed += 1;
        }
    }
    assert_eq!(parsed, 91, "review changes to the original CLI argv roster");
    teaching_projects::execute(&entries);
    teaching_projects::first_model();
    teaching_projects::aca01(&entries);
    eprintln!(
        "{} reviewed Bash blocks and {parsed} CLI argument lists parsed",
        entries.len()
    );
}

fn execution_owner(entry: &Entry) -> &'static str {
    assert!(reviewed(entry), "unhandled {}", entry.location());
    if teaching_projects::selected(entry) {
        return "actual disposable CLI teaching project";
    }
    match (entry.page.as_str(), entry.profile.as_str()) {
        (_, "executable-rl-command-bash") => {
            "required wheel RL guide: authored Python argv, no training"
        }
        ("simulation/canyon-run.md", "environment-setup-bash") => {
            "setup syntax only; native server argv belongs to the wheel RL guide"
        }
        ("getting-started/first-model.md", _) => {
            "actual HangingMass direct/scenario CLI and analytic trace"
        }
        ("fea/aca01.md", _) => "actual ACA01 scenario CLI and signed static outputs",
        ("simulation/importing-robots.md", "robot-import-bash") => {
            "CI robot-import verification: these importers on these fixtures, no CLI argv"
        }
        ("codegen/compute-identification.md", _) => {
            "device calibration on the reader's CPU or GPU: xtask argv, no CLI argv to parse here"
        }
        ("simulation/policy-training.md", _) => {
            "Lab dependency install and local launcher: shell syntax only, no CLI argv to parse here"
        }
        ("simulation/hardware.md", _) => {
            "Lab installer syntax and CLI argv only. Calibration requires the installed Lab helper."
        }
        ("simulation/bouncing-ball.md", _) => {
            "ContactSensitivity CLI arguments and shell syntax for the optional CUDA benchmark"
        }
        ("simulation/stdio-session.md", _) => "actual exact Python controller and JSON transcript",
        ("language/neural-odes.md", "executable-benchmark-bash") => {
            "required installed-wheel guide benchmark: actual Backprop1k/JAX"
        }
        ("getting-started/installation.md" | "tools/python.md", _) => {
            "installation syntax; passive CLI argv only, no installer execution"
        }
        ("language/libraries.md", "executable-command-bash") => {
            "required examples CI dependency staging"
        }
        ("codegen/galec-efmi.md", "executable-command-bash") => {
            "required guide actual GALEC model export"
        }
        ("simulation/ecs-worlds.md", "executable-command-bash") => {
            "Renderer export CLI arguments and syntax of the standalone shader build"
        }
        ("simulation/ecs-worlds.md", _) => {
            "Bevy host argv; caller supplies the FMU the Bevy host guide builds"
        }
        (_, _) if entry.profile == "project-template-bash" => {
            "original CLI argv; caller supplies model/library/configuration paths"
        }
        ("simulation/interactive.md" | "simulation/reusable-booster-landing.md", _) => {
            "required guide browser/scenario runtime owner; CLI argv parsed here"
        }
        _ => "required guide scenario/model runtime owner; CLI argv parsed here",
    }
}

#[test]
fn stdio_controller_follows_the_sampled_curve() {
    let output = python()
        .arg(
            Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("tests/suite_examples_smoke/guide_cli_contexts/stdio_controller.py"),
        )
        .arg(repository_root())
        .arg(env!("CARGO_BIN_EXE_rumoca"))
        .output()
        .expect("run the exact guide Python controller against the actual CLI");
    assert!(
        output.status.success(),
        "stdout={}\nstderr={}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    eprintln!("{}", String::from_utf8_lossy(&output.stdout));
}
