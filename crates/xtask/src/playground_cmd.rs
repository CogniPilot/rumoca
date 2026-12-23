use anyhow::{Context, Result, bail};
use clap::{Args, ValueEnum};
use std::fs;
use std::path::Path;
use std::process::Command;
use xtask::web_assets;

use crate::{
    WasmBuildProfile, WasmVariant, build_wasm, ensure_wasm_deps, run_status, wasm_build_subdir_name,
};

pub(crate) fn stage_playground_vendor_assets(root: &Path) -> Result<()> {
    let source = web_assets::build_web_vendor_assets(root)?;
    let target = root.join("packages/playground/vendor");
    fs::remove_dir_all(&target).or_else(|error| {
        if error.kind() == std::io::ErrorKind::NotFound {
            Ok(())
        } else {
            Err(error)
        }
    })?;
    copy_dir_recursive(&source, &target)
}

/// Options of `cargo xtask playground test`.
#[derive(Debug, Args, Clone)]
pub(crate) struct PlaygroundTestArgs {
    /// Run one part of the gate; every part runs when omitted. Each part
    /// makes its own build, so CI runs them as parallel jobs.
    #[arg(long, value_enum)]
    pub(crate) part: Option<PlaygroundTestPart>,
}

/// The parts of the playground gate, in the order a whole run takes them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub(crate) enum PlaygroundTestPart {
    /// The guide tests of `rumoca-bind-wasm` with its default features.
    GuideTests,
    /// Every `rumoca-bind-wasm` test with all its features.
    WasmTests,
    /// The web unit tests and the Node smoke tests of a release bundle.
    Smoke,
}

pub(crate) fn run_test_gate(root: &Path, args: PlaygroundTestArgs) -> Result<()> {
    let runs = |part| args.part.is_none_or(|selected| selected == part);
    let mut runtime = Command::new("node");
    runtime
        .arg("packages/playground/tests/require_wasm_runtime.mjs")
        .current_dir(root);
    run_status(runtime)?;
    crate::modelica_dependency_cache::ensure_example_libraries(root, false)?;
    if runs(PlaygroundTestPart::GuideTests) {
        run_status(guide_tests_command(root))?;
    }
    if runs(PlaygroundTestPart::WasmTests) {
        run_status(wasm_tests_command(root))?;
    }
    if runs(PlaygroundTestPart::Smoke) {
        run_playground_smoke_check(root)?;
    }
    Ok(())
}

/// The guide tests of `rumoca-bind-wasm` with its default features.
fn guide_tests_command(root: &Path) -> Command {
    let mut guide_tests = Command::new("cargo");
    guide_tests
        .args([
            "test",
            "--locked",
            "-p",
            "rumoca-bind-wasm",
            "--lib",
            "user_guide_",
        ])
        .current_dir(root);
    guide_tests
}

/// Every `rumoca-bind-wasm` test with all its features.
fn wasm_tests_command(root: &Path) -> Command {
    let mut wasm_tests = Command::new("cargo");
    wasm_tests
        .arg("test")
        .arg("-p")
        .arg("rumoca-bind-wasm")
        .arg("--all-features")
        .arg("--verbose")
        .current_dir(root);
    wasm_tests
}

/// The release full-web bundle the playground serves when no build runs.
pub(crate) fn ensure_built_playground_bundle(root: &Path, pkg_subdir: &str) -> Result<()> {
    let bundle = crate::wasm_package_dist_dir(root)
        .join(pkg_subdir)
        .join("rumoca_bind_wasm.js");
    anyhow::ensure!(
        bundle.is_file(),
        "serving the playground without a build requires a built package; missing {}",
        bundle.display()
    );
    Ok(())
}

pub(crate) fn run_playground_smoke_check(root: &Path) -> Result<()> {
    stage_playground_vendor_assets(root)?;
    check_playground_js_syntax(root)?;
    check_playground_expected_sources(root)?;
    run_web_unit_tests(root)?;
    run_results_picker_smoke(root)?;
    run_single_threaded_wasm_smoke(root)
}

const WEB_UNIT_TEST_DIRS: [&str; 2] = ["packages/rumoca-web/tests", "packages/playground/tests"];

/// Every `*.test.mjs` node unit test of the browser runtime and the
/// playground, in a stable order.
fn web_unit_test_files(root: &Path) -> Result<Vec<String>> {
    let mut files = Vec::new();
    for dir in WEB_UNIT_TEST_DIRS {
        let entries = fs::read_dir(root.join(dir))
            .with_context(|| format!("failed to read web test directory {dir}"))?;
        for entry in entries {
            let name = entry?.file_name().to_string_lossy().into_owned();
            if name.ends_with(".test.mjs") {
                files.push(format!("{dir}/{name}"));
            }
        }
    }
    files.sort();
    Ok(files)
}

fn run_web_unit_tests(root: &Path) -> Result<()> {
    let files = web_unit_test_files(root)?;
    if files.is_empty() {
        bail!(
            "no web unit tests found under {}",
            WEB_UNIT_TEST_DIRS.join(", ")
        );
    }
    let mut cmd = Command::new("node");
    cmd.arg("--test").args(&files).current_dir(root);
    run_status(cmd)
}

fn run_results_picker_smoke(root: &Path) -> Result<()> {
    let mut cmd = Command::new("node");
    cmd.arg("packages/playground/tests/results_picker_smoke.mjs")
        .current_dir(root);
    run_status(cmd)
}

fn check_playground_js_syntax(root: &Path) -> Result<()> {
    let js_checks = [
        "packages/playground/src/main.js",
        "packages/playground/src/modules/command_palette.js",
        "packages/playground/src/modules/assistant/agent.js",
        "packages/playground/src/modules/assistant/host.js",
        "packages/playground/src/modules/assistant/index.js",
        "packages/playground/src/modules/assistant/panel.js",
        "packages/playground/src/modules/assistant/session.js",
        "packages/playground/src/modules/default_workspace.js",
        "packages/playground/src/modules/diagnostics_panel.js",
        "packages/playground/src/modules/file_actions.js",
        "packages/playground/src/modules/monaco_setup.js",
        "packages/playground/src/modules/result_file_editor.js",
        "packages/playground/src/modules/scenario_config_editor.js",
        "packages/playground/src/modules/workspace_fs.js",
        "packages/rumoca-web/runtime/rumoca_worker.js",
        "packages/rumoca-web/runtime/rumoca_runtime.js",
        "packages/rumoca-web/runtime/rumoca_interactive.js",
        "packages/rumoca-web/runtime/flight_view.js",
        "packages/rumoca-web/runtime/rumoca_touch_controls.js",
        "packages/rumoca-web/runtime/modelica_language.js",
        "packages/rumoca-web/runtime/parse_worker.js",
        "packages/rumoca-web/runtime/rumoca_gpu.js",
        "packages/rumoca-web/runtime/rumoca_diffsol.js",
        "packages/rumoca-web/viz/visualization_shared.js",
        "packages/rumoca-web/viz/results_app.js",
        "packages/rumoca-web/viz/results_mount.js",
        "docs/user-guide/live/rumoca-live.js",
    ];
    for file in js_checks {
        let mut cmd = Command::new("node");
        cmd.arg("--check").arg(file).current_dir(root);
        run_status(cmd)?;
    }
    Ok(())
}

fn check_playground_expected_sources(root: &Path) -> Result<()> {
    ensure_any_file_contains(
        root,
        &[
            "packages/playground/src/modules/diagnostics_panel.js",
            "packages/playground/index.html",
        ],
        "diagnostic-quick-fix",
    )?;
    ensure_any_file_contains(
        root,
        &[
            "packages/playground/src/main.js",
            "packages/playground/src/modules/diagnostics_panel.js",
        ],
        "triggerModelicaQuickFix",
    )?;
    ensure_any_file_contains(
        root,
        &[
            "packages/playground/src/main.js",
            "packages/playground/src/modules/diagnostics_panel.js",
        ],
        "triggerQuickFixAtCursor",
    )?;
    ensure_any_file_contains(
        root,
        &["packages/playground/src/modules/package_archive_controller.js"],
        "rumoca-cache/package-archives/v2/",
    )?;
    ensure_any_file_contains(
        root,
        &["packages/playground/src/modules/package_archive_controller.js"],
        "Discarding stale package-archive binary cache",
    )
}

fn run_single_threaded_wasm_smoke(root: &Path) -> Result<()> {
    let smoke_rayon = false;
    ensure_wasm_deps(root)?;
    build_wasm(
        root,
        WasmBuildProfile::Release,
        WasmVariant::FullWeb,
        smoke_rayon,
        false,
        false,
    )?;
    let pkg_subdir =
        wasm_build_subdir_name(WasmBuildProfile::Release, WasmVariant::FullWeb, smoke_rayon);
    run_wasm_simulation_smoke(root, &pkg_subdir)?;
    run_wasm_source_root_smoke(root, &pkg_subdir)
}

fn copy_dir_recursive(source: &Path, target: &Path) -> Result<()> {
    fs::create_dir_all(target).with_context(|| format!("failed to create {}", target.display()))?;
    for entry in
        fs::read_dir(source).with_context(|| format!("failed to read {}", source.display()))?
    {
        let entry =
            entry.with_context(|| format!("failed to read entry in {}", source.display()))?;
        let source_path = entry.path();
        let target_path = target.join(entry.file_name());
        if source_path.is_dir() {
            copy_dir_recursive(&source_path, &target_path)?;
        } else {
            fs::copy(&source_path, &target_path).with_context(|| {
                format!(
                    "failed to copy {} to {}",
                    source_path.display(),
                    target_path.display()
                )
            })?;
        }
    }
    Ok(())
}

fn run_wasm_simulation_smoke(root: &Path, pkg_subdir: &str) -> Result<()> {
    let mut wasm_smoke = Command::new("node");
    wasm_smoke
        .arg("packages/playground/tests/simulate_smoke.mjs")
        .arg("--pkg-subdir")
        .arg(pkg_subdir)
        .current_dir(root);
    run_status(wasm_smoke)
}

fn run_wasm_source_root_smoke(root: &Path, pkg_subdir: &str) -> Result<()> {
    for script in [
        "packages/playground/tests/source_root_smoke.mjs",
        "packages/playground/tests/target_render_smoke.mjs",
    ] {
        let mut wasm_smoke = Command::new("node");
        wasm_smoke
            .arg(script)
            .arg("--pkg-subdir")
            .arg(pkg_subdir)
            .current_dir(root);
        run_status(wasm_smoke)?;
    }
    Ok(())
}

fn ensure_any_file_contains(root: &Path, files: &[&str], needle: &str) -> Result<()> {
    for file in files {
        let path = root.join(file);
        let contents = fs::read_to_string(&path)
            .with_context(|| format!("failed to read smoke-check file {}", path.display()))?;
        if contents.contains(needle) {
            return Ok(());
        }
    }

    bail!(
        "expected to find `{needle}` in one of: {}",
        files.join(", ")
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    fn argv(command: &Command) -> Vec<String> {
        std::iter::once(command.get_program())
            .chain(command.get_args())
            .map(|arg| arg.to_string_lossy().into_owned())
            .collect()
    }

    #[test]
    fn the_test_parts_build_rumoca_bind_wasm_with_their_own_features() {
        let root = Path::new("/workspace");
        let guide = guide_tests_command(root);
        assert_eq!(
            argv(&guide),
            [
                "cargo",
                "test",
                "--locked",
                "-p",
                "rumoca-bind-wasm",
                "--lib",
                "user_guide_"
            ]
        );
        assert_eq!(guide.get_current_dir(), Some(root));
        let wasm = wasm_tests_command(root);
        assert_eq!(
            argv(&wasm),
            [
                "cargo",
                "test",
                "-p",
                "rumoca-bind-wasm",
                "--all-features",
                "--verbose"
            ]
        );
        assert_eq!(wasm.get_current_dir(), Some(root));
    }

    /// Every part runs the Node runtime check first, so a checkout without it
    /// stops the gate there, before any library fetch or build.
    #[test]
    fn every_part_stops_at_a_failed_runtime_check() {
        let root = tempfile::tempdir().unwrap();
        let parts = [
            None,
            Some(PlaygroundTestPart::GuideTests),
            Some(PlaygroundTestPart::WasmTests),
            Some(PlaygroundTestPart::Smoke),
        ];
        for part in parts {
            let error = run_test_gate(root.path(), PlaygroundTestArgs { part })
                .expect_err("the runtime check script is missing");
            assert!(
                format!("{error:#}").contains("require_wasm_runtime.mjs"),
                "{part:?}: {error:#}"
            );
            assert!(!root.path().join("target").exists(), "{part:?}");
        }
    }

    fn write(root: &Path, rel: &str) {
        let path = root.join(rel);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, "").unwrap();
    }

    /// Serving without a build refuses a missing bundle, naming it, and
    /// accepts a built one.
    #[test]
    fn serving_without_a_build_requires_the_built_bundle() {
        let root = tempfile::tempdir().unwrap();
        let error = ensure_built_playground_bundle(root.path(), "release-full-web")
            .expect_err("a missing bundle is refused");
        let message = error.to_string();
        assert!(
            message.contains("release-full-web") && message.contains("rumoca_bind_wasm.js"),
            "{message}"
        );
        write(
            root.path(),
            "packages/rumoca/dist/release-full-web/rumoca_bind_wasm.js",
        );
        ensure_built_playground_bundle(root.path(), "release-full-web")
            .expect("a built bundle is served");
    }

    /// Only `*.test.mjs` files are collected, from both directories, sorted.
    #[test]
    fn web_unit_tests_are_collected_from_both_directories_in_order() {
        let root = tempfile::tempdir().unwrap();
        write(root.path(), "packages/playground/tests/b.test.mjs");
        write(root.path(), "packages/playground/tests/smoke.mjs");
        write(root.path(), "packages/rumoca-web/tests/a.test.mjs");
        write(root.path(), "packages/rumoca-web/tests/helper.js");
        assert_eq!(
            web_unit_test_files(root.path()).unwrap(),
            [
                "packages/playground/tests/b.test.mjs",
                "packages/rumoca-web/tests/a.test.mjs",
            ]
        );
    }

    #[test]
    fn a_missing_web_test_directory_is_an_error() {
        let root = tempfile::tempdir().unwrap();
        write(root.path(), "packages/rumoca-web/tests/a.test.mjs");
        let err = web_unit_test_files(root.path()).unwrap_err();
        assert!(
            err.to_string().contains("packages/playground/tests"),
            "{err}"
        );
    }

    /// An empty test set is refused before any runner starts.
    #[test]
    fn no_web_unit_tests_is_refused() {
        let root = tempfile::tempdir().unwrap();
        fs::create_dir_all(root.path().join("packages/rumoca-web/tests")).unwrap();
        fs::create_dir_all(root.path().join("packages/playground/tests")).unwrap();
        let err = run_web_unit_tests(root.path()).unwrap_err();
        assert!(err.to_string().contains("no web unit tests found"), "{err}");
    }
}
