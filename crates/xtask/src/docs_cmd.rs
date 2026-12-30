use anyhow::{Context, Result};
use clap::{Args, Subcommand, ValueEnum};
use serde_json::json;
use sha2::{Digest, Sha256};
use std::fs;
use std::path::Path;
use std::process::Command;

use crate::{run_status, static_server};

const USER_GUIDE_DIR: &str = "docs/user-guide";
const DEV_GUIDE_DIR: &str = "docs/dev-guide";
const USER_GUIDE_REPO_EXAMPLES_DIR: &str = "docs/user-guide/book/repo-examples";
const USER_GUIDE_URL: &str = "/docs/user-guide/book/";
const DEV_GUIDE_URL: &str = "/docs/dev-guide/book/";
const SOURCE_ROOTS_DIR: &str = "source-roots";
const SOURCE_ROOT_CACHE_FILE: &str = "cache.bin.gz";
const WORKSPACE_CONFIG_FILE: &str = "rumoca-workspace.toml";
/// The library audio effects the guide's pages play, as (packaged effect,
/// file in the built user guide). They are staged into the built book, so the
/// guide's sources hold no copy of them.
const USER_GUIDE_AUDIO: &[(&str, &str)] = &[
    (
        "modelica/packs/RumPakStd/Resources/Audio/Effects/mild-wind.opus",
        "docs/user-guide/book/assets/balloon/wind.opus",
    ),
    (
        "modelica/packs/RumPakStd/Resources/Audio/Effects/balloon-burner.opus",
        "docs/user-guide/book/assets/balloon/burner.opus",
    ),
];

struct DocsSourceRoot {
    key: &'static str,
    source: &'static str,
    matches: &'static [&'static str],
}

// Cache dependencies only; scenario/editor models are supplied as workspace input.
const DOCS_SOURCE_ROOTS: &[DocsSourceRoot] = &[
    DocsSourceRoot {
        key: "examples/reinforcement_learning/NeuralNetwork.mo",
        source: "examples/reinforcement_learning/NeuralNetwork.mo",
        matches: &["examples/reinforcement_learning/NeuralNetwork.mo"],
    },
    DocsSourceRoot {
        key: "examples/reinforcement_learning/cartpole/CartPole.mo",
        source: "examples/reinforcement_learning/cartpole/CartPole.mo",
        matches: &["examples/reinforcement_learning/cartpole/CartPole.mo"],
    },
    DocsSourceRoot {
        key: "modelica/Rumoca",
        source: "modelica/Rumoca",
        matches: &["modelica/Rumoca"],
    },
    DocsSourceRoot {
        key: "target/msl/ModelicaStandardLibrary-4.1.0",
        source: "target/msl/ModelicaStandardLibrary-4.1.0",
        matches: &[
            "target/msl/ModelicaStandardLibrary-4.1.0",
            "ModelicaStandardLibrary-4.1.0",
        ],
    },
    DocsSourceRoot {
        key: "target/cmm/CMM-a642c381",
        source: "target/cmm/CMM-a642c381",
        matches: &["target/cmm/CMM-a642c381", "CMM-a642c381"],
    },
];

#[derive(Debug, Args, Clone)]
pub(crate) struct DocsArgs {
    #[command(subcommand)]
    pub(crate) command: DocsCommand,
}

#[derive(Debug, Subcommand, Clone, PartialEq, Eq)]
pub(crate) enum DocsCommand {
    /// Build mdBook user/developer guides
    Build(DocsBuildArgs),
    /// Build and serve the mdBook guides locally
    Serve(DocsServeArgs),
}

#[derive(Debug, Args, Clone, PartialEq, Eq)]
pub(crate) struct DocsBuildArgs {
    /// Book to build
    #[arg(long, value_enum, default_value_t = DocsBook::All)]
    pub(crate) book: DocsBook,
}

#[derive(Debug, Args, Clone, PartialEq, Eq)]
pub(crate) struct DocsServeArgs {
    /// Book to build before serving
    #[arg(long, value_enum, default_value_t = DocsBook::All)]
    pub(crate) book: DocsBook,
    /// Override serve port (default: PORT env or 8080)
    #[arg(long)]
    pub(crate) port: Option<u16>,
    /// Serve existing book output without rebuilding first
    #[arg(long)]
    pub(crate) skip_build: bool,
    /// Do not build a missing WASM package for live examples
    #[arg(long)]
    pub(crate) skip_wasm_build: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub(crate) enum DocsBook {
    All,
    User,
    Dev,
}

pub(crate) fn run(args: DocsArgs, root: &Path) -> Result<()> {
    match args.command {
        DocsCommand::Build(args) => build_books(root, args.book),
        DocsCommand::Serve(args) => serve(root, args),
    }
}

pub(crate) fn check(root: &Path) -> Result<()> {
    run_rustdoc(root)?;
    build_books(root, DocsBook::All)
}

fn serve(root: &Path, args: DocsServeArgs) -> Result<()> {
    if !args.skip_wasm_build {
        crate::ensure_docs_wasm_package(root)?;
    }
    if !args.skip_build {
        build_books(root, args.book)?;
    }
    let urls = urls_for_book(args.book);
    static_server::serve_with_options(
        root,
        static_server::ServeOptions {
            explicit_port: args.port,
            editor_pkg_subdir: None,
            default_path: default_path_for_book(args.book),
            urls: &urls,
        },
    )
}

fn build_books(root: &Path, book: DocsBook) -> Result<()> {
    for book_dir in book_dirs(book) {
        run_mdbook(root, book_dir)?;
        if *book_dir == USER_GUIDE_DIR {
            stage_user_guide_repo_examples(root)?;
            stage_user_guide_prebuilt_example(root)?;
            stage_user_guide_audio(root)?;
        }
    }
    Ok(())
}

fn stage_user_guide_audio(root: &Path) -> Result<()> {
    for (effect, staged) in USER_GUIDE_AUDIO {
        let target = root.join(staged);
        fs::create_dir_all(target.parent().expect("a staged file has a directory"))
            .with_context(|| format!("failed to create the directory of {staged}"))?;
        fs::copy(root.join(effect), &target)
            .with_context(|| format!("failed to stage {effect} as {staged}"))?;
    }
    Ok(())
}

fn stage_user_guide_prebuilt_example(root: &Path) -> Result<()> {
    for package in ["release-full-web", "release-full-web-rayon"] {
        let dir = crate::wasm_package_dist_dir(root).join(package);
        if dir.join("rumoca_bind_wasm_bg.wasm").is_file() {
            let mut cmd = Command::new("node");
            cmd.current_dir(root)
                .arg("packages/playground/scripts/prebuild-guide-booster.mjs")
                .arg(dir)
                .arg(root.join(USER_GUIDE_DIR).join("book"));
            return run_status(cmd);
        }
    }
    Ok(())
}

fn run_rustdoc(root: &Path) -> Result<()> {
    let mut doc = Command::new("cargo");
    doc.arg("doc")
        .arg("--workspace")
        .arg("--no-deps")
        .arg("--exclude")
        .arg("rumoca-bind-python")
        .arg("--exclude")
        .arg("rumoca-bind-wasm")
        .env("RUSTDOCFLAGS", "-D warnings")
        .current_dir(root);
    run_status(doc)
}

fn run_mdbook(root: &Path, book_dir: &str) -> Result<()> {
    let mut cmd = Command::new("mdbook");
    cmd.arg("build").arg(book_dir).current_dir(root);
    run_status(cmd)
}

fn stage_user_guide_repo_examples(root: &Path) -> Result<()> {
    let out_dir = root.join(USER_GUIDE_REPO_EXAMPLES_DIR);
    if out_dir.exists() {
        fs::remove_dir_all(&out_dir)
            .with_context(|| format!("failed to remove {}", out_dir.display()))?;
    }
    fs::create_dir_all(&out_dir)
        .with_context(|| format!("failed to create {}", out_dir.display()))?;

    for (source, target) in [
        ("examples/models", "models"),
        ("examples/simulation", "simulation"),
        ("examples/codegen", "codegen"),
        ("examples/interactive", "interactive"),
        ("examples/reinforcement_learning", "reinforcement_learning"),
        ("examples/assets", "assets"),
    ] {
        if source == "examples/codegen" {
            copy_dir_recursive_excluding(&root.join(source), &out_dir.join(target), &["gen"])?;
        } else {
            copy_dir_recursive(&root.join(source), &out_dir.join(target))?;
        }
    }
    let staged_source_roots = stage_user_guide_source_roots(root, &out_dir.join(SOURCE_ROOTS_DIR))?;
    write_user_guide_workspace_config(&out_dir, &staged_source_roots)?;
    Ok(())
}

fn stage_user_guide_source_roots(root: &Path, out_dir: &Path) -> Result<Vec<String>> {
    fs::create_dir_all(out_dir)
        .with_context(|| format!("failed to create {}", out_dir.display()))?;
    let mut roots = Vec::new();
    let mut workspace_roots = Vec::new();
    let mut source_root_specs = Vec::new();
    for source_root in DOCS_SOURCE_ROOTS {
        let source = root.join(source_root.source);
        if !source.exists() {
            eprintln!(
                "Skipping docs source root {}; run `cargo xtask repo modelica-deps ensure` to stage it.",
                source.display()
            );
            continue;
        }
        source_root_specs.push((source_root.key.to_string(), source.to_path_buf()));
        let dedicated_cache = if source_root.key == "modelica/Rumoca" {
            let path = out_dir.join("rumoca.bin.gz");
            build_source_root_cache(
                root,
                &path,
                &[(source_root.key.to_owned(), source.clone())],
                None,
            )?;
            Some(fingerprint_cache(&path)?)
        } else {
            workspace_roots.push(source_root.key.to_string());
            None
        };
        roots.push(json!({
            "key": source_root.key,
            "matches": source_root.matches,
            "cache": dedicated_cache,
        }));
    }

    let cache_path = out_dir.join(SOURCE_ROOT_CACHE_FILE);
    build_source_root_cache(root, &cache_path, &source_root_specs, None)?;
    let scenarios = scenario_closures(root, out_dir, &source_root_specs)?;
    // The builder writes the cache only when at least one file parses, so its
    // presence is the signal for whether the manifest should advertise it.
    let cache_present = cache_path.is_file();
    let manifest = json!({
        "version": 1,
        "cache": if cache_present { Some(fingerprint_cache(&cache_path)?) } else { None },
        "roots": roots,
        "scenarios": scenarios
    });
    fs::write(
        out_dir.join("manifest.json"),
        serde_json::to_vec_pretty(&manifest)?,
    )
    .with_context(|| {
        format!(
            "failed to write {}",
            out_dir.join("manifest.json").display()
        )
    })?;
    Ok(workspace_roots)
}

/// One cache per scenario a guide page runs (its `rumoca-live-scenario:`
/// directive) that names source roots: only the library
/// documents its model reads, with their parsed trees, so the guide runs an
/// unedited example without parsing the libraries. The scenario's own model
/// is the editor's text, so it's an entry: read for the closure, not cached.
/// Maps each scenario's path below the staged examples to its cache file.
fn scenario_closures(
    root: &Path,
    out_dir: &Path,
    source_root_specs: &[(String, std::path::PathBuf)],
) -> Result<serde_json::Map<String, serde_json::Value>> {
    let examples = out_dir
        .parent()
        .context("the staged source roots have no examples directory")?;
    let mut scenarios = Vec::new();
    for relative in page_scenarios(&root.join(USER_GUIDE_DIR).join("src"))? {
        let scenario = examples.join(&relative);
        anyhow::ensure!(
            scenario.is_file(),
            "a guide page runs {relative}, which isn't among the staged examples"
        );
        scenarios.push(scenario);
    }
    let mut closures = serde_json::Map::new();
    for scenario in scenarios {
        let text = fs::read_to_string(&scenario)
            .with_context(|| format!("failed to read {}", scenario.display()))?;
        let config: toml::Value = toml::from_str(&text)
            .with_context(|| format!("failed to parse {}", scenario.display()))?;
        let names_roots = config
            .get("source_roots")
            .and_then(toml::Value::as_array)
            .is_some_and(|roots| !roots.is_empty());
        let model = config.get("model");
        let name = model
            .and_then(|model| model.get("name"))
            .and_then(toml::Value::as_str);
        let file = model
            .and_then(|model| model.get("file"))
            .and_then(toml::Value::as_str);
        let (true, Some(name), Some(file)) = (names_roots, name, file) else {
            continue;
        };
        let entry = scenario
            .parent()
            .context("a scenario file has no directory")?
            .join(file);
        let key = scenario
            .strip_prefix(examples)
            .context("a scenario is outside the staged examples")?
            .to_string_lossy()
            .replace('\\', "/");
        let path = out_dir.join("closure.bin.gz");
        build_source_root_cache(root, &path, source_root_specs, Some((name, &entry)))
            .with_context(|| format!("failed to build the closure for {key} ({name})"))?;
        let cache = fingerprint_cache(&path)
            .with_context(|| format!("no closure was written for {key} ({name})"))?;
        closures.insert(key, json!(cache));
    }
    Ok(closures)
}

/// The scenarios the guide's pages run: each `rumoca-live-scenario:` path
/// below `repo-examples/`, from every page under `dir`, sorted and once each.
fn page_scenarios(dir: &Path) -> Result<std::collections::BTreeSet<String>> {
    let mut scenarios = std::collections::BTreeSet::new();
    for entry in sorted_dir_entries(dir)? {
        let path = entry.path();
        if path.is_dir() {
            scenarios.extend(page_scenarios(&path)?);
        } else if path.extension().is_some_and(|extension| extension == "md") {
            let page = fs::read_to_string(&path)
                .with_context(|| format!("failed to read {}", path.display()))?;
            scenarios.extend(scenarios_on_page(&page));
        }
    }
    Ok(scenarios)
}

/// The `rumoca-live-scenario:` targets on one page that are staged examples
/// (below `repo-examples/`). A scenario kept in a page's own assets has no
/// staged path, so the page never asks for its closure; it's skipped.
fn scenarios_on_page(page: &str) -> Vec<String> {
    page.lines()
        .filter_map(|line| {
            line.split_once("rumoca-live-scenario:")
                .map(|(_, target)| target.trim())
        })
        .filter_map(|target| {
            target
                .split_once("repo-examples/")
                .map(|(_, relative)| relative.to_owned())
        })
        .collect()
}

fn fingerprint_cache(path: &Path) -> Result<String> {
    let bytes = fs::read(path)?;
    let name = format!("cache-{:x}.bin.gz", Sha256::digest(bytes));
    fs::rename(path, path.with_file_name(&name))?;
    Ok(name)
}

/// Build the source-root cache through the compiler package's portable-cache
/// command. `xtask` remains shell-like and carries no `rumoca-*` dependency.
fn build_source_root_cache(
    root: &Path,
    cache_path: &Path,
    source_root_specs: &[(String, std::path::PathBuf)],
    model: Option<(&str, &Path)>,
) -> Result<()> {
    if source_root_specs.is_empty() {
        return Ok(());
    }
    let mut cmd = Command::new("cargo");
    cmd.current_dir(root)
        .arg("run")
        .arg("--package")
        .arg("rumoca-compile")
        .arg("--bin")
        .arg("rumoca-source-root-cache")
        .arg("--");
    if let Some((name, entry)) = model {
        cmd.arg("--model").arg(name).arg("--entry").arg(entry);
    }
    cmd.arg(cache_path);
    for (key, path) in source_root_specs {
        cmd.arg(key).arg(path);
    }
    run_status(cmd)
}

fn write_user_guide_workspace_config(out_dir: &Path, source_roots: &[String]) -> Result<()> {
    let path = out_dir.join(WORKSPACE_CONFIG_FILE);
    let mut content = String::from("# Generated by `cargo xtask docs build`.\n");
    content.push_str("source_roots = [\n");
    for source_root in source_roots {
        content.push_str("    ");
        content.push_str(&serde_json::to_string(source_root)?);
        content.push_str(",\n");
    }
    content.push_str("]\n");
    fs::write(&path, content).with_context(|| format!("failed to write {}", path.display()))
}

fn sorted_dir_entries(dir: &Path) -> Result<Vec<fs::DirEntry>> {
    let mut entries = fs::read_dir(dir)
        .with_context(|| format!("failed to read {}", dir.display()))?
        .collect::<std::result::Result<Vec<_>, _>>()
        .with_context(|| format!("failed to read entries in {}", dir.display()))?;
    entries.sort_by_key(|entry| entry.file_name());
    Ok(entries)
}

fn copy_dir_recursive(source: &Path, target: &Path) -> Result<()> {
    copy_dir_recursive_excluding(source, target, &[])
}

fn copy_dir_recursive_excluding(
    source: &Path,
    target: &Path,
    excluded_names: &[&str],
) -> Result<()> {
    fs::create_dir_all(target).with_context(|| format!("failed to create {}", target.display()))?;
    for entry in sorted_dir_entries(source)? {
        let file_name = entry.file_name();
        if excluded_names
            .iter()
            .any(|excluded| file_name.to_string_lossy() == *excluded)
        {
            continue;
        }
        let source_path = entry.path();
        let target_path = target.join(file_name);
        let file_type = entry
            .file_type()
            .with_context(|| format!("failed to stat {}", source_path.display()))?;
        if file_type.is_dir() {
            copy_dir_recursive_excluding(&source_path, &target_path, excluded_names)?;
        } else if file_type.is_file() {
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

fn book_dirs(book: DocsBook) -> &'static [&'static str] {
    match book {
        DocsBook::All => &[USER_GUIDE_DIR, DEV_GUIDE_DIR],
        DocsBook::User => &[USER_GUIDE_DIR],
        DocsBook::Dev => &[DEV_GUIDE_DIR],
    }
}

fn default_path_for_book(book: DocsBook) -> &'static str {
    match book {
        DocsBook::All | DocsBook::User => "docs/user-guide/book/index.html",
        DocsBook::Dev => "docs/dev-guide/book/index.html",
    }
}

fn urls_for_book(book: DocsBook) -> Vec<(&'static str, &'static str)> {
    match book {
        DocsBook::All => vec![
            ("User guide", USER_GUIDE_URL),
            ("Developer guide", DEV_GUIDE_URL),
        ],
        DocsBook::User => vec![("User guide", USER_GUIDE_URL)],
        DocsBook::Dev => vec![("Developer guide", DEV_GUIDE_URL)],
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_guide_stages_each_packaged_effect_its_balloon_pages_play() {
        let root = crate::util::workspace_root_from_manifest_dir(env!("CARGO_MANIFEST_DIR"));
        let balloon = root.join("docs/user-guide/src/assets/balloon");
        let pages = ["scene.js", "traffic.js"]
            .map(|page| fs::read_to_string(balloon.join(page)).expect("a balloon page"))
            .concat();
        for (effect, staged) in USER_GUIDE_AUDIO {
            assert!(root.join(effect).is_file(), "{effect} is packaged");
            let name = Path::new(staged).file_name().unwrap().to_str().unwrap();
            assert!(
                pages.contains(&format!("'{name}'")),
                "a balloon page plays {name}"
            );
            assert!(
                !balloon.join(name).exists(),
                "the guide sources hold no copy of {name}"
            );
        }
    }

    #[test]
    fn staging_guide_examples_requires_scenarios_named_in_nested_pages() {
        let repo = tempfile::tempdir().expect("fixture repository");
        let root = repo.path();
        let chapter = root.join(USER_GUIDE_DIR).join("src/chapter");
        fs::create_dir_all(&chapter).expect("create nested chapter");
        let scenario = "simulation/rumoca-scenario.toml";
        fs::write(
            chapter.join("example.md"),
            format!("// rumoca-live-scenario: ../../repo-examples/{scenario}\n"),
        )
        .expect("write guide page");
        for dir in [
            "models",
            "simulation",
            "codegen",
            "interactive",
            "reinforcement_learning",
            "assets",
        ] {
            fs::create_dir_all(root.join("examples").join(dir)).expect("create example directory");
        }

        let error = stage_user_guide_repo_examples(root).expect_err("missing example scenario");
        assert_eq!(
            error.to_string(),
            format!("a guide page runs {scenario}, which isn't among the staged examples")
        );

        fs::write(
            root.join("examples").join(scenario),
            "[model]\nname = \"M\"\nfile = \"M.mo\"\n",
        )
        .expect("write a scenario with no library source roots");
        fs::write(root.join("examples/simulation/M.mo"), "model M end M;")
            .expect("write the scenario model");
        stage_user_guide_repo_examples(root).expect("stage guide examples");
        let output = root.join(USER_GUIDE_REPO_EXAMPLES_DIR);
        assert!(output.join(scenario).is_file());
        let manifest = fs::read(output.join(SOURCE_ROOTS_DIR).join("manifest.json"))
            .expect("read source root manifest");
        let manifest: serde_json::Value =
            serde_json::from_slice(&manifest).expect("decode manifest");
        assert_eq!(manifest["scenarios"], json!({}));
    }

    #[test]
    fn pages_name_the_scenarios_they_run() {
        let page = "Intro\n// rumoca-live-scenario: ../repo-examples/simulation/rumoca-scenario.pidmsl.toml\n\
                    text\n// rumoca-live-scenario: ../../repo-examples/interactive/rover/rumoca-scenario.toml\n";
        assert_eq!(
            scenarios_on_page(page),
            [
                "simulation/rumoca-scenario.pidmsl.toml",
                "interactive/rover/rumoca-scenario.toml"
            ]
        );
        // A page's own asset scenario has no staged path and no closure.
        assert!(
            scenarios_on_page("// rumoca-live-scenario: ./assets/balloon/rumoca-scenario.toml\n")
                .is_empty()
        );
    }
}
