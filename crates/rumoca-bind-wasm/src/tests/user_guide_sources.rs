//! Exact Markdown fixtures owned by the guide browser-binding tests.

use sha2::{Digest, Sha256};
use std::path::{Path, PathBuf};

pub(super) struct GuideFence {
    pub page: PathBuf,
    pub line: usize,
    pub source_line_count: usize,
    pub source: String,
    pub language: String,
    flags: Vec<String>,
}

impl GuideFence {
    pub(super) fn has_flag(&self, flag: &str) -> bool {
        self.flags.iter().any(|value| value == flag)
    }

    pub(super) fn fragment_context(&self) -> Option<&str> {
        self.flags
            .iter()
            .find_map(|flag| flag.strip_prefix("context-"))
    }

    pub(super) fn model_name(&self) -> Option<String> {
        self.source.lines().rev().find_map(|line| {
            let rest = line.strip_prefix("model ")?;
            let name: String = rest
                .chars()
                .take_while(|c| c.is_ascii_alphanumeric() || *c == '_')
                .collect();
            (!name.is_empty()).then_some(name)
        })
    }

    /// The repository path of a complete example model the fence includes
    /// whole (`{{#include ../../../../examples/...}}`): the page shows that
    /// file, which must exist and declare a model. Library packages loaded
    /// as source roots are `included_library_path` instead.
    pub(super) fn included_example_model_path(&self) -> Option<PathBuf> {
        let path = self
            .source
            .trim()
            .strip_prefix("{{#include ")?
            .strip_suffix("}}")?
            .strip_prefix("../../../../")?;
        let path = Path::new(path);
        if !path.starts_with("examples")
            || path.starts_with("examples/reinforcement_learning")
            || path
                .components()
                .any(|part| matches!(part, std::path::Component::ParentDir))
        {
            return None;
        }
        let source = std::fs::read_to_string(repository_root().join(path)).ok()?;
        source
            .lines()
            .any(|line| line.starts_with("model "))
            .then(|| path.to_path_buf())
    }

    pub(super) fn included_library_path(&self) -> Option<PathBuf> {
        let path = self
            .source
            .trim()
            .strip_prefix("{{#include ")?
            .strip_suffix("}}")?;
        let path = path.strip_prefix("../../../../examples/reinforcement_learning/")?;
        match path {
            "NeuralNetwork.mo" => Some(Path::new("examples/reinforcement_learning").join(path)),
            _ => None,
        }
    }

    /// The fence as mdBook renders it for the reader. A line
    /// `{{#include path:start:end}}` becomes those lines of a `modelica/`
    /// file (1-based and inclusive, an empty bound running to the file's
    /// edge, `path:n` line n alone, `path` the whole file); other lines are
    /// kept as written.
    #[cfg(feature = "sim-rk45")] // only the inline tests render
    pub(super) fn rendered_source(&self) -> String {
        let page_dir = self
            .page
            .parent()
            .expect("guide page directory")
            .strip_prefix(repository_root())
            .expect("guide page inside the repository");
        let at = format!("{}:{}", self.page.display(), self.line);
        let mut rendered = String::new();
        for line in self.source.lines() {
            let included = line
                .trim()
                .strip_prefix("{{#include ")
                .and_then(|rest| rest.strip_suffix("}}"))
                .map(|spec| included_modelica_lines(page_dir, spec, &at));
            for text in included.unwrap_or_else(|| vec![line.to_owned()]) {
                rendered.push_str(&text);
                rendered.push('\n');
            }
        }
        rendered
    }

    /// The repository path of the scenario a live cell runs: a staged
    /// repository example (`../repo-examples/...`), or a file beside the
    /// guide page, which the browser resolves relative to the page.
    pub(super) fn scenario_path(&self) -> Option<PathBuf> {
        self.source.lines().find_map(|line| {
            let path = line.strip_prefix("// rumoca-live-scenario: ")?;
            if let Some(relative) = path.strip_prefix("../repo-examples/") {
                return Some(Path::new("examples").join(relative));
            }
            let page_dir = self
                .page
                .parent()
                .expect("guide page directory")
                .strip_prefix(repository_root())
                .expect("guide page inside the repository");
            Some(page_dir.join(path.strip_prefix("./").unwrap_or(path)))
        })
    }
}

/// The lines an mdBook `{{#include path[:start[:end]]}}` inserts, for a path
/// (relative to the page directory) inside `modelica/`.
#[cfg(feature = "sim-rk45")] // only the inline tests render
fn included_modelica_lines(page_dir: &Path, spec: &str, at: &str) -> Vec<String> {
    let mut parts = spec.split(':');
    let path = parts.next().expect("include path");
    let bounds: Vec<_> = parts.collect();
    let mut repository_path = PathBuf::new();
    for component in page_dir.join(path).components() {
        match component {
            std::path::Component::ParentDir => {
                assert!(repository_path.pop(), "{at}: {path} leaves the repository");
            }
            std::path::Component::Normal(name) => repository_path.push(name),
            _ => panic!("{at}: unexpected include path {path}"),
        }
    }
    assert!(
        repository_path.starts_with("modelica"),
        "{at}: inline includes come from modelica/, not {path}"
    );
    let text = std::fs::read_to_string(repository_root().join(&repository_path))
        .unwrap_or_else(|error| panic!("{at}: {path}: {error}"));
    let lines: Vec<_> = text.lines().collect();
    if let [anchor] = bounds.as_slice()
        && anchor.starts_with(char::is_alphabetic)
    {
        let marker = |prefix: &str| {
            let comment = format!("// {prefix}: {anchor}");
            lines
                .iter()
                .position(|line| line.trim() == comment)
                .unwrap_or_else(|| panic!("{at}: missing {comment}"))
        };
        return lines[marker("ANCHOR") + 1..marker("ANCHOR_END")]
            .iter()
            .map(|s| s.to_string())
            .collect();
    }
    let (first, last) = include_line_range(&bounds, lines.len(), &format!("{at}: {path}"));
    lines[first - 1..last]
        .iter()
        .map(|line| (*line).to_owned())
        .collect()
}

/// mdBook's 1-based inclusive line bounds: none for the whole file, `n` for
/// line n alone, `start:end` with an empty bound running to the file's edge.
#[cfg(feature = "sim-rk45")] // only the inline tests render
fn include_line_range(bounds: &[&str], len: usize, at: &str) -> (usize, usize) {
    let number = |bound: &str| -> Option<usize> {
        (!bound.is_empty()).then(|| {
            bound
                .parse()
                .unwrap_or_else(|_| panic!("{at}: line bound {bound}"))
        })
    };
    let (first, last) = match bounds {
        [] => (1, len),
        [only] => {
            let only = number(only).expect("a line number");
            (only, only)
        }
        [start, end] => (number(start).unwrap_or(1), number(end).unwrap_or(len)),
        _ => panic!("{at}: unsupported include bounds"),
    };
    assert!(
        1 <= first && first <= last && last <= len,
        "{at}: lines {first}..={last} of {len}"
    );
    (first, last)
}

pub(super) fn repository_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")
}

fn markdown_pages(dir: &Path, pages: &mut Vec<PathBuf>) {
    let mut entries: Vec<PathBuf> = std::fs::read_dir(dir)
        .unwrap_or_else(|error| panic!("read {}: {error}", dir.display()))
        .map(|entry| entry.expect("guide directory entry").path())
        .collect();
    entries.sort();
    for path in entries {
        if path.is_dir() {
            markdown_pages(&path, pages);
        } else if path.extension().is_some_and(|ext| ext == "md") {
            pages.push(path);
        }
    }
}

pub(super) fn markdown_fences() -> Vec<GuideFence> {
    let mut pages = Vec::new();
    markdown_pages(&repository_root().join("docs/user-guide/src"), &mut pages);
    let mut fences = Vec::new();
    for page in pages {
        let text = std::fs::read_to_string(&page)
            .unwrap_or_else(|error| panic!("read {}: {error}", page.display()));
        let mut lines = text.lines().enumerate();
        while let Some((start, line)) = lines.next() {
            let Some(info) = line.strip_prefix("```") else {
                continue;
            };
            let body: Vec<_> = lines
                .by_ref()
                .take_while(|(_, line)| !line.starts_with("```"))
                .map(|(_, line)| line)
                .collect();
            fences.push(GuideFence {
                page: page.clone(),
                line: start + 2,
                source_line_count: body.len(),
                source: body.join("\n") + "\n",
                language: info.split(',').next().unwrap().to_owned(),
                flags: info.split(',').map(|flag| flag.trim().to_owned()).collect(),
            });
        }
    }
    fences
}

pub(super) fn guide_fences() -> Vec<GuideFence> {
    markdown_fences()
        .into_iter()
        .filter(|fence| fence.language == "modelica")
        .collect()
}

#[test]
fn user_guide_scenarios_match_browser_roster() {
    let fences = guide_fences();
    let scenarios: Vec<_> = fences
        .iter()
        .filter_map(GuideFence::scenario_path)
        .collect();
    assert_eq!(scenarios.len(), 25);
    let issued: Vec<PathBuf> =
        serde_json::from_str(
            &std::fs::read_to_string(repository_root().join(
                "crates/rumoca-bind-wasm/src/tests/fixtures/user_guide/linked-scenarios.json",
            ))
            .expect("mandatory browser scenario roster"),
        )
        .expect("scenario path array");
    // The browser roster covers the staged repository examples; a scenario
    // beside its guide page is checked here to exist, not run by the roster.
    let actual: std::collections::BTreeSet<_> = scenarios
        .iter()
        .filter(|path| path.starts_with("examples"))
        .cloned()
        .collect();
    assert_eq!(actual.len(), 19);
    assert_eq!(
        scenarios
            .iter()
            .filter(|path| !path.starts_with("examples"))
            .count(),
        1,
        "review new guide-local scenarios"
    );
    assert_eq!(issued.len(), actual.len(), "no duplicate scenario cells");
    assert_eq!(
        issued
            .into_iter()
            .collect::<std::collections::BTreeSet<_>>(),
        actual
    );
    for path in scenarios {
        assert!(
            repository_root().join(&path).is_file(),
            "{}",
            path.display()
        );
    }
}

#[test]
fn user_guide_fence_inventory_preserves_every_embedded_source() {
    let fences = guide_fences();
    assert_eq!(
        fences.len(),
        64,
        "review changes to embedded examples explicitly"
    );
    assert_eq!(
        fences.iter().filter(|f| f.model_name().is_some()).count(),
        26
    );
    assert_eq!(fences.iter().filter(|f| f.has_flag("fragment")).count(), 15);
    let contexts: std::collections::BTreeSet<_> = fences
        .iter()
        .filter(|fence| fence.has_flag("fragment"))
        .map(|fence| fence.fragment_context().expect("fragment context"))
        .collect();
    assert_eq!(
        contexts.len(),
        15,
        "each exact fragment needs its own context"
    );
    for fence in fences {
        let classified = if fence.has_flag("fragment") {
            matches!(
                fence.fragment_context(),
                Some(
                    "neural-tensor"
                        | "neural-width"
                        | "neural-population"
                        | "neural-observed"
                        | "neural-dynamics"
                        | "state"
                        | "experiment"
                        | "tanks"
                        | "mesh-case"
                        | "mesh-script"
                        | "mesh-cache"
                        | "native-walker"
                        | "agibot-walk"
                        | "robot-scenario"
                        | "training-task"
                )
            )
        } else if fence.source.trim() == "{{#include F16MSLSweep.mo}}" {
            let file = fence.page.with_file_name("F16MSLSweep.mo");
            let sweep = std::fs::read_to_string(file).expect("companion sweep model");
            sweep.contains("partial model F16MSLSweep")
                && sweep.trim_end().ends_with("end F16MSLSweep;")
        } else {
            fence.model_name().is_some()
                || fence.scenario_path().is_some()
                || fence.included_library_path().is_some()
                || fence.included_example_model_path().is_some()
        };
        assert!(
            classified,
            "unclassified guide example {}:{}",
            fence.page.display(),
            fence.line
        );
        assert!(fence.line > 0, "{}", fence.page.display());
        assert!(fence.source.ends_with('\n'));
    }
}

fn included_library_sources() -> std::collections::BTreeMap<String, String> {
    let records: Vec<serde_json::Value> = serde_json::from_str(
        &std::fs::read_to_string(repository_root().join(
            "crates/rumoca-bind-wasm/src/tests/fixtures/user_guide/included-rl-sources.json",
        ))
        .unwrap(),
    )
    .unwrap();
    let fences = guide_fences();
    let actual: std::collections::BTreeSet<_> = fences
        .iter()
        .filter_map(GuideFence::included_library_path)
        .collect();
    let mut sources = std::collections::BTreeMap::new();
    for record in records
        .iter()
        .filter(|record| record["language"] == "modelica")
    {
        let page = repository_root()
            .join("docs/user-guide/src")
            .join(record["page"].as_str().unwrap());
        let fence = fences
            .iter()
            .find(|fence| {
                fence.page == page
                    && format!("{:x}", Sha256::digest(fence.source.as_bytes()))
                        == record["directive_sha256"]
            })
            .unwrap();
        let path = fence
            .included_library_path()
            .expect("registered library include");
        let key = record["path"].as_str().unwrap();
        assert_eq!(path, PathBuf::from(key));
        assert_eq!(
            format!("{:x}", Sha256::digest(fence.source.as_bytes())),
            record["directive_sha256"]
        );
        let source = std::fs::read_to_string(repository_root().join(&path)).unwrap();
        assert_eq!(
            format!("{:x}", Sha256::digest(source.as_bytes())),
            record["source_sha256"]
        );
        assert!(sources.insert(key.to_owned(), source).is_none());
    }
    assert_eq!(sources.len(), 1, "exact displayed Modelica library");
    assert_eq!(
        actual,
        sources
            .keys()
            .map(PathBuf::from)
            .collect::<std::collections::BTreeSet<_>>()
    );
    sources
}

#[test]
fn user_guide_library_includes_refuse_unregistered_paths() {
    let mut fence = GuideFence {
        page: PathBuf::from("simulation/neural-network.md"),
        line: 1,
        source_line_count: 1,
        source: String::new(),
        language: "modelica".to_owned(),
        flags: Vec::new(),
    };
    for path in [
        "../../../../outside.mo",
        "../../../../examples/reinforcement_learning/../secret.mo",
        "../../../../examples/reinforcement_learning/Unregistered.mo",
    ] {
        fence.source = format!("{{{{#include {path}}}}}\n");
        assert!(fence.included_library_path().is_none());
    }
}

#[test]
fn user_guide_included_libraries_compile_through_the_actual_loader() {
    let _guard = super::session_test_guard();
    super::clear_source_root_cache().unwrap();
    let loaded =
        super::load_source_roots(&serde_json::to_string(&included_library_sources()).unwrap())
            .unwrap();
    let loaded: serde_json::Value = serde_json::from_str(&loaded).unwrap();
    assert_eq!(loaded["error_count"], 0);
    let source = "model GuideIncludedPolicy\n Real y[1];\n equation\n y=NeuralNetwork.activate(NeuralNetwork.dense({{1,2}},{0},{3,4}));\n end GuideIncludedPolicy;\n";
    let checked = super::compile(source, "GuideIncludedPolicy").unwrap();
    let checked: serde_json::Value = serde_json::from_str(&checked).unwrap();
    assert_eq!(checked["balance"]["is_balanced"], true);
    super::clear_source_root_cache().unwrap();
}
