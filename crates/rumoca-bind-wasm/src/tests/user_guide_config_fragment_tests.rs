//! Guide configuration excerpts use the actual checked config front doors.

use super::user_guide_sources::{GuideFence, markdown_fences, repository_root};
use super::*;
use sha2::{Digest, Sha256};

/// The guide's toml fences whose inventory profile is `profile`, matched by
/// page and source digest (fixtures/user_guide/non-modelica-inventory.json).
fn toml_fences_with_profile(profile: &str) -> Vec<GuideFence> {
    let inventory: serde_json::Value = serde_json::from_str(
        &std::fs::read_to_string(repository_root().join(
            "crates/rumoca-bind-wasm/src/tests/fixtures/user_guide/non-modelica-inventory.json",
        ))
        .expect("guide fence inventory"),
    )
    .expect("inventory JSON");
    let selected: std::collections::BTreeSet<(String, String)> = inventory["entries"]
        .as_array()
        .expect("inventory entries")
        .iter()
        .filter(|entry| entry["language"] == "toml" && entry["profile"] == profile)
        .map(|entry| {
            (
                entry["page"].as_str().expect("page").to_owned(),
                entry["source_sha256"].as_str().expect("digest").to_owned(),
            )
        })
        .collect();
    let src = repository_root().join("docs/user-guide/src");
    markdown_fences()
        .into_iter()
        .filter(|fence| fence.language == "toml")
        .filter(|fence| {
            let page = fence
                .page
                .strip_prefix(&src)
                .expect("guide page")
                .to_string_lossy()
                .replace('\\', "/");
            let digest = format!("{:x}", Sha256::digest(fence.source.as_bytes()));
            selected.contains(&(page, digest))
        })
        .collect()
}

const BATCH_CONTEXT: &str = r#"
[rumoca]
version = "1"
task = "simulate"
[model]
file = "../models/Ball.mo"
name = "Ball"
"#;

fn scenario_context(fence: &GuideFence) -> String {
    if fence.source.contains("[rumoca]") {
        return fence.source.clone();
    }
    if fence.source.contains("[model]") {
        return format!(
            "[rumoca]\nversion = \"1\"\ntask = \"simulate\"\n{}",
            fence.source
        );
    }
    if fence.source.trim_start().starts_with("source_roots") {
        return format!("{}\n{BATCH_CONTEXT}", fence.source);
    }
    format!("{BATCH_CONTEXT}\n{}", fence.source)
}

#[test]
fn user_guide_toml_fragments_parse_in_their_documented_configuration_context() {
    let fences = toml_fences_with_profile("configuration-context-toml");
    assert_eq!(fences.len(), 16, "review new configuration excerpts");
    for fence in fences {
        let location = format!("{}:{}", fence.page.display(), fence.line);
        if fence.page.ends_with("tools/vscode.md") {
            let sources = serde_json::json!({"rumoca-workspace.toml": fence.source}).to_string();
            let roots = workspace_effective_source_roots(&sources, "Model.mo").unwrap();
            let roots: Vec<String> = serde_json::from_str(&roots).unwrap();
            assert_eq!(roots.len(), 2, "{location}");
            continue;
        }
        let source = scenario_context(&fence);
        let sources = serde_json::json!({"rumoca-scenario.toml": source}).to_string();
        let response = scenario_get_scenario_config_full(&sources, "rumoca-scenario.toml").unwrap();
        let response: serde_json::Value = serde_json::from_str(&response).unwrap();
        assert_eq!(response["ok"], true, "{location}: {response}");
        assert_eq!(response["config"]["rumoca"]["version"], "1", "{location}");
    }
}

/// A Cargo.toml excerpt declares one dependency on a crate this workspace
/// publishes, from this repository at a pinned revision. It is a Cargo
/// manifest, not a Rumoca configuration, so it is checked here by its line
/// structure and the crate's package name rather than by a config parser.
#[test]
fn user_guide_cargo_excerpts_name_a_workspace_crate_from_this_repository() {
    let fences = toml_fences_with_profile("cargo-manifest-toml");
    assert_eq!(fences.len(), 1, "review new Cargo excerpts");
    for fence in fences {
        let location = format!("{}:{}", fence.page.display(), fence.line);
        let lines: Vec<_> = fence.source.lines().collect();
        assert_eq!(lines.first(), Some(&"[dependencies]"), "{location}");
        assert_eq!(lines.len(), 2, "{location}: one dependency");
        let (krate, spec) = lines[1].split_once(" = ").expect("a Cargo dependency line");
        let manifest = std::fs::read_to_string(
            repository_root()
                .join("crates")
                .join(krate)
                .join("Cargo.toml"),
        )
        .unwrap_or_else(|error| panic!("{location}: {krate} is no workspace crate: {error}"));
        assert!(
            manifest.contains(&format!("name = \"{krate}\"")),
            "{location}: {krate}"
        );
        assert!(
            spec.starts_with("{ git = \"https://github.com/CogniPilot/rumoca\", rev = ")
                && spec.ends_with('}'),
            "{location}: {spec}"
        );
    }
}

/// A target.toml `[[files]]` excerpt is checked by the target manifest front
/// door, inside the smallest manifest the page describes it in: an
/// `ir = "dae"` target, the only IR whose entries may take `each`.
#[test]
fn user_guide_target_manifest_excerpts_parse_as_a_dae_target() {
    use rumoca_compile::codegen::targets::{TargetFileEach, parse_target_manifest};
    let fences = toml_fences_with_profile("target-manifest-toml");
    assert_eq!(fences.len(), 1, "review new target manifest excerpts");
    for fence in fences {
        let location = format!("{}:{}", fence.page.display(), fence.line);
        assert!(
            fence.source.starts_with("[[files]]\n"),
            "{location}: a [[files]] entry"
        );
        let manifest = parse_target_manifest(&format!(
            "version = 1\nir = \"dae\"\nreads = [\"dae\"]\n\n[capabilities]\n\n{}",
            fence.source
        ))
        .unwrap_or_else(|error| panic!("{location}: {error:#}"));
        assert_eq!(manifest.files.len(), 1, "{location}");
        assert_eq!(
            manifest.files[0].each,
            Some(TargetFileEach::Function),
            "{location}"
        );
    }
}

/// The G1 tracking deployment the guide's pullback table comes from; it
/// supplies the cooperative pair a pullback requires.
const G1_TRACKING: &str = "examples/benchmarks/unitree_g1/deployments/rtx3090-tracking.toml";

/// The deployment with its own pullback table replaced by `excerpt`.
fn g1_tracking_with(excerpt: &str) -> String {
    let deployment = std::fs::read_to_string(repository_root().join(G1_TRACKING)).unwrap();
    let (before, rest) = deployment
        .split_once("[cuda_maps.pullback]\n")
        .expect("the deployment prices its pullback");
    let pair = rest
        .find("[cuda_maps.pair]\n")
        .expect("the deployment's cooperative pair");
    for row in excerpt.lines().filter(|line| line.contains("duration_ns")) {
        assert!(
            rest[..pair].contains(row.trim()),
            "the guide's timing {row} is not a measurement of {G1_TRACKING}"
        );
    }
    format!("{before}{excerpt}\n{}", &rest[pair..])
}

#[test]
fn user_guide_target_policy_excerpts_parse_in_a_solve_target() {
    use rumoca_compile::codegen::targets::parse_target_manifest;
    let fences = toml_fences_with_profile("target-policy-toml");
    assert_eq!(fences.len(), 3, "review new target policy excerpts");
    let mut parsed = (0, 0);
    for fence in fences {
        let location = format!("{}:{}", fence.page.display(), fence.line);
        let pullback = fence.source.starts_with("[cuda_maps.pullback]\n");
        let policy = if pullback {
            g1_tracking_with(&fence.source)
        } else {
            fence.source.clone()
        };
        let manifest = parse_target_manifest(&format!(
            "version = 1\nir = \"solve\"\nreads = [\"solve\"]\nname = \"cuda-ode\"\n\
             [[files]]\npath = \"kernel.cu\"\ntemplate = \"kernel.jinja\"\n\n{policy}"
        ))
        .unwrap_or_else(|error| panic!("{location}: {error:#}"));
        if pullback {
            let pullback = manifest.cuda_maps.expect("a CUDA map launch").pullback;
            assert!(pullback.separate_contacts, "{location}");
            assert_eq!(pullback.max_span, 4, "{location}");
            assert_eq!(pullback.timings.len(), 4, "{location}");
            parsed.1 += 1;
            continue;
        }
        assert!(
            fence.source.starts_with("[differentiation]\n"),
            "{location}"
        );
        let policy = manifest.differentiation.expect("a differentiation policy");
        if let [cost] = policy.costs.as_slice() {
            assert_eq!(policy.max_workspace_bytes, Some(4096), "{location}");
            assert_eq!(cost.family, 3, "{location}");
            assert_eq!(cost.forward_bytes, Some(4608), "{location}");
        } else {
            assert!(policy.costs.is_empty(), "{location}");
        }
        parsed.0 += 1;
    }
    assert_eq!(
        parsed,
        (2, 1),
        "two differentiation tables and one pullback"
    );
}
