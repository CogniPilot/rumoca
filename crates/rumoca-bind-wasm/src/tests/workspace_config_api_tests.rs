use super::*;

#[test]
fn workspace_effective_source_roots_uses_in_memory_workspace_config() {
    let root_config = [
        r#"source_roots = ["vendor/Modelica"]"#,
        "",
        r#"[source_root_scopes."examples/control"]"#,
        r#"source_roots = ["vendor/ControlLib"]"#,
    ]
    .join("\n");
    let sources = serde_json::json!({
        "rumoca-workspace.toml": root_config,
        "examples/control/rumoca-workspace.toml": r#"source_roots = ["../LocalLib"]"#,
        "examples/other/rumoca-workspace.toml": r#"source_roots = ["../OtherLib"]"#,
    })
    .to_string();

    let roots_json = workspace_effective_source_roots(&sources, "examples/control/PID.mo")
        .expect("workspace roots should resolve");
    let roots: Vec<String> = serde_json::from_str(&roots_json).expect("roots JSON should decode");

    assert_eq!(
        roots,
        vec!["vendor/Modelica", "vendor/ControlLib", "examples/LocalLib"],
    );
}

#[test]
fn workspace_source_plan_refuses_to_promote_replaced_roots_to_local_sources() {
    let sources = serde_json::json!({
        "rumoca-workspace.toml": "source_roots=[\"vendor/A\"]",
        "examples/isolated/rumoca-workspace.toml": "replace_source_roots=true",
        "examples/rumoca-scenario.b.toml": "source_roots=[\"vendor/B\"]\n[rumoca]\nversion=\"1\"\ntask=\"simulate\"\n[model]\nname=\"M\"",
        "examples/isolated/M.mo": "model M end M;",
    }).to_string();
    let raw = workspace_source_plan(&sources, "examples/isolated/M.mo").unwrap();
    let plan: serde_json::Value = serde_json::from_str(&raw).unwrap();
    assert_eq!(plan["effectiveSourceRootPaths"], serde_json::json!([]));
    let declared = plan["declaredSourceRootPaths"].as_array().unwrap();
    assert!(declared.contains(&serde_json::json!("vendor/A")));
    assert!(declared.contains(&serde_json::json!("examples/vendor/B")));
}
