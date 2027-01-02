use crate::exe_name;
use crate::verify_cmd::embedded::built_compiler;
use crate::verify_cmd::tests::cargo_target_directory::in_cargo_target_directory;
use std::fs;
use std::path::Path;

const FINISHED: &str = r#"{"reason":"build-finished","success":true}"#;

fn artifact(path: &Path, name: &str, kind: &str) -> String {
    serde_json::json!({
        "reason": "compiler-artifact",
        "target": {"name": name, "kind": [kind]},
        "executable": path,
        "fresh": true
    })
    .to_string()
}

#[test]
fn embedded_compiler_selects_only_the_configured_cargo_artifact() {
    in_cargo_target_directory(
        "verify_cmd::embedded::tests::cargo_artifacts::embedded_compiler_selects_only_the_configured_cargo_artifact",
        |_, target| {
            let selected = target.join("host-triple/debug").join(exe_name("rumoca"));
            let stale = target.join("debug").join(exe_name("rumoca"));
            fs::create_dir_all(stale.parent().unwrap()).unwrap();
            fs::write(&stale, "old compiler").unwrap();
            let messages = [
                artifact(&stale, "rumoca", "lib"),
                artifact(&stale, "unrelated", "bin"),
                artifact(&selected, "rumoca", "bin"),
                FINISHED.to_owned(),
            ]
            .join("\n");
            let error = built_compiler(&messages).unwrap_err();
            assert_eq!(
                error.to_string(),
                format!("the workspace build did not produce {}", selected.display())
            );
            fs::create_dir_all(selected.parent().unwrap()).unwrap();
            fs::write(&selected, "selected Cargo artifact").unwrap();
            assert_eq!(built_compiler(&messages).unwrap(), selected);
        },
    );
}

#[test]
fn missing_ambiguous_or_incomplete_build_evidence_is_rejected() {
    let root = tempfile::tempdir().unwrap();
    let first = root.path().join("first");
    let second = root.path().join("second");
    fs::write(&first, "").unwrap();
    fs::write(&second, "").unwrap();
    let a = artifact(&first, "rumoca", "bin");
    let b = artifact(&second, "rumoca", "bin");
    for stream in [
        FINISHED.to_owned(),
        a.clone(),
        format!("{a}\n{b}\n{FINISHED}"),
        format!("{a}\ninvalid\n{FINISHED}"),
        format!("{a}\n{FINISHED}\n{b}"),
        format!("{a}\n{}", FINISHED.replace("true", "false")),
    ] {
        assert!(built_compiler(&stream).is_err(), "{stream}");
    }
}
