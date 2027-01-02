//! Verify the inputs to Clippy. A successful invocation alone cannot tell us
//! whether every workspace member was checked against the agreed thresholds.

use std::collections::BTreeSet;
use std::fs;
use std::path::Path;
use std::process::Command;
use toml::{Table, Value};

const LIMITS: [(&str, i64); 4] = [
    ("too-many-lines-threshold", 100),
    ("too-many-arguments-threshold", 7),
    ("excessive-nesting-threshold", 4),
    ("type-complexity-threshold", 250),
];

fn threshold_findings(config: &Table) -> Vec<String> {
    LIMITS
        .iter()
        .filter_map(|&(key, maximum)| {
            let actual = config.get(key).and_then(Value::as_integer);
            actual
                .is_none_or(|value| !(1..=maximum).contains(&value))
                .then(|| format!("{key} must be in 1..={maximum}, found {actual:?}"))
        })
        .collect()
}

fn lint_setting(value: &Value) -> Option<(&str, i64)> {
    if let Some(level) = value.as_str() {
        return Some((level, 0));
    }
    let table = value.as_table()?;
    Some((
        table.get("level")?.as_str()?,
        table.get("priority").map_or(Some(0), Value::as_integer)?,
    ))
}

fn clippy_findings(lints: &Table) -> Vec<String> {
    let mut findings = Vec::new();
    let settings = lints
        .iter()
        .map(|(key, value)| (key.replace('-', "_"), lint_setting(value)))
        .collect::<std::collections::BTreeMap<_, _>>();
    for (lint, groups) in [
        ("all", &[][..]),
        ("too_many_lines", &["pedantic"][..]),
        ("too_many_arguments", &["complexity", "all", "default"][..]),
        ("excessive_nesting", &["complexity", "all", "default"][..]),
    ] {
        let Some(("deny" | "forbid", priority)) = settings.get(lint).copied().flatten() else {
            findings.push(format!("clippy::{lint} must be denied"));
            continue;
        };
        for group in groups {
            if let Some(Some(("allow" | "warn", order))) = settings.get(*group)
                && *order >= priority
            {
                findings.push(format!("clippy::{group} can override clippy::{lint}"));
            }
        }
    }
    findings
}

fn read_table(path: &Path) -> Table {
    let text = fs::read_to_string(path).unwrap_or_else(|err| panic!("{}: {err}", path.display()));
    toml::from_str(&text).unwrap_or_else(|err| panic!("{}: {err}", path.display()))
}

fn policy_for_member<'a>(manifest: &'a Table, workspace: &'a Table) -> Option<&'a Table> {
    let lints = manifest.get("lints")?.as_table()?;
    if lints.get("workspace").and_then(Value::as_bool) == Some(true) {
        Some(workspace)
    } else {
        lints.get("clippy")?.as_table()
    }
}

fn member_manifests(root: &Path) -> Vec<std::path::PathBuf> {
    // Let Cargo resolve globs and implicit path members. Standalone workspaces
    // are not part of the root CI invocation.
    let output = Command::new(env!("CARGO"))
        .args([
            "metadata",
            "--no-deps",
            "--format-version=1",
            "--offline",
            "--locked",
        ])
        .current_dir(root)
        .output()
        .expect("run Cargo metadata");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let metadata: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    let packages = metadata["packages"].as_array().unwrap();
    assert!(!packages.is_empty());
    packages
        .iter()
        .map(|p| p["manifest_path"].as_str().unwrap().into())
        .collect()
}

fn collect_configs(root: &Path, relative: &Path, configs: &mut BTreeSet<std::path::PathBuf>) {
    // Clippy discovers the nearest config from the package directory.
    // It does not merge local overrides with the root thresholds.
    for dir in relative.ancestors().skip(1) {
        for name in [".clippy.toml", "clippy.toml"] {
            let file = dir.join(name);
            if root.join(&file).is_file() {
                configs.insert(file);
            }
        }
    }
}

#[test]
fn workspace_members_enforce_complexity_limits() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"))
        .ancestors()
        .nth(2)
        .expect("workspace root");
    let manifest = read_table(&root.join("Cargo.toml"));
    let policy = manifest["workspace"]["lints"]["clippy"].as_table().unwrap();
    let mut findings = clippy_findings(policy);
    let mut configs = BTreeSet::new();
    for path in member_manifests(root) {
        let relative = path
            .strip_prefix(root)
            .expect("workspace member under root");
        match policy_for_member(&read_table(&path), policy) {
            None => findings.push(format!("{}: no Clippy policy", relative.display())),
            Some(local) if local != policy => {
                for issue in clippy_findings(local) {
                    findings.push(format!("{}: {issue}", relative.display()));
                }
            }
            Some(_) => {}
        }
        collect_configs(root, relative, &mut configs);
    }
    assert!(
        configs.contains(Path::new("clippy.toml")),
        "missing root clippy.toml"
    );
    for config in configs {
        for issue in threshold_findings(&read_table(&root.join(&config))) {
            findings.push(format!("{}: {issue}", config.display()));
        }
    }
    assert!(
        findings.is_empty(),
        "SPEC_0021 effective Clippy policy: {findings:#?}"
    );
}

#[test]
fn check_inheritance_local_tables_and_group_priority() {
    let policy: Table = toml::from_str(
        r#"
        all = { level = "deny", priority = -1 }
        too_many_lines = "deny"
        too_many_arguments = "deny"
        excessive_nesting = "deny"
    "#,
    )
    .unwrap();
    let inherited = toml::from_str("lints.workspace = true").unwrap();
    assert_eq!(policy_for_member(&inherited, &policy), Some(&policy));
    assert!(policy_for_member(&Table::new(), &policy).is_none());
    let mut local = Table::new();
    local.insert(
        "lints".into(),
        Value::Table(Table::from_iter([(
            "clippy".into(),
            Value::Table(policy.clone()),
        )])),
    );
    assert!(clippy_findings(policy_for_member(&local, &policy).unwrap()).is_empty());
    for setting in [
        "too_many_arguments = 'allow'",
        "excessive_nesting = 'warn'",
        "pedantic = {level='allow', priority=2}",
        "complexity = {level='allow', priority=1}",
    ] {
        let mut weaker = policy.clone();
        weaker.extend(toml::from_str::<Table>(setting).unwrap());
        assert!(!clippy_findings(&weaker).is_empty(), "{setting}");
    }
}

#[test]
fn threshold_overrides_cannot_disable_or_raise_limits() {
    let config = Table::from_iter(LIMITS.map(|(k, v)| (k.to_owned(), Value::Integer(v))));
    assert!(threshold_findings(&config).is_empty());
    for (key, value) in LIMITS {
        let mut changed = config.clone();
        changed.remove(key);
        assert_eq!(threshold_findings(&changed).len(), 1, "{key}");
        for bad in [0, value + 1] {
            changed.insert(key.into(), Value::Integer(bad));
            assert_eq!(threshold_findings(&changed).len(), 1, "{key}");
        }
    }
}
