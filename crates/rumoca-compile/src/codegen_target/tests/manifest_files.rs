use super::super::{parse_target_manifest, target_asset_relative_path};
use std::path::Path;

/// A well-formed checksum web (one producer, one consumer edge) parses and
/// validates — the positive control for the rejection tests below.
#[test]
fn checksum_web_accepts_a_wellformed_declaration() {
    parse_target_manifest(
        r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "checksum-web"
[[files]]
path = "a.txt"
template = "a.jinja"
id = "a"
[[files]]
path = "b.txt"
template = "b.jinja"
[[files.checksums]]
of = "a"
  algorithm = "sha1"
as = "a_sha1"
"#,
    )
    .expect("a well-formed checksum web validates");
}

fn expect_target_error(source: &str, needle: &str) {
    let err = parse_target_manifest(source).expect_err("malformed target.toml must be rejected");
    assert!(
        err.to_string().contains(needle),
        "error `{err}` should mention `{needle}`"
    );
}

#[test]
fn checksum_web_rejects_duplicate_file_ids() {
    expect_target_error(
        r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "dup-id"
[[files]]
path = "a.txt"
template = "a.jinja"
id = "x"
[[files]]
path = "b.txt"
template = "b.jinja"
id = "x"
"#,
        "duplicate [[files]] id",
    );
}

#[test]
fn checksum_web_rejects_dangling_of() {
    expect_target_error(
        r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "dangling"
[[files]]
path = "b.txt"
template = "b.jinja"
[[files.checksums]]
of = "ghost"
  algorithm = "sha1"
as = "ghost_sha1"
"#,
        "names no [[files]] id",
    );
}

#[test]
fn checksum_web_rejects_self_hash() {
    expect_target_error(
        r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "self-hash"
[[files]]
path = "a.txt"
template = "a.jinja"
id = "a"
[[files.checksums]]
of = "a"
  algorithm = "sha1"
as = "a_sha1"
"#,
        "checksums itself",
    );
}

#[test]
fn checksum_web_rejects_empty_as_key() {
    expect_target_error(
        r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "empty-as"
[[files]]
path = "a.txt"
template = "a.jinja"
id = "a"
[[files]]
path = "b.txt"
template = "b.jinja"
[[files.checksums]]
of = "a"
  algorithm = "sha1"
as = ""
"#,
        "`as` must not be empty",
    );
}

#[test]
fn checksum_web_rejects_duplicate_as_key_on_one_file() {
    expect_target_error(
        r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "dup-as"
[[files]]
path = "a.txt"
template = "a.jinja"
id = "a"
[[files]]
path = "c.txt"
template = "c.jinja"
id = "c"
[[files]]
path = "b.txt"
template = "b.jinja"
[[files.checksums]]
of = "a"
  algorithm = "sha1"
as = "sha1"
[[files.checksums]]
of = "c"
  algorithm = "sha1"
as = "sha1"
"#,
        "declared twice",
    );
}

#[test]
fn asset_tree_rejects_empty_source_and_dest() {
    expect_target_error(
        r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "empty-bundle"
[[files]]
path = "a.txt"
template = "a.jinja"
[[assets]]
source = ""
dest = "schemas/"
"#,
        "source must not be empty",
    );
    expect_target_error(
        r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "empty-dest"
[[files]]
path = "a.txt"
template = "a.jinja"
[[assets]]
source = "schemas"
dest = ""
"#,
        "dest",
    );
}

#[test]
fn target_asset_relative_path_is_portable_and_nested() {
    let root = Path::new("target/assets");
    let path = root.join("schémas").join("nested").join("model.xsd");

    assert_eq!(
        target_asset_relative_path(root, &path).expect("nested UTF-8 asset path"),
        "schémas/nested/model.xsd"
    );
}

#[test]
fn target_asset_relative_path_rejects_paths_outside_root() {
    let error = target_asset_relative_path(
        Path::new("target/assets"),
        Path::new("target/templates/model.jinja"),
    )
    .expect_err("asset outside its declared root must fail");

    assert!(
        error.to_string().contains("is not beneath source root"),
        "unexpected error: {error:#}"
    );
}

#[test]
fn differentiation_is_a_checked_solve_policy() {
    let base = r#"
version = 1
ir = "solve"
reads = ["solve"]
name = "direction"
[[files]]
path = "kernel.cu"
template = "kernel.jinja"

[differentiation]
mode = "auto"
"#;
    let pair = r#"
[[differentiation.costs]]
family = 3
forward_ns = 240
reverse_ns = 500
"#;
    let policy = parse_target_manifest(&format!("{base}{pair}"))
        .unwrap()
        .differentiation
        .unwrap();
    assert_eq!(policy.costs[0].family, 3);
    assert_eq!(policy.costs[0].forward_ns.get(), 240);
    for mode in ["forward", "reverse"] {
        parse_target_manifest(&base.replace("auto", mode)).unwrap();
    }
    for bad in [
        base.replace("auto", "rev"),
        format!("{base}unrecognised = true"),
        format!("{base}{pair}").replace("500", "0"),
        format!("{base}{pair}workspace = 0"),
    ] {
        assert!(parse_target_manifest(&bad).is_err(), "{bad}");
    }
    expect_target_error(&format!("{base}{pair}{pair}"), "duplicate differentiation");
    for bad in [
        format!("{base}max_workspace_bytes = 4096\n{pair}"),
        format!("{base}{pair}forward_bytes = 1"),
    ] {
        expect_target_error(&bad, "paired forward_bytes");
    }
}

#[test]
fn fixed_scalar_calls_require_the_standalone_scalar_plan() {
    let source = |ir: &str, table: &str, options: &str| {
        format!(
            r#"version = 1
ir = "{ir}"
reads = ["{ir}"]
fixed_scalar_calls = true
[{table}]
{options}
[[files]]
path = "out"
template = "out.jinja"
"#
        )
    };
    for table in ["capabilities", "requirements", "requires"] {
        let valid = source("solve", table, "scalar_fallback = true");
        let manifest = parse_target_manifest(&valid).unwrap();
        assert!(manifest.fixed_scalar_calls());
        let raw: super::super::TargetManifest = toml::from_str(&valid).unwrap();
        assert!(raw.fixed_scalar_calls());
        let unknown = valid.replace("fixed_scalar_calls", "fixed_scalar_callz");
        assert!(parse_target_manifest(&unknown).is_err());
        for (ir, options) in [
            ("solve", "scalar_fallback = false"),
            ("solve", ""),
            ("dae", "scalar_fallback = true"),
            (
                "solve",
                "scalar_fallback = true\ntyped_owners = \"rust\"\ntyped_operations = []",
            ),
        ] {
            expect_target_error(&source(ir, table, options), "fixed_scalar_calls");
        }
    }
}

#[test]
fn explicit_false_is_distinct_from_an_omitted_reference_role() {
    let source = r#"version = 1
ir = "solve"
reads = ["solve"]
[[files]]
path = "out"
template = "out.jinja"
"#;
    let manifest = parse_target_manifest(source).unwrap();
    let role: bool = manifest.files[0].structured_reference;
    assert!(!role);
    assert!(!manifest.fixed_scalar_calls());
    assert!(parse_target_manifest(&format!("{source}# structured_reference = false")).is_ok());
    for declaration in [
        r#""\u0073tructured_reference" = false"#,
        "structured_reference = false",
        "structured_reference = true",
    ] {
        expect_target_error(&format!("{source}{declaration}"), "structured_reference");
    }
}
