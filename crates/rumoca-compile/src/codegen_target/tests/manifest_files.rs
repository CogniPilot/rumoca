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
fn structured_reference_files_are_resolved_before_graph_validation() {
    let source = super::super::templates::builtin_target("galec-production")
        .unwrap()
        .manifest;
    let graph = "\n[product_graph]\nmode = \"probe\"\nchoices = []\n";
    let inherited = source.replace("structured_reference = true", "");
    for text in [source, &inherited] {
        let manifest = parse_target_manifest(&format!("{text}{graph}")).unwrap();
        let references: Vec<_> = manifest
            .files
            .iter()
            .filter(|file| file.structured_reference)
            .map(|file| file.template.as_str())
            .collect();
        assert_eq!(references, ["model.alg.jinja", "ac_manifest.xml.jinja"]);
    }
    let wrong_role = source.replacen(
        "structured_reference = true",
        "structured_reference = false",
        1,
    );
    expect_target_error(&wrong_role, "inconsistent structured_reference");
}

#[test]
fn inline_policy_is_typed_and_exclusive_to_algorithm_block() {
    use super::super::TargetInlinePolicy;

    let manifest = |ir: &str, policy: &str| {
        let stage = super::stage_of(ir);
        format!(
            r#"version = 1
ir = "{ir}"
reads = ["{stage}"]
{policy}
[capabilities]
[[files]]
path = "model.out"
template = "model.jinja"
"#
        )
    };
    let parse = |policy: &str| parse_target_manifest(&manifest("algorithm-block", policy));
    assert_eq!(parse("").unwrap().inline_policy, None);
    for (value, expected) in [
        ("none", TargetInlinePolicy::None),
        ("annotated", TargetInlinePolicy::Annotated),
        ("cost-model", TargetInlinePolicy::CostModel),
        ("all", TargetInlinePolicy::All),
    ] {
        let parsed = parse(&format!("inline_policy = \"{value}\"")).unwrap();
        assert_eq!(parsed.inline_policy, Some(expected));
    }
    for invalid in [
        "inline_policy = \"cost_model\"",
        "inline_policy = \"automatic\"",
        "inline_policy = true",
        "inline_policy = 1",
        "scalarize_policy = \"all\"",
        "emission_policy = \"flat\"",
    ] {
        assert!(parse(invalid).is_err(), "accepted {invalid}");
    }
    for ir in ["algorithm-code", "solve", "fmi", "dae", "flat", "ast"] {
        expect_target_error(&manifest(ir, "inline_policy = \"none\""), "inline_policy");
    }
}

const SCHEDULE: &str = r#"version = 1
ir = "algorithm-block"
reads = ["solve"]
[capabilities]
[[files]]
path = "model.c"
template = "model.c.jinja"
[embedded_schedule]
profile = "example-c99"
objective = "flash"
max_flash_bytes = 2048
max_scratch_bytes = 64
max_stack_bytes = 32
max_ram_bytes = 256
"#;

const CANDIDATE: &str = r#"[[embedded_schedule.candidates]]
inline_policy = "none"
solve_blake3 = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
step_sha256 = "abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789"
flash_bytes = 1024
scratch_bytes = 32
nonstack_ram_bytes = 128
stack_bound_bytes = 16
"#;

#[test]
fn embedded_schedule_checks_objectives_and_distinguishes_step_from_instance_costs() {
    use super::super::EmbeddedObjective;
    let second = CANDIDATE
        .replace("\"none\"", "\"all\"")
        .replace("scratch_bytes = 32", "scratch_bytes = 24")
        .replace("nonstack_ram_bytes = 128", "nonstack_ram_bytes = 120");
    for (name, objective) in [
        ("flash", EmbeddedObjective::Flash),
        ("scratch", EmbeddedObjective::Scratch),
        ("stack", EmbeddedObjective::Stack),
        ("ram", EmbeddedObjective::Ram),
        ("preference", EmbeddedObjective::Preference),
    ] {
        let header = SCHEDULE.replace("\"flash\"", &format!("\"{name}\""));
        let manifest = parse_target_manifest(&format!("{header}{CANDIDATE}{second}")).unwrap();
        let schedule = manifest.embedded_schedule.unwrap();
        assert_eq!(schedule.objective, objective);
        assert_eq!(schedule.candidates.len(), 2);
        assert_eq!(schedule.candidates[1].nonstack_ram_bytes, 120);
    }
    for cost in ["flash_bytes = 1024", "stack_bound_bytes = 16"] {
        let conflicting = second.replace(cost, &format!("{cost}0"));
        expect_target_error(
            &format!("{SCHEDULE}{CANDIDATE}{conflicting}"),
            "identical step_sha256",
        );
    }
}

#[test]
fn embedded_schedule_rejects_mixed_policies_invalid_evidence_and_unknown_costs() {
    let valid = format!("{SCHEDULE}{CANDIDATE}");
    for (from, to, reason) in [
        ("algorithm-block", "algorithm-code", "algorithm-block"),
        ("example-c99", "  ", "nonempty profile"),
        (
            "max_flash_bytes = 2048",
            "max_flash_bytes = 0",
            "max_flash_bytes",
        ),
        ("flash_bytes = 1024", "flash_bytes = 0", "flash_bytes"),
        ("scratch_bytes = 32", "scratch_bytes = 129", "scratch_bytes"),
        ("solve_blake3 = \"0", "solve_blake3 = \"A", "solve_blake3"),
        ("step_sha256 = \"abc", "step_sha256 = \"a", "step_sha256"),
        ("step_sha256 = \"a", "step_sha256 = \"z", "step_sha256"),
    ] {
        expect_target_error(&valid.replace(from, to), reason);
    }
    expect_target_error(&format!("inline_policy = \"none\"\n{valid}"), "conflicts");
    expect_target_error(&format!("{valid}{CANDIDATE}"), "duplicate");
    expect_target_error(&format!("{SCHEDULE}{}", CANDIDATE.repeat(5)), "one to four");
    expect_target_error(&format!("{SCHEDULE}candidates = []"), "one to four");
    for malformed in [
        valid.replace("\"flash\"", "\"latency\""),
        valid.replace("stack_bound_bytes = 16", "time_ns = 16"),
        valid.replace("max_ram_bytes = 256", "max_ram_bytes = -1"),
        valid.replace(
            "max_ram_bytes = 256",
            "max_ram_bytes = 256\nmax_time_ns = 32",
        ),
        format!("{valid}time_ns = 123"),
    ] {
        assert!(
            parse_target_manifest(&malformed).is_err(),
            "accepted {malformed}"
        );
    }
}

#[test]
fn dense_tiles_are_a_distinct_algorithm_block_schedule() {
    let tiled = format!("{CANDIDATE}tile_contractions = true\n");
    let both = format!("{SCHEDULE}{CANDIDATE}{tiled}");
    let schedule = parse_target_manifest(&both)
        .unwrap()
        .embedded_schedule
        .unwrap();
    assert!(!schedule.candidates[0].tile_contractions);
    assert!(schedule.candidates[1].tile_contractions);
    expect_target_error(&format!("{both}{tiled}"), "duplicate");
    expect_target_error(&format!("tile_contractions = false\n{both}"), "conflicts");
    let fixed = format!(
        "tile_contractions = true\n{}",
        SCHEDULE.split_once("[embedded_schedule]").unwrap().0
    );
    assert_eq!(
        parse_target_manifest(&fixed).unwrap().tile_contractions,
        Some(true)
    );
    expect_target_error(
        &fixed.replace("algorithm-block", "algorithm-code"),
        "algorithm-block",
    );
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
