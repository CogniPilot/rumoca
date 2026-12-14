//! `each = "function"` target files: one render per DAE function, bound by a
//! `{% set function = ... %}` prefix, and the output-path pattern that
//! invalidation and duplicate detection match against.

use super::super::{
    EachOutputPattern, TargetFile, TargetFileEach, bind_template, target_file_bindings,
};
use super::*;

fn manifest_with_each_file(ir: &str) -> anyhow::Result<TargetManifest> {
    parse_target_manifest(&format!(
        r#"
version = 1
ir = "{ir}"
reads = ["{ir_stage}"]

[capabilities]

[[files]]
path = "fn/{{{{ function.name }}}}.out"
template = "fn.out.jinja"
each = "function"
"#,
        ir_stage = stage_of(ir)
    ))
}

#[test]
fn each_function_file_binds_one_render_per_function() {
    let manifest = manifest_with_each_file("dae").expect("dae targets accept `each`");
    let file = &manifest.files[0];
    assert_eq!(file.each, Some(TargetFileEach::Function));
    let bindings = target_file_bindings(file, |count| {
        assert_eq!(count, "{{ dae.functions | length }}");
        Ok(" 2\n".to_string())
    })
    .expect("bindings");
    assert_eq!(
        bindings,
        [
            "{% set function = dae.functions[0] %}",
            "{% set function = dae.functions[1] %}"
        ]
    );
    assert_eq!(
        bind_template(&bindings[1], "{{ function.name }}"),
        "{% set function = dae.functions[1] %}{{ function.name }}"
    );
    let plain = TargetFile {
        each: None,
        ..manifest_with_each_file("dae")
            .expect("manifest")
            .files
            .remove(0)
    };
    let plain_bindings =
        target_file_bindings(&plain, |_| unreachable!("no count for a plain file"))
            .expect("plain bindings");
    assert_eq!(plain_bindings, [""]);
}

#[test]
fn each_file_is_rejected_outside_dae_targets() {
    let error = manifest_with_each_file("solve").expect_err("`each` is DAE-only");
    assert!(
        format!("{error:#}").contains("only valid for ir = \"dae\""),
        "{error:#}"
    );
}

#[test]
fn each_output_pattern_names_a_directory_and_a_fixed_suffix() {
    let of = |path| EachOutputPattern::of(path, TargetFileEach::Function);
    let pattern = of("{{ model_name }}/fn/{{ function.name }}.lean").expect("pattern");
    assert_eq!(pattern.dir, "{{ model_name }}/fn");
    assert_eq!(
        (pattern.prefix.as_str(), pattern.suffix.as_str()),
        ("", ".lean")
    );
    assert!(pattern.matches("F.lean") && pattern.matches("Pkg/F.lean"));
    assert!(!pattern.matches(".lean") && !pattern.matches("F.py"));
    // the item part may span directories (one module per qualified name)
    let nested = of("Fn/m_{% for s in function.name | split('.') %}{{ s }}/{% endfor %}x.lean")
        .expect("nested pattern");
    assert_eq!((nested.dir.as_str(), nested.prefix.as_str()), ("Fn", "m_"));
    assert_eq!(nested.suffix, "x.lean");
    for path in [
        "{{ function.name }}.lean",
        "fn/{{ function.name }}",
        "fn/x.lean",
        "fn/{{ model_name }}{{ function.name }}.lean",
    ] {
        assert!(of(path).is_err(), "{path} accepted");
    }
}

#[test]
fn each_file_without_a_directory_is_rejected() {
    let error = parse_target_manifest(
        "version = 1\nir = \"dae\"\nreads = [\"dae\"]\n\n[capabilities]\n\n[[files]]\n\
         path = \"{{ function.name }}.out\"\ntemplate = \"fn.out.jinja\"\neach = \"function\"\n",
    )
    .expect_err("an each path needs a directory");
    assert!(
        format!("{error:#}").contains("names no directory"),
        "{error:#}"
    );
}

/// The compiler stage a target view is built from, for manifests a test
/// builds with a variable `ir`.
fn stage_of(ir: &str) -> &'static str {
    match ir {
        "flat" => "flat",
        "dae" => "dae",
        "ast" => "ast",
        _ => "solve",
    }
}
