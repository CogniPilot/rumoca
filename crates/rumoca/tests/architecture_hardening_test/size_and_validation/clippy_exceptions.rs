//! Mechanical enforcement for documented SPEC_0021 Clippy exceptions.
//!
//! SPEC_0021 governs exactly three complexity lints, so only those require the
//! exception marker. Other Clippy allows answer to their own lint's rationale
//! and are deliberately out of scope here; demanding a SPEC_0021 citation for
//! them would force authors to cite a spec that does not govern the lint.

use super::super::*;
use super::attributes;
use syn::ext::IdentExt;
use syn::punctuated::Punctuated;

/// The lints SPEC_0021 "Enforcement" sets to `deny` and whose waivers its
/// "Exceptions" section governs.
const GOVERNED_LINTS: [&str; 3] = ["too_many_lines", "excessive_nesting", "too_many_arguments"];

const MARKER: &str = "// SPEC_0021: Exception - ";

fn is_generated(path: &Path) -> bool {
    path.components()
        .any(|component| component.as_os_str() == "generated")
}

fn governs_complexity(term: &syn::Meta) -> bool {
    let syn::Meta::Path(path) = term else {
        return false;
    };
    let mut parts = path.segments.iter().map(|p| p.ident.unraw());
    let (Some(tool), Some(lint), None) = (parts.next(), parts.next(), parts.next()) else {
        return false;
    };
    // Clippy's all/default and complexity groups cover nesting and argument
    // count. Length belongs to pedantic. Rust's warnings group cannot lower
    // a deny by itself.
    let lint = lint.to_string();
    tool == "clippy"
        && (GOVERNED_LINTS.contains(&lint.as_str())
            || matches!(lint.as_str(), "all" | "default" | "complexity" | "pedantic"))
}

fn waives_governed_lint(meta: &syn::Meta) -> syn::Result<bool> {
    let syn::Meta::List(list) = meta else {
        return Ok(false);
    };
    if !["allow", "expect", "warn"]
        .iter()
        .any(|level| attributes::named(&list.path, level))
    {
        return Ok(false);
    }
    let terms = Punctuated::<syn::Meta, syn::Token![,]>::parse_terminated;
    Ok(list.parse_args_with(terms)?.iter().any(governs_complexity))
}

fn waiver_lines(content: &str) -> syn::Result<Vec<usize>> {
    use syn::{spanned::Spanned, visit::Visit};
    #[derive(Default)]
    struct Waivers(Vec<usize>, Option<syn::Error>);
    impl<'ast> Visit<'ast> for Waivers {
        fn visit_attribute(&mut self, attr: &'ast syn::Attribute) {
            match attributes::any(&attr.meta, waives_governed_lint) {
                Ok(true) => self.0.push(attr.span().start().line),
                Err(error) => self.1 = Some(error),
                Ok(false) => {}
            }
        }
    }
    let mut visitor = Waivers::default();
    visitor.visit_file(&syn::parse_file(content)?);
    visitor.1.map_or(Ok(visitor.0), Err)
}

#[test]
fn multiline_cfg_attr_and_comments_do_not_hide_or_invent_a_waiver() {
    let code = r##"
// #[allow(clippy::too_many_lines)]
const TEXT: &str = "#[allow(clippy::too_many_lines)]";
#[allow(
    dead_code,
    clippy::too_many_lines
)]
fn first() {}
#[cfg_attr(test, allow(clippy::excessive_nesting))]
fn second() {}
"##;
    assert_eq!(waiver_lines(code).unwrap(), [4, 9]);
}

#[test]
fn lint_levels_and_groups_that_lower_a_deny_are_visible() {
    for attr in [
        "#![allow(clippy::all)]",
        "#![warn(clippy::complexity)]",
        "#[allow(clippy::default)]",
        "#[allow(r#clippy::r#too_many_arguments)]",
        "#[expect(clippy::too_many_lines, reason = \"fixture\")]",
        "#[cfg_attr(true, cfg_attr(any(), expect(clippy::pedantic)))]",
        "#[cfg_attr(test, warn(clippy::excessive_nesting))]",
        "#[cfg_attr(any(unix, windows), doc = \"a,b\", cfg_attr(test, expect(clippy::all)))]",
        "#[r#allow(clippy::too_many_arguments)]",
        "#[expect(clippy::too_many_arguments, reason = concat!(\"a\", \"b\"))]",
        "#[allow(clippy::too_many_lines)] macro_rules! sample { () => {} }",
    ] {
        let source = format!("{attr}\nfn example() {{}}");
        assert_eq!(waiver_lines(&source).unwrap(), [1], "{attr}");
    }
    let other = r#"
#![allow(warnings)]
#[expect(clippy::needless_return)]
#[deny(clippy::too_many_lines)]
#[allow(clippy::type_complexity)]
fn other() {}
"#;
    assert!(waiver_lines(other).unwrap().is_empty());
}

fn documented(lines: &[&str], line: usize) -> bool {
    line.checked_sub(2).is_some_and(|previous| {
        lines[previous]
            .trim()
            .strip_prefix(MARKER)
            .is_some_and(|reason| !reason.trim().is_empty())
    })
}

#[test]
fn direct_reason_is_required_for_each_waiver() {
    assert!(!documented(&[], 1));
    assert!(!documented(&["// SPEC_0021: Exception -    "], 2));
    assert!(!documented(
        &["// SPEC_0021: Exception - exhaustive match", ""],
        3
    ));
    assert!(documented(
        &["    // SPEC_0021: Exception - exhaustive match"],
        2
    ));
    assert!(is_generated(Path::new("src/generated/parser.rs")));
    assert!(!is_generated(Path::new("src/generated_helpers/parser.rs")));
}

#[test]
fn clippy_allows_have_direct_spec_0021_exception_comments() {
    let root = workspace_root();
    let mut rs_files = Vec::new();
    for source_root in ["crates", "packages", "infra"] {
        let path = root.join(source_root);
        if path.is_dir() {
            collect_rs_files(&path, &mut rs_files);
        }
    }

    rs_files.sort();
    let mut offenders = Vec::new();
    for path in rs_files
        .into_iter()
        .filter(|path| !is_generated(path.strip_prefix(&root).expect("workspace path")))
    {
        let content = fs::read_to_string(&path).expect("read Rust source");
        if !content.contains("clippy") {
            continue;
        }
        let lines = content.lines().collect::<Vec<_>>();
        for line in waiver_lines(&content)
            .unwrap_or_else(|error| panic!("parse {}: {error}", path.display()))
        {
            if !documented(&lines, line) {
                let relative = path.strip_prefix(&root).expect("workspace path");
                offenders.push(format!("{}:{line}", relative.display()));
            }
        }
    }

    assert!(
        offenders.is_empty(),
        "SPEC_0021 complexity-lint overrides require a `{MARKER}<reason>` comment directly above the attribute: {offenders:#?}"
    );
}
