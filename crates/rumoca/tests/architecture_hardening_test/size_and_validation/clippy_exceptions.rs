//! Mechanical enforcement for documented SPEC_0021 Clippy exceptions.
//!
//! SPEC_0021 governs exactly three complexity lints, so only those require the
//! exception marker. Other Clippy allows answer to their own lint's rationale
//! and are deliberately out of scope here; demanding a SPEC_0021 citation for
//! them would force authors to cite a spec that does not govern the lint.

use super::super::*;

/// The lints SPEC_0021 "Enforcement" sets to `deny` and whose waivers its
/// "Exceptions" section governs.
const GOVERNED_LINTS: [&str; 3] = ["too_many_lines", "excessive_nesting", "too_many_arguments"];

const MARKER: &str = "// SPEC_0021: Exception - ";

fn is_generated(path: &Path) -> bool {
    path.components()
        .any(|component| component.as_os_str() == "generated")
}

/// Discover actual attributes (including multiline and cfg_attr forms) rather
/// than matching a line prefix or fixture text.
fn waives_governed_lint(meta: &syn::Meta) -> bool {
    let syn::Meta::List(list) = meta else {
        return false;
    };
    let Ok(terms) = list.parse_args_with(
        syn::punctuated::Punctuated::<syn::Meta, syn::Token![,]>::parse_terminated,
    ) else {
        return false;
    };
    if list.path.is_ident("allow") {
        return terms.iter().any(|term| {
            let syn::Meta::Path(path) = term else {
                return false;
            };
            let segments = path
                .segments
                .iter()
                .map(|p| p.ident.to_string())
                .collect::<Vec<_>>();
            segments.len() == 2
                && segments[0] == "clippy"
                && GOVERNED_LINTS.contains(&segments[1].as_str())
        });
    }
    list.path.is_ident("cfg_attr") && terms.iter().skip(1).any(waives_governed_lint)
}

fn waiver_lines(content: &str) -> syn::Result<Vec<usize>> {
    use syn::{spanned::Spanned, visit::Visit};
    #[derive(Default)]
    struct Waivers(Vec<usize>);
    impl<'ast> Visit<'ast> for Waivers {
        fn visit_attribute(&mut self, attr: &'ast syn::Attribute) {
            if waives_governed_lint(&attr.meta) {
                self.0.push(attr.span().start().line);
            }
        }
    }
    let mut visitor = Waivers::default();
    visitor.visit_file(&syn::parse_file(content)?);
    Ok(visitor.0)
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
fn clippy_allows_have_direct_spec_0021_exception_comments() {
    let root = workspace_root();
    let mut rs_files = Vec::new();
    for source_root in ["crates", "packages", "infra"] {
        let path = root.join(source_root);
        if path.is_dir() {
            collect_rs_files(&path, &mut rs_files);
        }
    }

    let mut offenders = Vec::new();
    for path in rs_files.into_iter().filter(|path| !is_generated(path)) {
        let content = fs::read_to_string(&path).expect("read Rust source");
        if !content.contains("clippy") || !content.contains("allow") {
            continue;
        }
        let lines = content.lines().collect::<Vec<_>>();
        for line in waiver_lines(&content)
            .unwrap_or_else(|error| panic!("parse {}: {error}", path.display()))
        {
            let documented = line
                .checked_sub(2)
                .is_some_and(|previous| lines[previous].trim().starts_with(MARKER));
            if !documented {
                offenders.push(format!("{}:{line}", path.display()));
            }
        }
    }

    assert!(
        offenders.is_empty(),
        "SPEC_0021 complexity-lint allows require a `{MARKER}<reason>` comment directly above the attribute: {offenders:#?}"
    );
}
