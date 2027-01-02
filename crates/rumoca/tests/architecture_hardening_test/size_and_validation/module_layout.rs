//! Inspect source order before cfg expansion. Each inline module owns its
//! own sequence of items. Never propose a mechanical move over a macro.

use super::super::architecture_hardening_support::{
    collect_rs_files, normalized_rel_path, workspace_root,
};
use super::attributes;
use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::OnceLock;
use syn::spanned::Spanned;
use syn::visit::Visit;
use syn::{Item, Meta};

#[derive(Default)]
struct PathAttributes {
    found: bool,
    error: Option<syn::Error>,
}

impl<'ast> Visit<'ast> for PathAttributes {
    fn visit_attribute(&mut self, attribute: &'ast syn::Attribute) {
        match attributes::any(&attribute.meta, |meta| {
            Ok(matches!(meta, Meta::NameValue(v) if attributes::named(&v.path, "path")))
        }) {
            Ok(found) => self.found |= found,
            Err(error) => self.error = Some(error),
        }
    }
}

pub(super) fn has_path_override(file: &syn::File) -> syn::Result<bool> {
    let mut visitor = PathAttributes::default();
    visitor.visit_file(file);
    visitor.error.map_or(Ok(visitor.found), Err)
}

#[derive(Default)]
pub(super) struct Layout {
    pub(super) overrides: Vec<String>,
    pub(super) misplaced: Vec<String>,
    pub(super) importing: BTreeSet<PathBuf>,
}

impl Layout {
    fn inspect(&mut self, path: &Path, source: &str) -> syn::Result<()> {
        let file = syn::parse_file(source)?;
        if has_path_override(&file)? {
            self.overrides.push(path.display().to_string());
        }
        if file.items.iter().any(|item| matches!(item, Item::Use(_))) {
            self.importing.insert(path.to_owned());
        }
        self.check_items(path, &file.items);
        Ok(())
    }

    fn check_items(&mut self, path: &Path, items: &[Item]) {
        let mut first_body = None;
        let mut macro_item = None;
        for item in items {
            if let Item::Mod(module) = item
                && module.content.is_none()
            {
                self.record(path, module, first_body, macro_item);
                continue;
            }
            first_body.get_or_insert_with(|| item.span().start().line);
            if matches!(item, Item::Macro(_)) {
                macro_item = Some(item.span().start().line);
            }
            if let Item::Mod(module) = item
                && let Some((_, inner)) = &module.content
            {
                self.check_items(path, inner);
            }
        }
    }

    fn record(
        &mut self,
        path: &Path,
        module: &syn::ItemMod,
        first: Option<usize>,
        prior_macro: Option<usize>,
    ) {
        let Some(first) = first else {
            return;
        };
        let line = module.mod_token.span.start().line;
        let mut finding = format!(
            "{}:{line}: mod {} follows the first body item at line {first}",
            normalized_rel_path(path),
            module.ident
        );
        if let Some(at) = prior_macro {
            finding.push_str(&format!(" (check macro scope at line {at} before moving)"));
        }
        self.misplaced.push(finding);
    }
}

pub(super) fn workspace() -> &'static Layout {
    static LAYOUT: OnceLock<Layout> = OnceLock::new();
    LAYOUT.get_or_init(|| {
        let root = workspace_root();
        let mut sources = Vec::new();
        collect_rs_files(&root.join("crates"), &mut sources);
        sources.sort();
        let mut layout = Layout::default();
        for path in sources {
            let source = fs::read_to_string(&path).expect("read Rust source");
            layout
                .inspect(path.strip_prefix(&root).unwrap(), &source)
                .unwrap_or_else(|error| panic!("parse {} as Rust source: {error}", path.display()));
        }
        layout
    })
}

#[test]
fn external_modules_precede_imports_and_implementation_items_in_every_owner() {
    let misplaced = &workspace().misplaced;
    assert!(
        misplaced.is_empty(),
        "SPEC_0021 module declarations out of order ({}): {misplaced:#?}",
        misplaced.len()
    );
}

#[test]
fn module_order_is_local_to_the_owning_scope() {
    let mut layout = Layout::default();
    let source = r#"
        //! Documentation and attributes are not body items.
        #[cfg(test)] mod tests;
        pub(crate) mod first;
        pub use self::first::*;
        #[cfg(any())] pub(super) mod
            late;
        mod nested {
            mod before;
            const TEXT: &str = "mod fixture;";
            mod after;
        }
        // mod comment;
        fn entry() {}
        mod last;
    "#;
    layout.inspect(Path::new("owner.rs"), source).unwrap();
    assert_eq!(layout.misplaced.len(), 3);
    for (finding, name) in layout.misplaced.iter().zip(["late", "after", "last"]) {
        assert!(
            finding.contains(&format!("mod {name} follows")),
            "{finding}"
        );
    }
}

#[test]
fn macro_use_declarations_are_ordered_but_macro_definitions_have_lexical_scope() {
    let mut layout = Layout::default();
    let source = r#"
        #[macro_use] mod definitions;
        #[cfg(test)] mod consumer;
        macro_rules! value { () => { 42 } }
        mod uses_value;
    "#;
    layout.inspect(Path::new("owner.rs"), source).unwrap();
    assert_eq!(layout.misplaced.len(), 1);
    assert!(layout.misplaced[0].contains("mod uses_value"));
    assert!(layout.misplaced[0].contains("check macro scope"));
}

#[test]
fn generated_include_does_not_grant_a_module_order_or_path_exception() {
    let mut layout = Layout::default();
    let source = r#"
        mod first;
        include!(concat!(env!("OUT_DIR"), "/parser.rs"));
        #[cfg_attr(true, path = "alternate.rs")] mod late;
    "#;
    layout
        .inspect(Path::new("src/generated/mod.rs"), source)
        .unwrap();
    assert_eq!(layout.misplaced.len(), 1);
    assert_eq!(layout.overrides, ["src/generated/mod.rs"]);
}
