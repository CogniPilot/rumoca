use super::*;

pub(crate) fn collect_qualified_class_names(definitions: &ast::StoredDefinition) -> Vec<String> {
    collect_qualified_class_names_where(definitions, &|_| true)
}

/// The qualified names of every class in `definitions` that `keep` accepts,
/// at any nesting depth, in declaration order.
pub(crate) fn collect_qualified_class_names_where(
    definitions: &ast::StoredDefinition,
    keep: &dyn Fn(&ast::ClassDef) -> bool,
) -> Vec<String> {
    let mut names = Vec::new();
    collect_qualified_class_names_recursive(&definitions.classes, "", keep, &mut names);
    names
}

pub(crate) fn workspace_symbol_query_match_score(name: &str, query: &str) -> u8 {
    let name_lower = name.to_lowercase();
    if name_lower == query {
        0
    } else if name_lower.starts_with(query) {
        1
    } else {
        2
    }
}

pub(crate) fn collect_qualified_class_names_recursive(
    classes: &ast::AstIndexMap<String, ast::ClassDef>,
    prefix: &str,
    keep: &dyn Fn(&ast::ClassDef) -> bool,
    names: &mut Vec<String>,
) {
    for (name, class) in classes {
        let qualified = if prefix.is_empty() {
            name.clone()
        } else {
            format!("{prefix}.{name}")
        };
        if keep(class) {
            names.push(qualified.clone());
        }
        if !class.classes.is_empty() {
            collect_qualified_class_names_recursive(&class.classes, &qualified, keep, names);
        }
    }
}

impl Default for Session {
    fn default() -> Self {
        Self::new(SessionConfig::default())
    }
}
