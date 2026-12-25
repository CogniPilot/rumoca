//! The unqualified function lookup: one function of that name in the whole
//! tree is found, two are refused as ambiguous, and other classes are ignored.

use super::lookup_unique_short_function_name;
use rumoca_core::{ClassType, ComponentPath, DefId};
use rumoca_ir_ast as ast;

fn class(name: &str, class_type: ClassType, classes: &[ast::ClassDef]) -> ast::ClassDef {
    let mut class = ast::ClassDef {
        class_type,
        ..ast::ClassDef::default()
    };
    class.name.text = std::sync::Arc::from(name);
    for child in classes {
        class
            .classes
            .insert(child.name.text.to_string(), child.clone());
    }
    class
}

/// Packages `A` and `B` each hold a function `f`; `A` holds a model `g`; `C`
/// holds the only function `h`.
fn tree() -> ast::ClassTree {
    let mut tree = ast::ClassTree::new();
    let packages = [
        class(
            "A",
            ClassType::Package,
            &[
                class("f", ClassType::Function, &[]),
                class("g", ClassType::Model, &[]),
            ],
        ),
        class(
            "B",
            ClassType::Package,
            &[class("f", ClassType::Function, &[])],
        ),
        class(
            "C",
            ClassType::Package,
            &[class("h", ClassType::Function, &[])],
        ),
    ];
    for package in packages {
        tree.definitions
            .classes
            .insert(package.name.text.to_string(), package);
    }
    for (index, name) in ["A", "A.f", "A.g", "B", "B.f", "C", "C.h"]
        .into_iter()
        .enumerate()
    {
        tree.def_map
            .insert(DefId::new(index as u64), name.to_string());
    }
    tree
}

#[test]
fn a_unique_short_name_is_found_and_an_ambiguous_one_refused() {
    let tree = tree();
    let found = lookup_unique_short_function_name("h", &tree).expect("C.h is the only h");
    assert_eq!(&*found.name.text, "h");
    assert!(
        lookup_unique_short_function_name("f", &tree).is_none(),
        "A.f and B.f"
    );
    assert!(
        lookup_unique_short_function_name("g", &tree).is_none(),
        "A.g is a model"
    );
    assert!(
        lookup_unique_short_function_name("A.f", &tree).is_none(),
        "not a short name"
    );
    assert!(lookup_unique_short_function_name("x", &tree).is_none());
}

/// The tree's leaf index files each definition under the leaf `ComponentPath`
/// gives its name, and a name with no leaf under none, so the lookup sees the
/// definitions it saw when it built a path for each.
#[test]
fn the_leaf_index_files_each_name_under_component_paths_last_part() {
    let paths = [
        "f", "A.f", "A.B.f", "", ".", "A..f", "A.f.", ".f", "a[1.5].b", "a.b[c.d]", "A.'q.r'", "x[",
    ];
    let mut tree = ast::ClassTree::new();
    let mut expected: std::collections::BTreeMap<String, Vec<DefId>> = Default::default();
    for (index, path) in paths.into_iter().enumerate() {
        let def_id = DefId::new(index as u64);
        tree.def_map.insert(def_id, path.to_string());
        if let Some(leaf) = ComponentPath::from_flat_path(path).parts().last() {
            expected.entry(leaf.clone()).or_default().push(def_id);
        }
    }
    for (leaf, def_ids) in &expected {
        assert_eq!(
            tree.def_map.with_leaf_name(leaf),
            def_ids.as_slice(),
            "{leaf:?}"
        );
    }
    let filed: usize = expected
        .keys()
        .map(|leaf| tree.def_map.with_leaf_name(leaf).len())
        .sum();
    let with_leaf = paths
        .iter()
        .filter(|path| ComponentPath::from_flat_path(path).parts().last().is_some())
        .count();
    assert_eq!(filed, with_leaf);
    assert!(tree.def_map.with_leaf_name("").is_empty());
}

/// A definition added after a lookup counts in the next one: an insert drops
/// the leaf index, so the index cannot fall behind the names.
#[test]
fn a_definition_added_after_a_lookup_is_seen() {
    let mut tree = tree();
    assert!(lookup_unique_short_function_name("h", &tree).is_some());
    let package = class(
        "D",
        ClassType::Package,
        &[class("h", ClassType::Function, &[])],
    );
    tree.definitions.classes.insert("D".to_string(), package);
    tree.def_map.insert(DefId::new(100), "D".to_string());
    tree.def_map.insert(DefId::new(101), "D.h".to_string());
    assert!(
        lookup_unique_short_function_name("h", &tree).is_none(),
        "C.h and D.h are now both h"
    );
}
