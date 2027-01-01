//! Extends-chain lookups shared by redeclaration handling (MLS §7.1, §7.3).

use crate::find_class_in_tree;
use rumoca_ir_ast as ast;
use rustc_hash::FxHashSet;
use std::collections::VecDeque;

pub(super) fn extends_base_classes<'a>(
    tree: &'a ast::ClassTree,
    class: &'a ast::ClassDef,
) -> impl Iterator<Item = &'a ast::ClassDef> {
    class.extends.iter().filter_map(move |ext| {
        ext.base_def_id
            .and_then(|id| tree.get_class_by_def_id(id))
            .or_else(|| find_class_in_tree(tree, &ext.base_name.to_string()))
    })
}

/// Most derived first, then each layer in declaration order. Expand a class
/// only when the caller asks for its bases. The local walk also terminates
/// on incomplete trees whose nodes have no resolved identity yet.
pub(crate) fn class_hierarchy<'a>(
    tree: &'a ast::ClassTree,
    root: &'a ast::ClassDef,
) -> impl Iterator<Item = &'a ast::ClassDef> {
    let mut pending = VecDeque::new();
    let mut visited = FxHashSet::default();
    let mut class = root;
    std::iter::once(root).chain(std::iter::from_fn(move || {
        if !class.extends.is_empty() {
            if visited.is_empty() {
                visited.insert(root.def_id.ok_or_else(|| std::ptr::from_ref(root)));
            }
            pending.extend(extends_base_classes(tree, class).filter(|base| {
                visited.insert(base.def_id.ok_or_else(|| std::ptr::from_ref(*base)))
            }));
        }
        class = pending.pop_front()?;
        Some(class)
    }))
}

pub(crate) fn find_nested_class_in_hierarchy<'a>(
    tree: &'a ast::ClassTree,
    root: &'a ast::ClassDef,
    nested_name: &str,
) -> Option<&'a ast::ClassDef> {
    class_hierarchy(tree, root).find_map(|class| class.classes.get(nested_name))
}

/// MLS §7.1.2 merges declarations of the same element in several base
/// classes. A redeclaration applies to every one of those declarations.
pub(crate) fn find_all_nested_classes_in_hierarchy<'a>(
    tree: &'a ast::ClassTree,
    root: &'a ast::ClassDef,
    nested_name: &str,
) -> Vec<&'a ast::ClassDef> {
    class_hierarchy(tree, root)
        .filter_map(|class| class.classes.get(nested_name))
        .collect()
}
