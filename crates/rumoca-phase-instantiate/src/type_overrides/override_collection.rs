//! Collection of the redeclarations effective for one class context.
//!
//! MLS §7.3 redeclarations reach a class through its own nested declarations,
//! through its enclosing package and that package's extends chain, and through
//! extends-modifications. This module walks those sources into a
//! [`TypeOverrideMap`].

use super::class_hierarchy::{
    extends_base_classes, find_all_nested_classes_in_hierarchy, find_nested_class_in_hierarchy,
};
use super::override_map::TypeOverrideMap;
use super::redeclare_values::resolve_redeclare_value_def_id;
use crate::traversal_adapter::{
    redeclare_target_value, walk_class_extends_modifications, walk_nested_classes,
};
use rumoca_core::DefId;
use rumoca_ir_ast as ast;

/// Build a type override map for replaceable type redeclarations (MLS §7.3).
///
/// When a class redeclares a replaceable type (e.g.,
/// `redeclare record extends ThermodynamicState`), inherited components
/// referencing the original type should use the redeclared version.
///
/// This collects type name -> DefId mappings from:
/// 1. The class's own nested classes (redeclared types in this class)
/// 2. The enclosing class's nested classes (sibling type redeclarations)
///
/// Returns a map from unqualified type name to the DefId of the local version.
pub(crate) fn build_type_override_map(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    mod_env: Option<&ast::ModificationEnvironment>,
) -> TypeOverrideMap {
    let mut overrides = TypeOverrideMap::new();

    // 1. Collect from the class's own nested classes
    walk_nested_classes(class, |name, nested| {
        if let Some(def_id) = nested.def_id {
            overrides.insert_alias(ast::QualifiedName::from_ident(name), Some(def_id), def_id);
        }
    });

    // MLS §7.1: nested classes declared in base classes are members of this
    // class, so an inherited replaceable package such as `Medium` is visible
    // to forwarding redeclares of the components declared here.
    collect_nested_overrides_in_extends_chain(tree, class, mod_env, &mut overrides);

    // 2. Collect from the enclosing class's nested classes.
    // This handles the pattern where a record type (like ThermodynamicState)
    // is redeclared in the enclosing package, and components in the model
    // reference it by its short name.
    collect_enclosing_type_overrides(tree, class, mod_env, &mut overrides);

    // 3. Collect package/type redeclarations from extends-modifications
    // (e.g., extends Base(redeclare replaceable package Medium = ...)).
    collect_extends_redeclare_overrides(tree, class, mod_env, &mut overrides);

    overrides
}

/// Collect type overrides from the enclosing class's nested classes.
///
/// Helper for [`build_type_override_map`] to reduce nesting depth.
fn collect_enclosing_type_overrides(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    mod_env: Option<&ast::ModificationEnvironment>,
    overrides: &mut TypeOverrideMap,
) {
    let Some(class_def_id) = class.def_id else {
        return;
    };
    let Some(qualified_name) = tree.def_map.get(&class_def_id) else {
        return;
    };
    let Some(parent_name) = tree.enclosing_class_names_of(qualified_name).next() else {
        return;
    };
    let Some(parent_class) = tree.get_class_by_qualified_name(parent_name) else {
        return;
    };
    // A local class can shadow an enclosing class without redeclaring it.
    // Match inherited slots only within the enclosing class's own hierarchy.
    let mut enclosing = TypeOverrideMap::new();
    collect_nested_overrides_in_extends_chain(tree, parent_class, mod_env, &mut enclosing);
    enclosing.extend_from(overrides);
    *overrides = enclosing;
}

/// Collect nested class overrides from a class and all of its base classes.
///
/// MLS §7.3 redeclarations are inherited through extends-chains, so a derived
/// package can provide the effective type used by descendant models even when
/// the redeclare is not declared directly in the immediate parent package.
fn collect_nested_overrides_in_extends_chain(
    tree: &ast::ClassTree,
    root: &ast::ClassDef,
    mod_env: Option<&ast::ModificationEnvironment>,
    overrides: &mut TypeOverrideMap,
) {
    const MAX_DEPTH: usize = 32;

    let mut to_visit = vec![root];
    let mut visited_def_ids = std::collections::HashSet::<DefId>::new();
    let mut visited_names = std::collections::HashSet::<String>::new();

    for _ in 0..MAX_DEPTH {
        if to_visit.is_empty() {
            break;
        }

        let mut next = Vec::new();
        for class in to_visit.drain(..) {
            if is_visited_class(class, &mut visited_def_ids, &mut visited_names) {
                continue;
            }

            insert_nested_class_overrides(class, overrides);
            insert_extends_redeclare_overrides(tree, class, mod_env, overrides);
            collect_type_attributes(tree, class, overrides);
            next.extend(extends_base_classes(tree, class));
        }
        to_visit = next;
    }
}

/// `extends Parent(T(start = ...))` modifies the inherited type itself,
/// without changing the declaration selected by uses of `T` (MLS §7.2).
fn collect_type_attributes(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    overrides: &mut TypeOverrideMap,
) {
    walk_class_extends_modifications(class, |extend, argument| {
        let ast::Expression::ClassModification {
            target,
            modifications,
            each_flags,
            final_flags,
            redeclare_flags,
            ..
        } = &argument.expr
        else {
            return;
        };
        let [part] = target.parts.as_slice() else {
            return;
        };
        if argument.redeclare || part.subs.is_some() {
            return;
        }
        let Some(base) = extend
            .base_def_id
            .and_then(|id| tree.get_class_by_def_id(id))
        else {
            return;
        };
        let Some(id) = find_nested_class_in_hierarchy(tree, base, part.ident.text.as_ref())
            .filter(|nested| nested.class_type == rumoca_core::ClassType::Type)
            .and_then(|nested| nested.def_id)
        else {
            return;
        };
        overrides.add_type_attributes(
            id,
            modifications
                .iter()
                .enumerate()
                .map(|(i, expr)| ast::ExtendModification {
                    expr: expr.clone(),
                    each: argument.each || each_flags.get(i).copied().unwrap_or(false),
                    final_: argument.final_ || final_flags.get(i).copied().unwrap_or(false),
                    redeclare: redeclare_flags.get(i).copied().unwrap_or(false),
                }),
        );
    });
}

fn insert_extends_redeclare_overrides(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    mod_env: Option<&ast::ModificationEnvironment>,
    overrides: &mut TypeOverrideMap,
) {
    walk_class_extends_modifications(class, |_, ext_mod| {
        let Some((target_name, value_expr)) = redeclare_target_value(ext_mod) else {
            return;
        };
        let Some(def_id) = resolve_redeclare_value_def_id(tree, value_expr, mod_env) else {
            return;
        };
        let alias_def_id = find_nested_class_in_hierarchy(tree, class, target_name)
            .and_then(|nested| nested.def_id);
        overrides.insert_alias_if_absent(
            ast::QualifiedName::from_ident(target_name),
            alias_def_id,
            def_id,
        );
    });
}

/// A class redeclaration written in an extends-modification, such as
/// `extends Host(redeclare model P = Part(k = 3))`, with the modifiers it
/// wrote; `redeclare model P = Part` wrote none.
pub(crate) struct ExtendsClassRedeclaration<'a> {
    /// Every inherited declaration of the redeclared alias (MLS §7.1.2).
    pub(crate) alias_def_ids: Vec<DefId>,
    pub(crate) target_def_id: DefId,
    pub(crate) prefixes: &'a ast::ExtendModification,
    pub(crate) modifications: &'a [ast::Expression],
    pub(crate) each_flags: &'a [bool],
    pub(crate) final_flags: &'a [bool],
}

/// The class redeclarations in the extends-clauses of a class and of its
/// bases, the class's own first.
///
/// [`build_type_override_map`] selects the redeclared classes; this returns
/// the modifiers each redeclaration wrote for its selection (MLS §7.3). A
/// redeclaration that wrote none is returned too: its selection carries no
/// values, and not the values an earlier redeclaration of its base wrote for
/// the same class.
pub(crate) fn extends_class_redeclarations<'a>(
    tree: &'a ast::ClassTree,
    root: &'a ast::ClassDef,
    mod_env: Option<&ast::ModificationEnvironment>,
) -> Vec<ExtendsClassRedeclaration<'a>> {
    const MAX_DEPTH: usize = 32;

    let mut found = Vec::new();
    let mut to_visit = vec![root];
    let mut visited_def_ids = std::collections::HashSet::<DefId>::new();
    let mut visited_names = std::collections::HashSet::<String>::new();
    for _ in 0..MAX_DEPTH {
        let mut next = Vec::new();
        for class in to_visit.drain(..) {
            if is_visited_class(class, &mut visited_def_ids, &mut visited_names) {
                continue;
            }
            walk_class_extends_modifications(class, |_, ext_mod| {
                found.extend(extends_class_redeclaration(tree, root, mod_env, ext_mod));
            });
            next.extend(extends_base_classes(tree, class));
        }
        if next.is_empty() {
            break;
        }
        to_visit = next;
    }
    found
}

fn extends_class_redeclaration<'a>(
    tree: &'a ast::ClassTree,
    root: &'a ast::ClassDef,
    mod_env: Option<&ast::ModificationEnvironment>,
    ext_mod: &'a ast::ExtendModification,
) -> Option<ExtendsClassRedeclaration<'a>> {
    let (target_name, value_expr) = redeclare_target_value(ext_mod)?;
    let ast::Expression::ClassModification {
        modifications,
        each_flags,
        final_flags,
        ..
    } = value_expr
    else {
        return None;
    };
    let target_def_id = resolve_redeclare_value_def_id(tree, value_expr, mod_env)?;
    let alias_def_ids = find_all_nested_classes_in_hierarchy(tree, root, target_name)
        .into_iter()
        .filter_map(|declaration| declaration.def_id)
        .collect();
    Some(ExtendsClassRedeclaration {
        alias_def_ids,
        target_def_id,
        prefixes: ext_mod,
        modifications,
        each_flags,
        final_flags,
    })
}

fn is_visited_class(
    class: &ast::ClassDef,
    visited_def_ids: &mut std::collections::HashSet<DefId>,
    visited_names: &mut std::collections::HashSet<String>,
) -> bool {
    match class.def_id {
        Some(def_id) => !visited_def_ids.insert(def_id),
        None => !visited_names.insert(class.name.text.to_string()),
    }
}

fn insert_nested_class_overrides(class: &ast::ClassDef, overrides: &mut TypeOverrideMap) {
    walk_nested_classes(class, |name, nested| {
        if let Some(def_id) = nested.def_id {
            let alias_path = ast::QualifiedName::from_ident(name);
            let target_def_id = overrides.target_for_path(&alias_path).unwrap_or(def_id);
            overrides.insert_alias_if_absent(alias_path, Some(def_id), target_def_id);
        }
    });
}

/// Collect redeclared type/package overrides from extends clause modifications.
///
/// MLS §7.3: A redeclare in an extends-modification overrides inherited replaceable
/// declarations in the derived class context.
fn collect_extends_redeclare_overrides(
    tree: &ast::ClassTree,
    class: &ast::ClassDef,
    mod_env: Option<&ast::ModificationEnvironment>,
    overrides: &mut TypeOverrideMap,
) {
    walk_class_extends_modifications(class, |_, ext_mod| {
        let Some((target_name, value_expr)) = redeclare_target_value(ext_mod) else {
            return;
        };
        if let Some(def_id) = resolve_redeclare_value_def_id(tree, value_expr, mod_env) {
            let alias_def_id = find_nested_class_in_hierarchy(tree, class, target_name)
                .and_then(|nested| nested.def_id);
            overrides.insert_alias(
                ast::QualifiedName::from_ident(target_name),
                alias_def_id,
                def_id,
            );
        }
    });
}
