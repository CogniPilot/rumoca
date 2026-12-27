//! The package a component's type is spelled through, when Resolve resolved
//! the type outright (MLS §5.3, §7.3).
//!
//! `package Medium = Modelica.Media.Air.MoistAir` is not replaceable, so
//! `Medium.BaseProperties medium` resolves straight to the type class and
//! Instantiate records no type root: nothing says which package the
//! component's class reads its package constants from. That package is the
//! one the first segment of the type name denotes, through any short class
//! definitions (`package Medium = MoistAir` extends `MoistAir` and adds
//! nothing). It is accepted only when the component's type class is declared
//! in it or in a package it extends; otherwise there is no answer, and the
//! constant lookup falls back to what the declaration alone determines.

use rumoca_core::{DefId, InstanceId};
use rumoca_ir_ast as ast;
use rustc_hash::{FxHashMap, FxHashSet};

/// Short class definitions followed before giving up (a cycle or a chain this
/// long is not an alias the lookup relies on).
const MAX_ALIAS_DEPTH: usize = 16;

#[derive(Clone, Copy)]
struct LexicalPackage {
    id: DefId,
    unqualified_member: bool,
}

/// For each component whose qualified type has no recorded root, the package
/// its type name is spelled through.
pub(crate) fn component_type_alias_packages(
    overlay: &ast::InstanceOverlay,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    ctx: &super::Context,
) -> Result<FxHashMap<InstanceId, DefId>, crate::FlattenError> {
    let package_def_ids = &ctx.package_def_ids;
    // A class instance no component owns (the model being flattened, and any
    // other such instance in the overlay) reads its constants through the
    // package that declares its class (`TwoPhaseWater.ExtendedProperties`
    // simulated on its own reads TwoPhaseWater's `nS`), when that package
    // declares or inherits the class.
    let root = overlay
        .classes
        .values()
        .filter(|class| class.owner_component_id.is_none())
        .filter_map(|class| {
            let model = class.class_def_id?;
            let package = class_index.parent_def_id(model)?;
            (package_def_ids.contains(&package)
                && declares_or_inherits(class_index, package, model))
            .then_some((
                class.instance_id,
                LexicalPackage {
                    id: package,
                    unqualified_member: false,
                },
            ))
        });
    let mut packages = lexical_packages(overlay, tree, class_index, package_def_ids)?;
    packages.extend(root);
    let mut result = FxHashMap::default();
    for (&id, &lexical) in &packages {
        let Some(component) = overlay.get_component(id) else {
            result.insert(id, lexical.id);
            continue;
        };
        let package = enclosing_exposure(overlay, class_index, ctx, &packages, id);
        // Check the selected type after following its enclosing instance:
        // the type may be a redeclaration absent from the lexical base.
        if component
            .type_def_id
            .is_some_and(|ty| declares_or_inherits(class_index, package, ty))
        {
            result.insert(id, package);
        }
    }
    Ok(result)
}

/// The packages named by the original type paths, and the subset of their
/// components whose types are unqualified members of those packages.
fn lexical_packages(
    overlay: &ast::InstanceOverlay,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    package_def_ids: &FxHashSet<DefId>,
) -> Result<FxHashMap<InstanceId, LexicalPackage>, crate::FlattenError> {
    let class_scopes: FxHashMap<DefId, rumoca_core::ScopeId> = tree
        .scope_to_class
        .iter()
        .map(|(scope, class)| (*class, *scope))
        .collect();
    let mut packages = FxHashMap::default();
    for component in overlay.components.values().filter(|component| {
        component.type_reference_root_def_id.is_none() && component.type_def_id.is_some()
    }) {
        let Some(declared_in) = component.declaration_scope() else {
            continue;
        };
        class_index.get(declared_in).ok_or_else(|| {
            crate::FlattenError::missing_source_context(format!(
                "component `{}` is declared in {}, a class the class tree does not hold",
                component.qualified_name.to_flat_string(),
                ast::UnknownScope(ast::SourceScope::Lexical(declared_in))
            ))
        })?;
        let Some(&scope) = class_scopes.get(&declared_in) else {
            continue;
        };
        let type_path = rumoca_core::ComponentPath::from_flat_path(&component.type_name);
        let package = match type_path.len() {
            0 => None,
            1 => member_package(tree, scope, &type_path),
            _ => type_path.prefix(1).and_then(|head| {
                tree.scope_tree
                    .lookup(scope, &head)
                    .and_then(|spelled| alias_target(class_index, spelled))
            }),
        };
        if let Some(package) = package.filter(|package| package_def_ids.contains(package)) {
            packages.insert(
                component.instance_id,
                LexicalPackage {
                    id: package,
                    unqualified_member: type_path.len() == 1,
                },
            );
        }
    }
    Ok(packages)
}

/// An unqualified type declared alongside the enclosing class is inherited
/// through the same package (MLS §7.3). Explicit paths, imports and
/// encapsulated boundaries end the walk. Consult the original lexical map
/// throughout so neither alias selection nor a redeclaration depends on
/// the order of components in the instance overlay.
fn enclosing_exposure(
    overlay: &ast::InstanceOverlay,
    index: &ast::ClassDefIndex<'_>,
    ctx: &super::Context,
    packages: &FxHashMap<InstanceId, LexicalPackage>,
    mut component: InstanceId,
) -> DefId {
    let mut package = packages[&component].id;
    while packages
        .get(&component)
        .is_some_and(|lexical| lexical.unqualified_member)
    {
        let Some(owner) = overlay
            .get_component(component)
            .and_then(|data| data.owner_class_id)
            .and_then(|class| ctx.constant_owner_for_class(class))
        else {
            break;
        };
        let Some(parent) = ctx
            .component_type_package(owner)
            .map(|(id, _)| id)
            .or_else(|| packages.get(&owner).map(|lexical| lexical.id))
        else {
            break;
        };
        if !inherits_package(index, parent, package) {
            break;
        }
        component = owner;
        package = parent;
    }
    package
}

/// For a type named by one identifier (`ExtendedProperties medium` written
/// inside the package that declares it), the class whose member the name is:
/// the first scope, walking outward from where the component was declared,
/// that declares or inherits it (MLS 3.7 section 5.3, in Resolve's order). A
/// name an import supplies, or one found past an encapsulated boundary, has
/// no enclosing package to read constants through, so there is no answer.
fn member_package(
    tree: &ast::ClassTree,
    scope: rumoca_core::ScopeId,
    name: &rumoca_core::ComponentPath,
) -> Option<DefId> {
    let mut current = Some(scope);
    while let Some(scope_id) = current {
        let scope = tree.scope_tree.get(scope_id)?;
        if tree.scope_tree.lookup_member(scope_id, name).is_some() {
            return tree.scope_to_class.get(&scope_id).copied();
        }
        if scope
            .imports
            .iter()
            .any(|import| import.resolves(name).is_some())
            || scope.is_encapsulated()
        {
            return None;
        }
        current = scope.parent;
    }
    None
}

/// The class a chain of short class definitions without modifications ends
/// at; any other class is its own target.
fn alias_target(class_index: &ast::ClassDefIndex<'_>, mut class: DefId) -> Option<DefId> {
    for _ in 0..MAX_ALIAS_DEPTH {
        let def = class_index.get(class)?;
        let [extend] = def.extends.as_slice() else {
            return Some(class);
        };
        let pure_alias = extend.modifications.is_empty()
            && def.components.is_empty()
            && def.classes.is_empty()
            && def.equations.is_empty()
            && def.algorithms.is_empty();
        if !pure_alias {
            return Some(class);
        }
        class = extend.base_def_id?;
    }
    None
}

/// Whether `type_class` is declared in `package` or in a package `package`
/// extends, directly or through its bases.
fn declares_or_inherits(
    class_index: &ast::ClassDefIndex<'_>,
    package: DefId,
    type_class: DefId,
) -> bool {
    let Some(declaring) = class_index.parent_def_id(type_class) else {
        return false;
    };
    inherits_package(class_index, package, declaring)
}

fn inherits_package(
    class_index: &ast::ClassDefIndex<'_>,
    package: DefId,
    declaring: DefId,
) -> bool {
    let mut pending = vec![package];
    let mut seen = FxHashSet::default();
    while let Some(class) = pending.pop() {
        if class == declaring {
            return true;
        }
        if !seen.insert(class) {
            continue;
        }
        if let Some(def) = class_index.get(class) {
            pending.extend(def.extends.iter().filter_map(|extend| extend.base_def_id));
        }
    }
    false
}
