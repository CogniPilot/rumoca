//! Class provenance of the component instances of an instantiated model.
//!
//! Computed on request from the resolved tree and the instance overlay; no
//! phase calls it, so a compile pays nothing for it. Every relation is
//! followed by identity: a parameter's owner through the overlay's
//! `InstanceId` containment, a declaration through its `DefId`. Names are
//! rendered only into the output records.

use rumoca_core::{DefId, InstanceId, Variability};
use rumoca_ir_ast as ast;
use rustc_hash::FxHashMap;

/// Depth limit for following `extends` (guards against a cyclic tree).
const MAX_EXTENDS_DEPTH: usize = 64;

/// The class provenance of every enabled class-typed component instance of
/// `overlay`, in overlay order.
pub fn component_provenance(
    tree: &ast::ClassTree,
    overlay: &ast::InstanceOverlay,
) -> Vec<ast::ComponentProvenance> {
    let index = ast::ClassDefIndex::from_tree(tree);
    let declarations = index.component_declarations();
    let classes_by_owner: FxHashMap<InstanceId, &ast::ClassInstanceData> = overlay
        .classes
        .values()
        .filter_map(|class| Some((class.owner_component_id?, class)))
        .collect();
    let mut parameters = parameters_by_owner(overlay);
    overlay
        .components
        .values()
        .filter(|component| !component.is_primitive && !is_disabled(overlay, component))
        .map(|component| {
            let instantiated = classes_by_owner.get(&component.instance_id).copied();
            let declaration = component
                .component_ref
                .as_ref()
                .and_then(|reference| declarations.get(&reference.target_def_id()).copied());
            let mut record = component_record(tree, &index, instantiated, declaration, component);
            record.parameters = parameters
                .remove(&component.instance_id)
                .unwrap_or_default();
            record
        })
        .collect()
}

fn is_disabled(overlay: &ast::InstanceOverlay, component: &ast::InstanceData) -> bool {
    overlay.disabled_components.iter().any(|disabled| {
        component
            .qualified_name
            .starts_with_component_path(disabled)
    })
}

/// Parameter and constant members, keyed by the component instance owning
/// the class instance that declares them.
fn parameters_by_owner(
    overlay: &ast::InstanceOverlay,
) -> FxHashMap<InstanceId, Vec<ast::ParameterProvenance>> {
    let mut out: FxHashMap<InstanceId, Vec<ast::ParameterProvenance>> = FxHashMap::default();
    for member in overlay.components.values() {
        if !member.is_primitive
            || !matches!(
                member.variability,
                Variability::Parameter(_) | Variability::Constant(_)
            )
        {
            continue;
        }
        let owner = member
            .owner_class_id
            .and_then(|class| overlay.classes.get(&class))
            .and_then(|class| class.owner_component_id);
        let (Some(owner), Some((name, _))) = (owner, member.qualified_name.parts.last()) else {
            continue;
        };
        out.entry(owner)
            .or_default()
            .push(ast::ParameterProvenance {
                name: name.clone(),
                path: member.qualified_name.to_flat_string(),
            });
    }
    out
}

fn component_record(
    tree: &ast::ClassTree,
    index: &ast::ClassDefIndex<'_>,
    instantiated: Option<&ast::ClassInstanceData>,
    declaration: Option<&ast::Component>,
    component: &ast::InstanceData,
) -> ast::ComponentProvenance {
    let class_def_id = instantiated
        .and_then(|class| class.class_def_id)
        .or(component.type_def_id);
    let declared_def_id = declaration.and_then(|decl| decl.type_def_id);
    let class_def = class_def_id.and_then(|id| index.get(id));
    let mut extends = Vec::new();
    if let Some(class) = class_def {
        collect_extends(index, class, &mut extends, 0);
    }
    let modifiers = declaration.map(modifiers_of).unwrap_or_default();
    let class_overrides = !component.class_overrides.is_empty()
        || instantiated.is_some_and(|class| !class.class_overrides.is_empty())
        || component.has_forwarding_class_redeclare;
    ast::ComponentProvenance {
        path: component.qualified_name.to_flat_string(),
        class_name: class_def_id.and_then(|id| qualified_name(index, id)),
        declared_class: declared_def_id.and_then(|id| qualified_name(index, id)),
        class_file: class_def
            .and_then(|class| tree.source_map.name(class.location.source))
            .map(str::to_string),
        extends,
        redeclared: matches!((class_def_id, declared_def_id), (Some(a), Some(b)) if a != b),
        redeclare_modifiers: modifiers.iter().any(|modifier| modifier.redeclare),
        class_overrides,
        modifiers,
        parameters: Vec::new(),
    }
}

fn qualified_name(index: &ast::ClassDefIndex<'_>, def_id: DefId) -> Option<String> {
    index.qualified_name(def_id).map(str::to_string)
}

/// The resolved bases of `class`, transitively, each once.
fn collect_extends(
    index: &ast::ClassDefIndex<'_>,
    class: &ast::ClassDef,
    out: &mut Vec<String>,
    depth: usize,
) {
    if depth > MAX_EXTENDS_DEPTH {
        return;
    }
    for base_id in class.extends.iter().filter_map(|ext| ext.base_def_id) {
        let Some(name) = qualified_name(index, base_id) else {
            continue;
        };
        if out.contains(&name) {
            continue;
        }
        out.push(name);
        if let Some(base) = index.get(base_id) {
            collect_extends(index, base, out, depth + 1);
        }
    }
}

/// The modifiers of a declaration. The parser fills the `each`/`final`/
/// `redeclare` flag vectors in step with `source_modifications`.
fn modifiers_of(decl: &ast::Component) -> Vec<ast::ModifierProvenance> {
    let flag = |flags: &[bool], index: usize| flags.get(index).copied().unwrap_or(false);
    decl.source_modifications
        .iter()
        .enumerate()
        .map(|(index, expr)| ast::ModifierProvenance {
            name: modified_name(expr),
            each: flag(&decl.source_modification_each_flags, index),
            is_final: flag(&decl.source_modification_final_flags, index),
            redeclare: flag(&decl.source_modification_redeclare_flags, index),
        })
        .collect()
}

fn modified_name(expr: &ast::Expression) -> String {
    match expr {
        ast::Expression::Modification { target, .. }
        | ast::Expression::ClassModification { target, .. } => target.to_string(),
        ast::Expression::NamedArgument { name, .. } => name.text.to_string(),
        ast::Expression::ComponentReference(target) => target.to_string(),
        _ => String::new(),
    }
}
