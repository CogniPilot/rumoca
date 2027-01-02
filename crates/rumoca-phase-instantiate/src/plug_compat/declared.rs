//! MLS §§6.3–6.5. A component redeclaration can prove compatibility without
//! ancestry when declarations alone describe the entire inheritance interface.
//! Keep this sufficient proof separate from the open public interface of siblings.

use super::{InterfaceProof, InterfaceScope, class_flags_compatible, equivalent_selections};
use rumoca_core::{Causality, ClassType, DefId};
use rumoca_ir_ast as ast;
use rustc_hash::FxHashSet;

pub(crate) fn declared_component_match(
    tree: &ast::ClassTree,
    slot: &ast::Component,
    replacement: &str,
    constraint: &str,
) -> bool {
    let (Some(a), Some(b)) = (
        tree.get_class_by_qualified_name(replacement),
        tree.get_class_by_qualified_name(constraint),
    ) else {
        return false;
    };
    let mut proof = InterfaceProof {
        scope: InterfaceScope::Declared,
        ..Default::default()
    };
    matches!(b.class_type, ClassType::Model | ClassType::Block)
        && slot.constraining_modifications.is_empty()
        && slot.modifications.is_empty()
        && class_flags_compatible(tree, a, Some(b))
        && proof.classes(tree, a, b)
        && proof.finish(tree)
}

impl<'tree> InterfaceProof<'tree> {
    pub(super) fn declared_classes(
        &mut self,
        tree: &'tree ast::ClassTree,
        a: &ast::ClassDef,
        b: &ast::ClassDef,
    ) -> bool {
        let (Some(left), Some(right)) = (definition(tree, a), definition(tree, b)) else {
            return false;
        };
        let via_alias = left.def_id != a.def_id || right.def_id != b.def_id;
        left.components.len() == right.components.len()
            && (!via_alias || class_flags_compatible(tree, left, Some(right)))
            && self.members(tree, &left.components, &right.components, &right.class_type)
    }
}

/// Only transparent short definitions may be followed. An ordinary extends
/// clause or a nested class requires an effective interface, even when there
/// are no local components. Check every exposure, including alias prefixes.
fn definition<'a>(
    tree: &'a ast::ClassTree,
    mut class: &'a ast::ClassDef,
) -> Option<&'a ast::ClassDef> {
    let mut seen = FxHashSet::default();
    loop {
        if class.is_replaceable
            || class.is_class_extends
            || !class.classes.is_empty()
            || !class.array_subscripts.is_empty()
            || class.causality != Causality::Empty
        {
            return None;
        }
        if class.extends.is_empty() {
            return ((class.end_name_token.is_some()
                && matches!(class.class_type, ClassType::Model | ClassType::Block))
                || matches!(class.enumeration, Some(ast::EnumDefinition::Explicit(_))))
            .then_some(class);
        }
        let [base] = class.extends.as_slice() else {
            return None;
        };
        if class.end_name_token.is_some()
            || !seen.insert(class.def_id?)
            || !base.modifications.is_empty()
            || !base.break_names.is_empty()
            || !fixed_prefix(tree, &base.base_name, base.base_def_id?)
        {
            return None;
        }
        class = tree.get_class_by_def_id(base.base_def_id?)?;
    }
}

fn fixed_prefix(tree: &ast::ClassTree, name: &ast::Name, id: DefId) -> bool {
    let Some((target, prefix)) = name.resolved_path.split_last() else {
        return false;
    };
    // A partially resolved name can carry the id of its head.
    name.resolved_path.len() >= name.name.len()
        && *target == id
        && prefix.iter().all(|&part| {
            tree.get_class_by_def_id(part)
                .is_some_and(|c| !c.is_replaceable && c.end_name_token.is_some())
        })
}

pub(super) fn members_match(
    tree: &ast::ClassTree,
    a: &ast::Component,
    b: &ast::Component,
    members: &FxHashSet<(DefId, DefId)>,
) -> bool {
    let direct = |c: &ast::Component| {
        c.def_id.is_some()
            && c.type_def_id
                .is_some_and(|id| fixed_prefix(tree, &c.type_name, id))
            && c.modifications.is_empty()
            && c.constrainedby.is_none()
            && !c.is_redeclare
    };
    // Sufficient proof only. Do not infer compatibility across changes in
    // replaceability, declared variability, or availability of a default.
    direct(a)
        && direct(b)
        && a.is_replaceable == b.is_replaceable
        && std::mem::discriminant(&a.variability) == std::mem::discriminant(&b.variability)
        && (b.binding.is_none() || a.binding.is_some())
        && a.is_protected == b.is_protected
        && equivalent_selections(&a.shape_expr, &b.shape_expr, members)
}
