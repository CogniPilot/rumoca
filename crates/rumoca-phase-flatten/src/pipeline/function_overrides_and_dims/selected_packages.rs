//! A nested function can use a replaceable package of its enclosing
//! class, both in a short definition and in its body (MLS §5.3, §7.3).
//! The same declaration can be reached through several different packages.

use super::function_alias_requires_exact_selection;
use rumoca_core::{
    ClassType, ComponentPath, ComponentRefPart, ComponentReference, DefId, Reference,
};
use rumoca_ir_ast::{ClassDef, ClassDefIndex, ClassTree, Expression};

pub(crate) struct SelectedPackages {
    owners: Vec<ComponentRefPart>,
    bindings: Vec<(DefId, DefId)>,
}

impl SelectedPackages {
    /// Both sides of a package redeclaration are resolved in the source.
    /// A homonymous package in another scope has a different slot.
    pub(crate) fn of_call(
        tree: &ClassTree,
        index: &ClassDefIndex<'_>,
        occurrence: &ComponentReference,
    ) -> Option<Self> {
        let (leaf, owners) = occurrence.parts().split_last()?;
        let owner = owners.last()?;
        let function = index.get(leaf.def_id)?;
        if function.class_type != ClassType::Function
            || index.parent_def_id(leaf.def_id) != Some(owner.def_id)
        {
            return None;
        }
        let mut bindings = Vec::new();
        for package in owners
            .iter()
            .rev()
            .filter_map(|part| index.get(part.def_id))
            .filter(|class| class.class_type == ClassType::Package)
        {
            bindings.extend(
                package
                    .extends
                    .iter()
                    .flat_map(|ext| &ext.modifications)
                    .filter(|m| m.redeclare)
                    .filter_map(|m| package_binding(tree, index, package, &m.expr)),
            );
        }
        (!bindings.is_empty()).then(|| Self {
            owners: owners.to_vec(),
            bindings,
        })
    }

    /// Name a relative helper through the same exposing package as the
    /// caller. An import or an explicit outside path is not such a member.
    pub(super) fn expose_callee(
        &self,
        tree: &ClassTree,
        index: &ClassDefIndex<'_>,
        reference: &Reference,
    ) -> Option<Reference> {
        let path = reference.component_ref()?;
        let root = path.parts().first()?;
        if self.bindings.iter().any(|(slot, _)| *slot == root.def_id)
            || index.get(path.target_def_id())?.class_type != ClassType::Function
        {
            return None;
        }
        let name = ComponentPath::from_parts([root.ident.as_str()]);
        let parent = self.owners.iter().rposition(|owner| {
            index
                .get(owner.def_id)
                .and_then(|class| class.scope_id)
                .and_then(|scope| tree.scope_tree.lookup_member(scope, &name))
                == Some(root.def_id)
        })?;
        let mut parts = self.owners[..=parent].to_vec();
        for part in &mut parts {
            part.span = root.span;
        }
        parts.extend_from_slice(path.parts());
        let path = path.with_replaced_parts(parts).ok()?;
        Some(
            reference
                .with_rewritten_component_reference(path.to_var_name().as_str(), path)
                .without_resolved_function(),
        )
    }

    /// A short name has only a resolved base, so prove its package by
    /// replaying the original lexical lookup and checking that base.
    pub(crate) fn alias_member(
        &self,
        tree: &ClassTree,
        index: &ClassDefIndex<'_>,
        function: &ClassDef,
    ) -> Option<DefId> {
        if !function_alias_requires_exact_selection(function) {
            return None;
        }
        let [base] = function.extends.as_slice() else {
            return None;
        };
        let [root, leaf] = base.base_name.name.as_slice() else {
            return None;
        };
        let package = ComponentPath::from_parts([root.text.as_ref()]);
        let slot = tree.scope_tree.lookup(function.scope_id?, &package)?;
        self.member(tree, index, slot, leaf.text.as_ref(), base.base_def_id?)
    }

    pub(super) fn body_member(
        &self,
        tree: &ClassTree,
        index: &ClassDefIndex<'_>,
        occurrence: &ComponentReference,
    ) -> Option<DefId> {
        let [root, leaf] = occurrence.parts() else {
            return None;
        };
        self.member(tree, index, root.def_id, &leaf.ident, leaf.def_id)
    }

    fn member(
        &self,
        tree: &ClassTree,
        index: &ClassDefIndex<'_>,
        slot: DefId,
        member: &str,
        declared: DefId,
    ) -> Option<DefId> {
        let &(_, provider) = self.bindings.iter().find(|(id, _)| *id == slot)?;
        let name = ComponentPath::from_parts([member]);
        let lookup = |package| {
            tree.scope_tree
                .lookup_member(index.get(package)?.scope_id?, &name)
        };
        if lookup(slot)? != declared {
            return None;
        }
        let selected = lookup(provider)?;
        let class = index.get(selected)?;
        (class.class_type == ClassType::Function
            && !class.partial
            && index.parent_def_id(selected) == Some(provider))
        .then_some(selected)
    }
}

fn package_binding(
    tree: &ClassTree,
    index: &ClassDefIndex<'_>,
    owner: &ClassDef,
    expr: &Expression,
) -> Option<(DefId, DefId)> {
    let Expression::Modification { target, value, .. } = expr else {
        return None;
    };
    let slot = target.target_def_id()?;
    let declaration = index.get(slot)?;
    if declaration.class_type != ClassType::Package || !declaration.is_replaceable {
        return None;
    }
    let Expression::ClassModification {
        target,
        modifications,
        ..
    } = value.as_ref()
    else {
        return None;
    };
    let provider = target.target_def_id()?;
    let key = ComponentPath::from_parts([declaration.name.text.as_ref()]);
    (modifications.is_empty()
        && tree.scope_tree.lookup_member(owner.scope_id?, &key) == Some(slot)
        && index.get(provider)?.class_type == ClassType::Package)
        .then_some((slot, provider))
}
