//! A nested function can use a replaceable member of its enclosing class,
//! both in a short definition and in its body (MLS §5.3, §7.3). Each
//! occurrence needs the bindings of the owners through which it was reached.

use super::{
    FlattenError, FunctionSlot, OverrideFunctionMap, OverrideTarget,
    collect_extends_redeclare_aliases_for_class, exact_package_chain_contains_def_id,
    function_alias_requires_exact_selection,
};
use rumoca_core::{
    ClassType, ComponentPath, ComponentRefPart, ComponentReference, DefId, Reference,
};
use rumoca_ir_ast::{ClassDef, ClassDefIndex, ClassTree, Expression};

#[derive(Clone, Default)]
pub(crate) struct SelectedOwners {
    owners: Vec<ComponentRefPart>,
    packages: Vec<(DefId, DefId)>,
    functions: Vec<OverrideTarget>,
}

impl SelectedOwners {
    /// Read bindings from outside in so each right-hand side selects
    /// the declaration visible where the redeclaration was written.
    pub(crate) fn of_call(
        tree: &ClassTree,
        index: &ClassDefIndex<'_>,
        occurrence: &ComponentReference,
    ) -> Option<Self> {
        let (leaf, owners) = occurrence.parts().split_last()?;
        let owner = owners.last()?;
        let function = index.get(leaf.def_id)?;
        if function.class_type != ClassType::Function || !exposes(index, owner.def_id, leaf.def_id)
        {
            return None;
        }
        let mut selected = Self::default();
        for part in owners {
            let Some(class) = index.get(part.def_id) else {
                continue;
            };
            match class.class_type {
                ClassType::Package => selected.packages.extend(
                    class
                        .extends
                        .iter()
                        .flat_map(|ext| &ext.modifications)
                        .filter(|m| m.redeclare)
                        .filter_map(|m| package_binding(tree, index, class, &m.expr)),
                ),
                ClassType::Function => {
                    let mut local = OverrideFunctionMap::default();
                    collect_extends_redeclare_aliases_for_class(
                        tree,
                        index,
                        class,
                        index.qualified_name(part.def_id)?,
                        &mut local,
                    );
                    selected.bind_targets(&mut local);
                    selected
                        .functions
                        .extend(local.into_values().filter(is_function_binding));
                }
                _ => {}
            }
        }
        if selected.packages.is_empty() && selected.functions.is_empty() {
            return None;
        }
        selected.owners = owners.to_vec();
        Some(selected)
    }

    /// Use the enclosing instance when the RHS of a redeclare denotes
    /// one of its slots. Keep the local slot that the modifier fills.
    fn bind_targets(&self, local: &mut OverrideFunctionMap) {
        for target in local.values_mut() {
            if let Some(binding) = self.function(target.def_id) {
                target.def_id = binding.def_id;
                target.name.clone_from(&binding.name);
                target
                    .modifier_args
                    .extend_from_slice(&binding.modifier_args);
            }
        }
    }

    pub(super) fn function(&self, slot: DefId) -> Option<&OverrideTarget> {
        self.functions
            .iter()
            .rev()
            .find(|binding| binding.function_slot == FunctionSlot::Exact(slot))
    }

    /// A relative call of a nested helper carries its exposing function,
    /// including any inherited slots, into collection of the helper's body.
    pub(super) fn for_body(
        outer: Option<&Self>,
        index: &ClassDefIndex<'_>,
        function: &rumoca_core::Function,
        local: &mut OverrideFunctionMap,
    ) -> Result<Option<Self>, FlattenError> {
        if !local.values().any(is_function_binding)
            && outer.is_none_or(|scope| scope.functions.is_empty())
        {
            return Ok(None);
        }
        let owner = function
            .def_id
            .and_then(|id| crate::functions::class_path_reference(index, id, function.span));
        let path = owner
            .as_ref()
            .and_then(Reference::component_ref)
            .ok_or_else(|| {
                FlattenError::missing_function_selection_identity(
                    function.name.as_str(),
                    "function with redeclared slots lacks its resolved owner path",
                    function.span,
                )
            })?;
        let mut body = outer.cloned().unwrap_or_default();
        if body.owners.is_empty() {
            body.owners.extend_from_slice(path.parts());
        } else {
            body.owners.push(
                path.parts()
                    .last()
                    .expect("checked path is nonempty")
                    .clone(),
            );
        }
        body.bind_targets(local);
        body.functions
            .extend(local.values().filter(|t| is_function_binding(t)).cloned());
        Ok(Some(body))
    }

    /// Name a relative helper through the same exposing owner as the
    /// caller. An import or an explicit outside path is not such a member.
    pub(super) fn expose_callee(
        &self,
        tree: &ClassTree,
        index: &ClassDefIndex<'_>,
        reference: &Reference,
    ) -> Option<Reference> {
        let path = reference.component_ref()?;
        let root = path.parts().first()?;
        if self.packages.iter().any(|(slot, _)| *slot == root.def_id)
            || self.function(root.def_id).is_some()
            || index.get(path.target_def_id())?.class_type != ClassType::Function
        {
            return None;
        }
        let name = ComponentPath::from_parts([root.ident.as_str()]);
        let parent = self.owners.iter().rposition(|owner| {
            if index
                .get(owner.def_id)
                .is_some_and(|class| class.class_type == ClassType::Function)
            {
                return exposes(index, owner.def_id, root.def_id);
            }
            if self.packages.is_empty() {
                return false;
            }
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
        if !function_alias_requires_exact_selection(index, function) {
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
        let &(_, provider) = self.packages.iter().rev().find(|(id, _)| *id == slot)?;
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

fn is_function_binding(target: &OverrideTarget) -> bool {
    target.function_slot != FunctionSlot::Unrelated
}

fn exposes(index: &ClassDefIndex<'_>, owner: DefId, member: DefId) -> bool {
    let Some(parent) = index.parent_def_id(member) else {
        return false;
    };
    owner == parent
        || (index
            .get(owner)
            .is_some_and(|class| class.class_type == ClassType::Function)
            && exact_package_chain_contains_def_id(index, owner, parent, &mut Default::default())
                == Ok(true))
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
