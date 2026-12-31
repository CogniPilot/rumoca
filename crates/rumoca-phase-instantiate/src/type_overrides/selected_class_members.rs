//! Member identity proofs inside a selected redeclare target class.
//!
//! Once instantiation selects the concrete class for a replaceable alias, every
//! member segment of a deferred reference or of a class-override modifier is
//! re-proved against the selected class and its effective components.

use super::class_hierarchy::find_nested_class_in_hierarchy;
use super::override_collection::build_type_override_map;
use super::override_map::TypeOverrideMap;
use crate::{InstantiateError, InstantiateResult};
use rumoca_core::DefId;
use rumoca_ir_ast as ast;
use rustc_hash::FxHashMap;
use std::collections::hash_map::Entry;

struct Member {
    declaration: Option<DefId>,
    declared_type: Option<DefId>,
}

impl From<ast::Component> for Member {
    fn from(component: ast::Component) -> Self {
        Self {
            declaration: component.def_id,
            declared_type: component.type_def_id,
        }
    }
}

/// Only declarations are invariant within a class tree. Each reference still
/// asks its own materialized occurrence which class owns the next segment.
pub(super) struct SelectedClassMembers<'a> {
    tree: &'a ast::ClassTree,
    components: FxHashMap<DefId, FxHashMap<String, Member>>,
    packages: FxHashMap<DefId, TypeOverrideMap>,
}

impl<'a> SelectedClassMembers<'a> {
    pub(super) fn new(tree: &'a ast::ClassTree) -> Self {
        Self {
            tree,
            components: FxHashMap::default(),
            packages: FxHashMap::default(),
        }
    }

    // MLS §7.3. Only intermediate components can require the enclosing
    // package's redeclaration of a replaceable member type.
    fn selected_owner(&mut self, selected: DefId, declared: DefId) -> DefId {
        let Some(class) = self.tree.get_class_by_def_id(selected) else {
            return declared;
        };
        self.packages
            .entry(selected)
            .or_insert_with(|| build_type_override_map(self.tree, class, None))
            .target_for_alias_def_id(declared)
            .unwrap_or(declared)
    }

    /// Prove the declaration of every member segment from `first_member` on.
    ///
    /// `occurrence_selection` returns the class the materialized occurrences of a
    /// member path (the declarations proved so far) selected, when an occurrence
    /// source exists. Where it names one, it decides the declaring class of the
    /// next segment: a redeclared component (`h(redeclare R2 r)`) is typed by
    /// its new declaration, and one declared through a replaceable alias is
    /// typed per occurrence (MLS §7.3). Otherwise the class the class tree
    /// records for the member decides.
    pub(super) fn resolve(
        &mut self,
        selected_class_def_id: DefId,
        reference: &ast::ComponentReference,
        first_member: usize,
        occurrence_selection: &mut dyn FnMut(&[DefId]) -> InstantiateResult<Option<DefId>>,
    ) -> InstantiateResult<Vec<DefId>> {
        let root = reference.parts.first().ok_or_else(|| {
            Box::new(InstantiateError::redeclare_error(
                "<empty>",
                "deferred reference has no root",
                reference.span,
            ))
        })?;
        let mut owner_class_def_id = selected_class_def_id;
        let mut identities = Vec::with_capacity(reference.parts.len().saturating_sub(first_member));
        for (index, part) in reference.parts.iter().enumerate().skip(first_member) {
            let owner_class = self
                .tree
                .get_class_by_def_id(owner_class_def_id)
                .ok_or_else(|| {
                    Box::new(InstantiateError::redeclare_error(
                        root.ident.text.as_ref(),
                        "selected redeclare class is absent from the resolved class tree",
                        reference.span,
                    ))
                })?;
            let Some((component_def_id, declared_owner_def_id)) = self
                .resolve_component_member_step(
                    owner_class_def_id,
                    owner_class,
                    part.ident.text.as_ref(),
                    reference.span,
                )?
            else {
                let target_def_id =
                    self.nested_member(owner_class, part.ident.text.as_ref(), reference.span)?;
                identities.push(target_def_id);
                owner_class_def_id = target_def_id;
                continue;
            };
            identities.push(component_def_id);
            if index + 1 < reference.parts.len() {
                let next_owner_def_id = occurrence_owner(
                    occurrence_selection,
                    &identities,
                    declared_owner_def_id,
                    part.ident.text.as_ref(),
                    reference.span,
                )?;
                owner_class_def_id = self.selected_owner(selected_class_def_id, next_owner_def_id);
            }
        }
        Ok(identities)
    }

    fn nested_member(
        &self,
        owner: &ast::ClassDef,
        name: &str,
        span: rumoca_core::Span,
    ) -> InstantiateResult<DefId> {
        let error = |reason| Box::new(InstantiateError::redeclare_error(name, reason, span));
        let nested = find_nested_class_in_hierarchy(self.tree, owner, name)
            .ok_or_else(|| error("selected redeclare class has no such member"))?;
        nested
            .def_id
            .ok_or_else(|| error("effective nested redeclare member has no declaration identity"))
    }

    /// The declaration of one component member and the class the class tree
    /// records for it, if any.
    fn resolve_component_member_step(
        &mut self,
        owner: DefId,
        owner_class: &ast::ClassDef,
        member_name: &str,
        span: rumoca_core::Span,
    ) -> InstantiateResult<Option<(DefId, Option<DefId>)>> {
        let effective_components = match self.components.entry(owner) {
            Entry::Occupied(entry) => entry.into_mut(),
            Entry::Vacant(entry) => {
                let members = crate::get_effective_components(self.tree, owner_class)?;
                entry.insert(
                    members
                        .into_iter()
                        .map(|(name, component)| (name, Member::from(component)))
                        .collect(),
                )
            }
        };
        let Some(component) = effective_components.get(member_name) else {
            return Ok(None);
        };
        let component_def_id = component.declaration.ok_or_else(|| {
            Box::new(InstantiateError::redeclare_error(
                member_name,
                "effective redeclare member has no declaration identity",
                span,
            ))
        })?;
        Ok(Some((component_def_id, component.declared_type)))
    }
}

/// The class the materialized occurrences of a member path selected, else
/// the one the class tree records for its last member.
fn occurrence_owner(
    occurrence_selection: &mut dyn FnMut(&[DefId]) -> InstantiateResult<Option<DefId>>,
    path: &[DefId],
    declared: Option<DefId>,
    member_name: &str,
    span: rumoca_core::Span,
) -> InstantiateResult<DefId> {
    occurrence_selection(path)?.or(declared).ok_or_else(|| {
        Box::new(InstantiateError::redeclare_error(
            member_name,
            "intermediate redeclare member has no resolved class identity",
            span,
        ))
    })
}

pub(crate) fn resolve_class_override_modifier_targets(
    tree: &ast::ClassTree,
    selected_class_def_id: DefId,
    modifiers: Vec<ast::Expression>,
) -> InstantiateResult<Vec<ast::Expression>> {
    let mut members = SelectedClassMembers::new(tree);
    modifiers
        .into_iter()
        .map(|modifier| match modifier {
            ast::Expression::Modification {
                mut target,
                value,
                span,
            } => {
                let identities =
                    members.resolve(selected_class_def_id, &target, 0, &mut |_| Ok(None))?;
                for (part, def_id) in target.parts.iter_mut().zip(identities) {
                    part.def_id = Some(def_id);
                }
                Ok(ast::Expression::Modification {
                    target,
                    value,
                    span,
                })
            }
            other => Ok(other),
        })
        .collect()
}
