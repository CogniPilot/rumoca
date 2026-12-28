//! Member identity proofs inside a selected redeclare target class.
//!
//! Once instantiation selects the concrete class for a replaceable alias, every
//! member segment of a deferred reference or of a class-override modifier is
//! re-proved against the selected class and its effective components.

use super::class_hierarchy::find_nested_class_in_hierarchy;
use super::override_collection::build_type_override_map;
use crate::{InstantiateError, InstantiateResult};
use rumoca_core::DefId;
use rumoca_ir_ast as ast;

/// Prove the declaration of every member segment from `first_member` on.
///
/// `occurrence_selection` returns the class the materialized occurrences of a
/// member path (the declarations proved so far) selected, when an occurrence
/// source exists. Where it names one, it decides the declaring class of the
/// next segment: a redeclared component (`h(redeclare R2 r)`) is typed by
/// its new declaration, and one declared through a replaceable alias is
/// typed per occurrence (MLS §7.3). Otherwise the class the class tree
/// records for the member decides.
pub(super) fn resolve_member_reference_in_class(
    tree: &ast::ClassTree,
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
    // MLS 7.3: a member typed by a replaceable class of the selected class's
    // package is typed by that package's redeclaration, not the nominal class.
    let package_overrides = tree
        .get_class_by_def_id(selected_class_def_id)
        .map(|selected| build_type_override_map(tree, selected, None));
    let mut identities = Vec::with_capacity(reference.parts.len().saturating_sub(first_member));
    for (index, part) in reference.parts.iter().enumerate().skip(first_member) {
        let owner_class = tree
            .get_class_by_def_id(owner_class_def_id)
            .ok_or_else(|| {
                Box::new(InstantiateError::redeclare_error(
                    root.ident.text.as_ref(),
                    "selected redeclare class is absent from the resolved class tree",
                    reference.span,
                ))
            })?;
        if let Some((component_def_id, declared_owner_def_id)) = resolve_component_member_step(
            tree,
            owner_class,
            part.ident.text.as_ref(),
            reference.span,
        )? {
            identities.push(component_def_id);
            if index + 1 < reference.parts.len() {
                let next_owner_def_id = occurrence_owner(
                    occurrence_selection,
                    &identities,
                    declared_owner_def_id,
                    part.ident.text.as_ref(),
                    reference.span,
                )?;
                owner_class_def_id = package_overrides
                    .as_ref()
                    .and_then(|overrides| overrides.target_for_alias_def_id(next_owner_def_id))
                    .unwrap_or(next_owner_def_id);
            }
            continue;
        }
        let nested = find_nested_class_in_hierarchy(tree, owner_class, part.ident.text.as_ref())
            .ok_or_else(|| {
                Box::new(InstantiateError::redeclare_error(
                    part.ident.text.as_ref(),
                    "selected redeclare class has no such member",
                    reference.span,
                ))
            })?;
        let target_def_id = nested.def_id.ok_or_else(|| {
            Box::new(InstantiateError::redeclare_error(
                part.ident.text.as_ref(),
                "effective nested redeclare member has no declaration identity",
                reference.span,
            ))
        })?;
        identities.push(target_def_id);
        owner_class_def_id = target_def_id;
    }
    Ok(identities)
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

/// The declaration of one component member and the class the class tree
/// records for it, if any.
fn resolve_component_member_step(
    tree: &ast::ClassTree,
    owner_class: &ast::ClassDef,
    member_name: &str,
    span: rumoca_core::Span,
) -> InstantiateResult<Option<(DefId, Option<DefId>)>> {
    let effective_components = crate::get_effective_components(tree, owner_class)?;
    let Some(component) = effective_components.get(member_name) else {
        return Ok(None);
    };
    let component_def_id = component.def_id.ok_or_else(|| {
        Box::new(InstantiateError::redeclare_error(
            member_name,
            "effective redeclare member has no declaration identity",
            span,
        ))
    })?;
    Ok(Some((component_def_id, component.type_def_id)))
}

pub(crate) fn resolve_class_override_modifier_targets(
    tree: &ast::ClassTree,
    selected_class_def_id: DefId,
    modifiers: Vec<ast::Expression>,
) -> InstantiateResult<Vec<ast::Expression>> {
    modifiers
        .into_iter()
        .map(|modifier| match modifier {
            ast::Expression::Modification {
                mut target,
                value,
                span,
            } => {
                let identities = resolve_member_reference_in_class(
                    tree,
                    selected_class_def_id,
                    &target,
                    0,
                    &mut |_| Ok(None),
                )?;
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
