//! Extraction of component-level class overrides from resolved modifiers.
//!
//! Persisting the selections proved here lets downstream phases evaluate
//! instance-scoped constants of a redeclared class or package.

use super::class_hierarchy::{
    find_all_nested_classes_in_hierarchy, find_nested_class_in_hierarchy,
};
use super::component_redeclare_validation::{
    reject_unmarked_component_class_replacement, validate_component_class_redeclare_target,
    validate_component_source_modifier_metadata,
};
use super::override_map::TypeOverrideMap;
use super::redeclare_modifiers::{
    class_redeclare_modifier_args, class_redeclare_target_ref,
    component_source_modifier_target_name,
};
use super::redeclare_values::resolve_cref_def_id;
use super::selected_class_members::resolve_class_override_modifier_targets;
use crate::{InstantiateError, InstantiateResult, location_to_span};
use rumoca_ir_ast as ast;
use rumoca_ir_ast::AstIndexMap as IndexMap;

/// MLS §7.3: component-level redeclare modifiers can target replaceable nested
/// classes declared in base classes (via extends). Persisting these resolved
/// overrides enables downstream phases to evaluate instance-scoped constants.
pub(crate) fn extract_component_class_overrides(
    tree: &ast::ClassTree,
    comp: &ast::Component,
    target_class: Option<&ast::ClassDef>,
    enclosing: &TypeOverrideMap,
) -> InstantiateResult<(ast::ClassOverrideMap, bool)> {
    let mut overrides = IndexMap::default();
    let mut has_forwarding = false;
    let Some(target_class) = target_class else {
        return Ok((overrides, has_forwarding));
    };

    validate_component_source_modifier_metadata(tree, comp)?;
    for (index, mod_expr) in comp.source_modifications.iter().enumerate() {
        let is_redeclare = comp
            .source_modification_redeclare_flags
            .get(index)
            .copied()
            .unwrap_or(false);
        let Some(target_name) = component_source_modifier_target_name(mod_expr) else {
            continue;
        };

        let Some(nested_class) = find_nested_class_in_hierarchy(tree, target_class, &target_name)
        else {
            continue;
        };
        // `source_modifications` owns the keyword and source span; the
        // corresponding normalized modification owns resolved identities.
        let resolved_mod_expr = comp.modifications.get(&target_name).unwrap_or(mod_expr);
        if !is_redeclare {
            reject_unmarked_component_class_replacement(
                tree,
                &target_name,
                mod_expr,
                resolved_mod_expr,
            )?;
            continue;
        }
        if nested_class.def_id.is_none() {
            return Err(Box::new(InstantiateError::redeclare_error(
                &target_name,
                "resolved redeclare target has no DefId",
                location_to_span(
                    &nested_class.location,
                    &tree.source_map,
                    "resolved component class redeclare target",
                )?,
            )));
        }
        let Some((target_ref, rhs)) = [resolved_mod_expr, mod_expr]
            .into_iter()
            .filter_map(class_redeclare_target_ref)
            .find_map(|target| Some((target, resolve_cref_def_id(target)?)))
        else {
            return Err(Box::new(InstantiateError::redeclare_error(
                &target_name,
                "component redeclare value did not resolve to a class",
                mod_expr.span(),
            )));
        };
        // MLS §7.2, §7.3: select the right-hand declaration in the occurrence
        // that wrote the modifier, before checking or modifying the receiver.
        let def_id = enclosing.selected_redeclare_value(rhs);
        has_forwarding |= matches!(target_ref.parts.as_slice(), [part] if part.subs.is_none() && part.ident.text.as_ref() == target_name);
        validate_component_class_redeclare_target(
            tree,
            &target_name,
            nested_class,
            mod_expr,
            def_id,
            enclosing.class_modifier_values(rhs),
        )?;
        if let Some(replacement) = tree.get_class_by_def_id(def_id) {
            crate::inheritance::refuse_redeclared_short_class_reads(tree, replacement)?;
        }
        let modifier_args = resolve_class_override_modifier_targets(
            tree,
            def_id,
            class_redeclare_modifier_args(mod_expr),
        )?;
        // The same member may be declared by several inherited bases; each
        // declaration takes the redeclared class (MLS §7.1.2).
        for declaration in find_all_nested_classes_in_hierarchy(tree, target_class, &target_name) {
            let Some(declaration_def_id) = declaration.def_id else {
                continue;
            };
            overrides.insert(
                declaration_def_id,
                ast::ClassOverride::new(
                    target_name.clone(),
                    declaration_def_id,
                    def_id,
                    Some(target_ref.clone()),
                )
                .with_modifier_args(modifier_args.clone()),
            );
        }
    }

    Ok((overrides, has_forwarding))
}
