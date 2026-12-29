//! The modifier layers a class redeclaration hands on (MLS 3.7 §7.2–7.3).
//! Both package constants and function inputs must read each layer in the
//! occurrence that wrote it, even when the alias changes its name.

use rumoca_core::{DefId, InstanceId};
use rumoca_ir_ast as ast;

pub(super) struct ClassModifierLayer<'a> {
    pub(super) selection: &'a ast::ClassOverride,
    pub(super) body: &'a ast::ClassInstanceData,
    pub(super) declaration: Option<DefId>,
}

/// A package argument can reference a constant rebound in the writer's
/// instance. Resolve those bindings before folding the selected constants.
pub(super) fn needs_written_bindings(overlay: &ast::InstanceOverlay, ctx: &super::Context) -> bool {
    overlay
        .classes
        .values()
        .flat_map(|body| body.class_overrides.values())
        .chain(
            overlay
                .components
                .values()
                .flat_map(|c| c.class_overrides.values()),
        )
        .any(|selection| {
            ctx.package_def_ids.contains(&selection.target_def_id)
                && selection.modifier_args.iter().any(|arg| {
                    !matches!(arg, ast::Expression::Modification { value, .. }
                        if matches!(value.as_ref(), ast::Expression::Terminal { .. }))
                })
        })
}

/// Follow only the RHS declaration of the current selection. Each step goes
/// to its enclosing body. A selection made in an extends clause belongs to
/// that body itself and has no enclosing component modifier.
pub(super) fn forwarded_modifiers<'a>(
    overlay: &'a ast::InstanceOverlay,
    mut owner: Option<InstanceId>,
    mut selection: &'a ast::ClassOverride,
) -> impl Iterator<Item = ClassModifierLayer<'a>> {
    std::iter::from_fn(move || {
        let slot = selection.target_ref.as_ref()?.target_def_id()?;
        if slot == selection.target_def_id {
            return None;
        }
        let body = overlay.classes.get(&owner.take()?)?;
        let component = body
            .owner_component_id
            .and_then(|id| overlay.components.get(&id));
        if let Some(component) = component
            && let Some(parent) = component.class_overrides.get(&slot)
        {
            selection = parent;
            owner = component.owner_class_id;
            return Some(ClassModifierLayer {
                selection,
                body: overlay.classes.get(&owner?)?,
                declaration: component.declaration_scope(),
            });
        }
        let inherited = body.class_overrides.get(&slot)?;
        // A nested modifier can cross several bodies on its way to the
        // receiver. These carry the effective slot, but only the occurrence
        // that wrote an extends argument owns its expression (MLS §7.2).
        if inherited.modifier_args.is_empty() && inherited.target_def_id == selection.target_def_id
        {
            owner = component?.owner_class_id;
        }
        Some(ClassModifierLayer {
            selection: inherited,
            body,
            declaration: body.class_def_id,
        })
    })
    .take(overlay.classes.len())
    .filter(|layer| !layer.selection.modifier_args.is_empty())
}
