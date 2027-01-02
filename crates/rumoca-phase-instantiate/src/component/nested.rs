//! Enter the nested class with the selected modifiers and restore its parent scope.
use crate::mod_env::{
    PopulateModEnvInput, RecordBindingProjection, populate_modification_environment,
    propagate_record_binding_to_fields,
};
use crate::nested_scope::{
    NestedClassTypeSelection, collect_shifted_parent_mod_keys, collect_targeted_mod_keys,
    prepare_nested_class_modifiers, retained_field_modifiers, shift_modifications_down,
};
use crate::{
    DefId, EvaluateMark, IndexMap, InstantiateContext, InstantiateResult, ScopeFrameInput,
    TypeOverrideMap, ast, component_redeclarations, inheritance, instantiate_class,
};

/// Handle nested class instantiation: set up modification environment,
/// push inheritance flags, instantiate the class, and clean up.
pub(super) struct NestedInstantiationInput<'a> {
    pub(super) instance_id: rumoca_core::InstanceId,
    pub(super) nested_class: &'a ast::ClassDef,
    pub(super) comp: &'a ast::Component,
    pub(super) is_final: bool,
    pub(super) evaluate: EvaluateMark,
    pub(super) effective_variability: &'a rumoca_core::Variability,
    pub(super) causality: &'a rumoca_core::Causality,
    pub(super) flow: bool,
    pub(super) stream: bool,
    pub(super) record_binding: Option<RecordBindingProjection<'a>>,
    /// The record binding is an enclosing modifier, not the declaration's own.
    pub(super) record_binding_from_modification: bool,
    pub(super) effective_components: &'a IndexMap<String, ast::Component>,
    pub(super) nested_types: NestedClassTypeSelection<'a>,
    /// Import aliases of the class that wrote these modifications (MLS §13.2).
    pub(super) modifier_imports: &'a [(String, String)],
}

pub(super) fn instantiate_nested_class(
    tree: &ast::ClassTree,
    ctx: &mut InstantiateContext,
    overlay: &mut ast::InstanceOverlay,
    input: NestedInstantiationInput<'_>,
) -> InstantiateResult<()> {
    let NestedInstantiationInput {
        instance_id,
        nested_class,
        comp,
        is_final,
        evaluate,
        effective_variability,
        causality,
        flow,
        stream,
        record_binding,
        record_binding_from_modification,
        effective_components,
        nested_types,
        modifier_imports,
    } = input;

    // Snapshot mod_env before modifications so we can restore it after.
    // MLS §7.2: Modifications added for this nested component (via shift_modifications_down,
    // populate_modification_environment, and propagate_record_binding_to_fields) are scoped
    // to this component's instantiation. Parent-scope entries with names that coincidentally
    // match nested class component names must NOT leak through (e.g., parent has parameter `T`
    // and nested HeatPort connector also has field `T`).
    let component_redeclarations =
        component_redeclarations::ComponentRedeclarations::from_component(
            tree,
            comp,
            nested_class,
            effective_components,
            ctx,
            modifier_imports,
        )?;
    let mod_env_snapshot = ctx.mod_env().active.clone();
    let shifted_parent_keys = collect_shifted_parent_mod_keys(comp, &mod_env_snapshot);
    let targeted_keys =
        collect_targeted_mod_keys(comp, &mod_env_snapshot, nested_types.redeclarations);

    shift_modifications_down(ctx, &comp.name);

    let selected_class_modifiers = populate_modification_environment(
        ctx,
        tree,
        PopulateModEnvInput {
            comp,
            effective_components,
            target_class: Some(nested_class),
            class_overrides: nested_types.redeclarations,
            parent_snapshot: &mod_env_snapshot,
            shifted_parent_keys: &shifted_parent_keys,
            modifier_imports,
        },
    )?;

    let record_projected_keys = if let Some(binding) = record_binding {
        let retained = retained_field_modifiers(
            record_binding_from_modification,
            &shifted_parent_keys,
            &targeted_keys,
        );
        propagate_record_binding_to_fields(tree, ctx, binding, nested_class, retained)?
    } else {
        IndexMap::default()
    };

    let final_modifier_paths = nested_types.final_paths(ctx.final_modifier_paths(), &comp.name);
    let type_overrides = prepare_nested_class_modifiers(
        ctx,
        comp,
        nested_types,
        &mod_env_snapshot,
        &targeted_keys,
        &record_projected_keys,
        (tree, nested_class, selected_class_modifiers),
    )?;

    let eq_size = inheritance::equality_constraint_output_size(nested_class);

    ctx.push_scope_frame(ScopeFrameInput {
        variability: effective_variability,
        evaluate,
        is_final,
        final_modifier_paths,
        causality,
        flow,
        stream,
        expandable: nested_class.expandable,
        overconstrained_eq_size: eq_size,
        protected: comp.is_protected,
    });

    let active_package_alias = active_package_constant_alias(comp, &type_overrides);
    if let Some(alias) = active_package_alias.as_ref() {
        ctx.active_package_constant_aliases.push(alias.clone());
    }
    ctx.active_type_overrides.push(type_overrides);
    let parent_redeclarations =
        std::mem::replace(&mut ctx.component_redeclarations, component_redeclarations);
    let parent_unapplied = ctx.has_unapplied_redeclare;
    ctx.has_unapplied_redeclare |= component_redeclarations::has_unapplied_redeclare(comp);
    let result = instantiate_class(tree, nested_class, Some(instance_id), None, ctx, overlay);
    ctx.has_unapplied_redeclare = parent_unapplied;
    ctx.component_redeclarations = parent_redeclarations;
    ctx.active_type_overrides.pop();
    if active_package_alias.is_some() {
        ctx.active_package_constant_aliases.pop();
    }
    ctx.pop_scope_frame();

    // Restore mod_env to pre-modification state, preserving outer scope modifications
    ctx.mod_env_mut().active = mod_env_snapshot;
    result?;

    Ok(())
}

fn active_package_constant_alias(
    comp: &ast::Component,
    type_overrides: &TypeOverrideMap,
) -> Option<(String, DefId)> {
    let alias = comp.type_name.name.first()?.text.as_ref();
    let target_def_id = type_overrides.target_for_alias_name(alias)?;
    Some((alias.to_string(), target_def_id))
}
