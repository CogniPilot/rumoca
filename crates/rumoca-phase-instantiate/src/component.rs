//! Materialize a component declaration and enter its body only after registration.
mod instance;
mod nested;

use crate::attributes::{
    ComponentAttrsAndBinding, TypeAttributeMerge, extract_component_attrs_and_binding,
    infer_local_attribute_source_scopes, merge_type_hierarchy_attributes,
    prepare_attribute_broadcasts, validate_final_type_attribute_overrides,
};
use crate::dims::{resolve_component_dimensions, resolve_type_alias_dimensions};
use crate::mod_env::RecordBindingProjection;
use crate::nested_scope::{NestedClassTypeSelection, resolve_component_nested_type_overrides};
use crate::{
    ComponentImports, DynamicExpressionTargetBatch, EvaluateMark, IndexMap, InstantiateContext,
    InstantiateError, InstantiateEvalCtx, InstantiateResult, OuterValues, Resolvers,
    SelectedComponentTypes, TypeInfo, TypeOverrideMap, ast, binding_scope_for_record_expansion,
    component_declaration_source_scope, expression_source_scope, handle_inner_outer,
    location_to_span, lookup_type_info, mod_env, resolve_dynamic_expression_targets,
    resolve_effective_components_for_eval,
};
use instance::build_instance_data;
use nested::{NestedInstantiationInput, instantiate_nested_class};

#[derive(Clone, Copy)]
pub(super) struct ComponentInstantiationScope<'a> {
    pub(super) owner_class_id: Option<rumoca_core::InstanceId>,
    pub(super) effective_components: &'a IndexMap<String, ast::Component>,
    pub(super) type_overrides: &'a TypeOverrideMap,
    pub(super) imports: ComponentImports<'a>,
    pub(super) outer_values: OuterValues<'a>,
}

struct PreparedComponent<'a> {
    data: ast::InstanceData,
    nested_class: Option<&'a ast::ClassDef>,
    nested_types: TypeOverrideMap,
    evaluate: EvaluateMark,
    record_scope: Option<ast::SourceScope>,
    binding_is_each: bool,
}

pub(super) fn instantiate_component(
    tree: &ast::ClassTree,
    comp: &ast::Component,
    ctx: &mut InstantiateContext,
    overlay: &mut ast::InstanceOverlay,
    scope: ComponentInstantiationScope<'_>,
) -> InstantiateResult<()> {
    let component_span = location_to_span(
        &comp.location,
        &tree.source_map,
        "resolved component identity",
    )?;
    let component_def_id = comp.def_id.ok_or_else(|| {
        Box::new(InstantiateError::missing_resolved_identity(
            comp.name.as_str(),
            component_span,
        ))
    })?;
    ctx.prove_current_path_identity(component_def_id);

    let PreparedComponent {
        data,
        nested_class,
        nested_types,
        evaluate,
        record_scope,
        binding_is_each,
    } = prepare_component(tree, comp, ctx, overlay, scope)?;
    if binding_is_each {
        overlay
            .each_modifier_bindings
            .insert(data.qualified_name.to_component_path());
    }
    ctx.register_known_integer_instance(&data);

    // MLS §10.7: an empty array has a declaration but no scalar body. Outer
    // references and primitives likewise need no child modification frame.
    let Some(nested_class) = nested_class else {
        overlay.add_component(data);
        return Ok(());
    };
    // Snapshot only what the child borrows across the mutable overlay update.
    let instance_id = data.instance_id;
    let class_overrides = data.class_overrides.clone();
    let effective_variability = data.variability.clone();
    let causality = data.causality.clone();
    let (flow, stream, is_final) = (data.flow, data.stream, data.is_final);
    let record_binding_from_modification = data.binding_from_modification;
    let value = data.binding.clone();
    let source = data.binding_source.clone();
    let record_binding = value
        .as_ref()
        .zip(data.binding_level)
        .map(|(value, level)| RecordBindingProjection {
            value,
            level,
            source: source.as_ref(),
            source_scope: record_scope,
            each: binding_is_each,
        });
    overlay.add_component(data);
    // The occurrence uses the selection from its enclosing class. The
    // nested override map can add lexical package exposures for its members.
    let selected_class_modifiers = scope
        .effective_components
        .get(&comp.name)
        .filter(|declaration| declaration.def_id == Some(component_def_id))
        .and_then(|declaration| declaration.type_def_id)
        .filter(|alias| scope.type_overrides.target_for_alias_def_id(*alias) == comp.type_def_id)
        .and_then(|alias| scope.type_overrides.class_modifier_values(alias));

    instantiate_nested_class(
        tree,
        ctx,
        overlay,
        NestedInstantiationInput {
            instance_id,
            comp,
            nested_class,
            is_final,
            evaluate,
            effective_variability: &effective_variability,
            causality: &causality,
            flow,
            stream,
            record_binding,
            record_binding_from_modification,
            effective_components: scope.effective_components,
            nested_types: NestedClassTypeSelection {
                enclosing: scope.type_overrides,
                overrides: &nested_types,
                redeclarations: &class_overrides,
                selected_class_modifiers,
            },
            modifier_imports: scope.imports.attributes,
        },
    )
}

fn prepare_component<'a>(
    tree: &'a ast::ClassTree,
    comp: &ast::Component,
    ctx: &mut InstantiateContext,
    overlay: &mut ast::InstanceOverlay,
    scope: ComponentInstantiationScope<'_>,
) -> InstantiateResult<PreparedComponent<'a>> {
    let type_name = comp.type_name.to_string();
    let instance_id = overlay.alloc_id();
    let qualified_name = ctx.current_path();
    handle_inner_outer(tree, comp, ctx, overlay, &qualified_name, &type_name)?;
    let type_info = validated_component_type_info(tree, comp, ctx, &qualified_name, &type_name)?;
    let declaration_source_scope = component_declaration_source_scope(ctx, comp);
    let (class_overrides, has_forwarding_class_redeclare, nested_type_overrides) =
        resolve_component_nested_type_overrides(
            tree,
            comp,
            type_info.class_def,
            ctx.mod_env(),
            scope.type_overrides,
            scope
                .owner_class_id
                .map(ast::BodyId)
                .zip(declaration_source_scope),
        )?;

    validate_final_type_attribute_overrides(
        tree,
        type_info.class_def,
        comp,
        ctx.mod_env(),
        &nested_type_overrides,
    )?;

    let mut binding =
        prepare_component_binding_info(tree, comp, ctx, scope, &type_info, &nested_type_overrides)?;
    let class_def = type_info.class_def;
    let (dims, dims_expr) = resolve_component_shape(tree, comp, ctx, overlay, class_def, &scope)?;
    prepare_attribute_broadcasts(&dims, &dims_expr, &mut binding.attrs);
    // MLS §7.2. An extends clause can replace the binding while the
    // declaration (including its dimensions) still belongs to the base.
    if !binding.binding_from_modification {
        binding.binding_source_scope = comp
            .binding
            .as_ref()
            .and_then(|expr| expression_source_scope(ctx, expr))
            .filter(|&scope| {
                Some(scope) != declaration_source_scope.map(ast::SourceScope::Lexical)
            });
    }
    let record_scope = binding_scope_for_record_expansion(
        ctx,
        &qualified_name,
        binding.binding_from_modification,
        binding.binding_source_scope,
    )?;
    let binding_is_each = binding.binding_is_each;
    let nested_class = class_def
        .filter(|_| !type_info.is_primitive && (!comp.outer || comp.inner) && !dims.contains(&0));
    let (data, evaluate) = build_instance_data(
        tree,
        ctx,
        comp,
        instance::ResolvedDeclaration {
            instance_id,
            owner_class_id: scope.owner_class_id,
            qualified_name,
            type_name,
            type_info,
            declaration_source_scope,
            class_overrides,
            has_forwarding_class_redeclare,
            dims,
            dims_expr,
            binding,
        },
    )?;
    Ok(PreparedComponent {
        data,
        nested_class,
        nested_types: nested_type_overrides,
        evaluate,
        record_scope,
        binding_is_each,
    })
}

fn validate_partial_component_instantiation(
    tree: &ast::ClassTree,
    comp: &ast::Component,
    class_def: Option<&ast::ClassDef>,
    qualified_name: &ast::QualifiedName,
    type_name: &str,
    allow_partial_instantiation: bool,
) -> InstantiateResult<()> {
    // MLS §5.4: an `outer` element may be of a partial class; it is not
    // instantiated (see `prepare_component`), and an
    // inner synthesized for it is refused when its class is partial.
    if allow_partial_instantiation || comp.outer && !comp.inner {
        return Ok(());
    }

    let instantiates_partial = class_def.is_some_and(|class| {
        !matches!(
            class.class_type,
            rumoca_core::ClassType::Package | rumoca_core::ClassType::Function
        ) && class.partial
    });
    if !instantiates_partial {
        return Ok(());
    }

    let span = location_to_span(&comp.location, &tree.source_map, "partial component")?;
    Err(Box::new(InstantiateError::partial_class_instantiation(
        qualified_name.to_flat_string(),
        type_name.to_string(),
        span,
    )))
}

fn validated_component_type_info<'a>(
    tree: &'a ast::ClassTree,
    comp: &ast::Component,
    ctx: &InstantiateContext,
    qualified_name: &ast::QualifiedName,
    type_name: &str,
) -> InstantiateResult<TypeInfo<'a>> {
    let type_info = lookup_type_info(tree, comp, type_name)?;
    validate_partial_component_instantiation(
        tree,
        comp,
        type_info.class_def,
        qualified_name,
        type_name,
        ctx.allow_partial_instantiation,
    )?;
    Ok(type_info)
}

fn resolve_component_shape(
    tree: &ast::ClassTree,
    comp: &ast::Component,
    ctx: &InstantiateContext,
    overlay: &ast::InstanceOverlay,
    class_def: Option<&ast::ClassDef>,
    scope: &ComponentInstantiationScope<'_>,
) -> InstantiateResult<(Vec<i64>, Vec<ast::Subscript>)> {
    let type_dims = resolve_type_alias_dimensions(
        tree,
        class_def,
        ctx.mod_env(),
        scope.effective_components,
        &ctx.scope_paths(),
    )?;
    let (mut dims, mut dims_expr) = resolve_component_dimensions(
        comp,
        &type_dims,
        ctx.mod_env(),
        scope.effective_components,
        tree,
        scope.imports.qualification,
        &ctx.scope_paths(),
    );
    // Like the declaration-side bindings and attributes: a member of a
    // replaceable class is only proved once its selection is known.
    let selected_component_types = SelectedComponentTypes::default();
    let mut batch =
        DynamicExpressionTargetBatch::new(tree, scope.type_overrides, &selected_component_types);
    batch.transform_subscripts(&mut dims_expr);
    let dims_expr = batch.finish(dims_expr)?;
    // MLS §10.7: the component loop already established this empty domain.
    // Preserve it even when symbolic extents are deferred for typecheck, and
    // retain dims_expr so that typecheck still verifies the final modifiers.
    if let Some(empty_dims) = overlay
        .array_parent_dims
        .get(&ctx.current_path().to_component_path())
        .filter(|dims| dims.contains(&0))
    {
        dims = empty_dims.clone();
        dims.extend_from_slice(&type_dims);
    }
    Ok((dims, dims_expr))
}

pub(super) fn prepare_component_binding_info(
    tree: &ast::ClassTree,
    comp: &ast::Component,
    ctx: &mut InstantiateContext,
    scope: ComponentInstantiationScope<'_>,
    type_info: &TypeInfo<'_>,
    selected_types: &TypeOverrideMap,
) -> InstantiateResult<ComponentAttrsAndBinding> {
    let effective_components = scope.effective_components;
    let type_overrides = scope.type_overrides;
    let imports = scope.imports.attributes;
    let is_discrete_type = type_info.is_discrete;
    let scope_paths = ctx.scope_paths();
    let eval_ctx = InstantiateEvalCtx {
        tree,
        mod_env: ctx.mod_env(),
        effective_components,
        resolvers: Resolvers::new(resolve_effective_components_for_eval, &scope_paths)
            .with_component_owner(scope.owner_class_id.map(ast::BodyId))
            .with_outer_values(scope.outer_values),
    };
    let ComponentAttrsAndBinding {
        mut attrs,
        mut binding,
        mut binding_source,
        binding_source_scope,
        binding_from_modification,
        binding_is_each,
    } = extract_component_attrs_and_binding(comp, type_info, &eval_ctx, imports)?;
    if type_info.is_primitive {
        let merge = TypeAttributeMerge {
            ctx,
            comp,
            class_def: type_info.class_def,
            eval_ctx: &eval_ctx,
            type_overrides: selected_types,
        };
        merge_type_hierarchy_attributes(&merge, &mut attrs)?;
    }
    // Sibling component occurrences of this class are still being materialized,
    // so only class-alias selections can be proved for declaration-side
    // expressions here. A member that stays unproven keeps its absent identity
    // and is reported at the Flat boundary rather than guessed.
    let selected_component_types = SelectedComponentTypes::default();
    for expression in [
        &mut binding,
        &mut binding_source,
        &mut attrs.start,
        &mut attrs.min,
        &mut attrs.max,
        &mut attrs.nominal,
    ] {
        if let Some(value) = expression.take() {
            *expression = Some(resolve_dynamic_expression_targets(
                tree,
                type_overrides,
                &selected_component_types,
                value,
            )?);
        }
    }
    infer_local_attribute_source_scopes(ctx, comp, &mut attrs);
    let start_from_declaration_binding =
        !binding_from_modification && binding.is_some() && attrs.start == binding;
    if !binding_from_modification
        && declaration_binding_allows_structural_resolution(comp, is_discrete_type)
        && let Some(declaration_binding) = binding.as_ref()
    {
        let resolved_binding = mod_env::resolve_declaration_binding_expr(
            declaration_binding,
            ctx.mod_env(),
            effective_components,
            tree,
            &ctx.scope_paths(),
        )?;
        if resolved_binding != *declaration_binding {
            binding_source.get_or_insert_with(|| declaration_binding.clone());
        }
        if start_from_declaration_binding {
            attrs.start = Some(resolved_binding.clone());
        }
        binding = Some(resolved_binding);
    }
    Ok(ComponentAttrsAndBinding {
        attrs,
        binding,
        binding_source,
        binding_source_scope,
        binding_from_modification,
        binding_is_each,
    })
}

fn declaration_binding_allows_structural_resolution(
    comp: &ast::Component,
    is_discrete_type: bool,
) -> bool {
    matches!(
        comp.variability,
        rumoca_core::Variability::Parameter(_) | rumoca_core::Variability::Constant(_)
    ) || comp.is_structural
        || is_discrete_type
}
