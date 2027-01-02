//! Construct the overlay entry from its resolved declaration and binding.
use crate::attributes::{
    ComponentAttrsAndBinding, resolve_component_causality, resolve_effective_variability,
};
use crate::component_loop::{component_flow_stream, component_type_id};
use crate::written_levels::{WrittenValues, written_levels};
use crate::{
    DefId, EvaluateMark, InstantiateContext, InstantiateError, InstantiateResult, TypeInfo, ast,
    component_redeclarations, description_tokens_to_string, evaluate_annotation, location_to_span,
    type_lookup,
};

pub(super) struct ResolvedDeclaration<'a> {
    pub(super) instance_id: rumoca_core::InstanceId,
    pub(super) owner_class_id: Option<rumoca_core::InstanceId>,
    pub(super) qualified_name: ast::QualifiedName,
    pub(super) dims: Vec<i64>,
    pub(super) dims_expr: Vec<ast::Subscript>,
    pub(super) type_name: String,
    pub(super) type_info: TypeInfo<'a>,
    pub(super) declaration_source_scope: Option<DefId>,
    pub(super) class_overrides: ast::ClassOverrideMap,
    pub(super) has_forwarding_class_redeclare: bool,
    pub(super) binding: ComponentAttrsAndBinding,
}

fn component_reference(
    ctx: &InstantiateContext,
    comp: &ast::Component,
    tree: &ast::ClassTree,
    qualified_name: &ast::QualifiedName,
) -> InstantiateResult<rumoca_core::ComponentReference> {
    let component_span = location_to_span(
        &comp.location,
        &tree.source_map,
        "instance component reference",
    )?;
    ctx.current_component_reference(require_component_ref_provenance(
        component_span,
        "instance component reference",
    )?)
    .map_err(|_| {
        Box::new(InstantiateError::missing_resolved_identity(
            qualified_name.to_flat_string(),
            component_span,
        ))
    })
}

fn evaluation_policy(ctx: &InstantiateContext, comp: &ast::Component) -> (bool, EvaluateMark) {
    let is_final = comp.is_final
        || ctx.inherited_final()
        || ctx.has_final_modifier(&comp.name)
        || ctx
            .mod_env()
            .get(&ast::QualifiedName::from_ident(&comp.name))
            .is_some_and(|modifier| modifier.final_);
    let evaluate = EvaluateMark::resolve(
        evaluate_annotation(comp),
        is_final,
        ctx.inherited_evaluate(),
    );
    (is_final, evaluate)
}

pub(super) fn build_instance_data(
    tree: &ast::ClassTree,
    ctx: &InstantiateContext,
    comp: &ast::Component,
    args: ResolvedDeclaration<'_>,
) -> InstantiateResult<(ast::InstanceData, EvaluateMark)> {
    let ComponentAttrsAndBinding {
        attrs,
        binding,
        binding_source,
        binding_source_scope,
        binding_from_modification,
        ..
    } = args.binding;
    let TypeInfo {
        class_def,
        is_primitive,
        is_discrete: is_discrete_type,
    } = args.type_info;
    let (flow, stream) = component_flow_stream(comp, ctx);
    let type_id = component_type_id(tree, &args.type_name, class_def, is_primitive);
    let causality = resolve_component_causality(comp, class_def, ctx.inherited_causality());
    let (is_final, evaluate) = evaluation_policy(ctx, comp);
    let effective_variability = resolve_effective_variability(comp, ctx.inherited_variability());
    let type_reference_root_def_id = (comp.type_name.name.len() > 1)
        .then_some(comp.type_name.def_id)
        .flatten()
        .filter(|root_def_id| Some(*root_def_id) != comp.type_def_id);

    let type_package_origin = if type_reference_root_def_id.is_none() && class_def.is_some() {
        type_lookup::type_package_origin(tree, comp, args.declaration_source_scope)
    } else {
        None
    };
    let component_ref = component_reference(ctx, comp, tree, &args.qualified_name)?;
    let (start_origin, binding_level) = written_levels(
        &args.qualified_name,
        WrittenValues::of(&attrs, binding.as_ref()),
    );
    let instance_data = ast::InstanceData {
        instance_id: args.instance_id,
        owner_class_id: args.owner_class_id,
        component_ref: Some(component_ref),
        qualified_name: args.qualified_name,
        source_location: comp.location.clone(),
        dims: args.dims,
        dims_expr: args.dims_expr,
        type_id,
        type_name: args.type_name,
        // Keep partial first-segment anchors (e.g. `Medium` in
        // `Medium.AbsolutePressure`) so instanced typecheck can resolve dotted
        // type names using lexical package anchors.
        type_def_id: comp.type_def_id.or(comp.type_name.def_id),
        type_reference_root_def_id,
        type_package_origin,
        declaration_source_scope: args.declaration_source_scope,
        class_overrides: args.class_overrides,
        has_forwarding_class_redeclare: args.has_forwarding_class_redeclare,
        has_unapplied_redeclare: ctx.has_unapplied_redeclare
            || component_redeclarations::has_unapplied_redeclare(comp),
        // Type prefixes (MLS §4.4.2, SPEC_0022 §3.19-3.20)
        variability: effective_variability,
        causality,
        flow,
        stream,
        // Attributes
        start_origin,
        start: attrs.start,
        fixed: attrs.fixed,
        min: attrs.min,
        max: attrs.max,
        nominal: attrs.nominal,
        attribute_ranks: attrs.ranks,
        quantity: attrs.quantity,
        unit: attrs.unit,
        display_unit: attrs.display_unit,
        description: description_tokens_to_string(&comp.description),
        state_select: attrs.state_select,
        binding_level,
        binding,
        binding_source,
        binding_source_scope,
        attribute_source_scopes: attrs.source_scopes,
        binding_from_modification,
        is_primitive,
        is_discrete_type,
        from_expandable_connector: ctx.is_in_expandable_connector(),
        evaluate: evaluate.evaluates(),
        evaluate_refused: evaluate.refused(),
        is_final,
        is_overconstrained: ctx.is_in_overconstrained(),
        is_protected: comp.is_protected || ctx.is_in_protected(),
        is_connector_type: class_def
            .map(|c| matches!(c.class_type, rumoca_core::ClassType::Connector))
            .unwrap_or(false),
        is_expandable_connector_type: class_def.is_some_and(|class| class.expandable),
        oc_record_path: if ctx.is_in_overconstrained() {
            ctx.overconstrained_record_path()
        } else {
            None
        },
        oc_eq_constraint_size: ctx.overconstrained_eq_size(),
    };

    Ok((instance_data, evaluate))
}

fn require_component_ref_provenance(
    span: rumoca_core::Span,
    context: &'static str,
) -> InstantiateResult<rumoca_core::ProvenanceSpan> {
    span.require_provenance(context).map_err(|err| {
        Box::new(InstantiateError::missing_source_context(err.to_string())) as Box<InstantiateError>
    })
}
