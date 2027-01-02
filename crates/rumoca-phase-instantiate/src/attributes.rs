use super::*;
use rumoca_eval_ast::eval_instantiate::{
    InstantiateEvalCtx, eval_boolean_attribute_values, eval_state_select_expr_with_source_scope,
    parse_state_select, try_eval_string_expr_with_source_scope,
};

pub(super) fn resolve_component_causality(
    comp: &ast::Component,
    class_def: Option<&ast::ClassDef>,
    inherited_causality: Option<&rumoca_core::Causality>,
) -> rumoca_core::Causality {
    // MLS §4.4.2.2: record fields inherit input/output from the enclosing component.
    // Connector aliases like `RealInput = input Real` also propagate causality.
    if !matches!(comp.causality, rumoca_core::Causality::Empty) {
        return comp.causality.clone();
    }

    inherited_causality.cloned().unwrap_or_else(|| {
        class_def
            .map(|c| c.causality.clone())
            .unwrap_or_else(|| comp.causality.clone())
    })
}

pub(super) fn resolve_effective_variability(
    comp: &ast::Component,
    inherited_variability: Option<&rumoca_core::Variability>,
) -> rumoca_core::Variability {
    // MLS §4.4.2.1: fields of parameter/constant records inherit variability.
    if matches!(comp.variability, rumoca_core::Variability::Empty) {
        inherited_variability
            .cloned()
            .unwrap_or_else(|| comp.variability.clone())
    } else {
        comp.variability.clone()
    }
}

pub(super) struct ComponentAttrsAndBinding {
    pub(super) attrs: ExtractedAttributes,
    pub(super) binding: Option<ast::Expression>,
    pub(super) binding_source: Option<ast::Expression>,
    pub(super) binding_source_scope: Option<ast::SourceScope>,
    pub(super) binding_from_modification: bool,
    pub(super) binding_is_each: bool,
}

pub(super) fn extract_component_attrs_and_binding(
    comp: &ast::Component,
    type_info: &TypeInfo<'_>,
    eval_ctx: &InstantiateEvalCtx<'_>,
    imports: &[(String, String)],
) -> InstantiateResult<ComponentAttrsAndBinding> {
    let mod_env = eval_ctx.mod_env;
    // MLS §4.8, §7.2. On a composite these are member modifications, e.g. fixed(n=3).
    let mut attrs = if type_info.is_primitive {
        extract_attributes(comp, mod_env, &comp.name, eval_ctx, imports)?
    } else {
        ExtractedAttributes::default()
    };
    if matches!(comp.causality, rumoca_core::Causality::Input(_)) && !attrs.start_is_explicit {
        attrs.start = None;
        attrs.start_source = StartSource::Unwritten;
    }
    let (binding, binding_from_modification, binding_source_scope) = extract_binding(comp, mod_env);
    let binding_path = ast::QualifiedName::from_ident(&comp.name);
    let binding_modification = binding_from_modification
        .then(|| mod_env.get(&binding_path))
        .flatten();
    let binding_source = binding_modification.and_then(|value| value.source.clone());
    let binding_is_each = binding_modification.is_some_and(|value| value.each);
    attrs.binding_modifier_level = binding_modification.map(|value| value.level);

    // MLS §4.4.4: declaration binding may provide a default start for
    // parameter/constant declarations when no explicit start is present.
    // MLS §7.2.4: outer *modification* bindings do not rewrite the declared
    // start attribute; they set the binding equation value.
    if should_promote_binding_to_start(comp, &attrs, binding_from_modification) && binding.is_some()
    {
        attrs.start = binding.clone();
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

pub(super) fn infer_local_attribute_source_scopes(
    ctx: &InstantiateContext,
    comp: &ast::Component,
    attrs: &mut ExtractedAttributes,
) {
    let declaration_scope = component_declaration_source_scope(ctx, comp);
    for (attr_name, value) in &comp.modifications {
        if !preserves_attribute_source_scope(attr_name) {
            continue;
        }
        if !attribute_needs_written_scope(ctx, value, declaration_scope) {
            continue;
        }
        if extracted_attribute_expr(attrs, attr_name).is_some_and(|expr| expr == value) {
            insert_attribute_source_scope(ctx, &mut attrs.source_scopes, attr_name, value);
        }
    }

    if attrs
        .start
        .as_ref()
        .is_some_and(|start| start == &comp.start)
        && attribute_needs_written_scope(ctx, &comp.start, declaration_scope)
    {
        insert_attribute_source_scope(ctx, &mut attrs.source_scopes, "start", &comp.start);
    }
}

fn attribute_needs_written_scope(
    ctx: &InstantiateContext,
    expr: &ast::Expression,
    declaration_scope: Option<rumoca_core::DefId>,
) -> bool {
    let Some(written_scope) = expression_source_scope(ctx, expr) else {
        return false;
    };
    Some(written_scope) != declaration_scope.map(ast::SourceScope::Lexical)
}

fn preserves_attribute_source_scope(attr_name: &str) -> bool {
    matches!(attr_name, "start" | "min" | "max" | "nominal")
}

fn extracted_attribute_expr<'a>(
    attrs: &'a ExtractedAttributes,
    attr_name: &str,
) -> Option<&'a ast::Expression> {
    match attr_name {
        "start" => attrs.start.as_ref(),
        "min" => attrs.min.as_ref(),
        "max" => attrs.max.as_ref(),
        "nominal" => attrs.nominal.as_ref(),
        _ => None,
    }
}

fn insert_attribute_source_scope(
    ctx: &InstantiateContext,
    source_scopes: &mut IndexMap<String, ast::SourceScope>,
    attr_name: &str,
    expr: &ast::Expression,
) {
    if source_scopes.contains_key(attr_name) {
        return;
    }
    if let Some(scope) = expression_source_scope(ctx, expr) {
        source_scopes.insert(attr_name.to_string(), scope);
    }
}

/// The classes of a declared type chain, innermost first (MLS §4.8.1).
///
/// A short class definition `type A = B(...)` and a long `type A extends B(...)`
/// both appear as an `extends` of the base, so the chain is the depth-first
/// order of those base classes. That order is also the precedence of their
/// modifications: a modification in a derived class overrides the one in its
/// base (MLS §7.2.3).
fn type_chain<'a>(
    tree: &'a ast::ClassTree,
    class_def: Option<&'a ast::ClassDef>,
    package: Option<DefId>,
) -> Vec<(&'a ast::ClassDef, Option<DefId>)> {
    let mut chain = Vec::new();
    let mut stack: Vec<_> = class_def
        .into_iter()
        .map(|class| (class, package))
        .collect();
    let mut visited = std::collections::HashSet::<DefId>::new();
    while let Some((class, package)) = stack.pop() {
        if let Some(def_id) = class.def_id
            && !visited.insert(def_id)
        {
            continue;
        }
        chain.push((class, package));
        for ext in class.extends.iter().rev() {
            let base_name = ext.base_name.to_string();
            if let Some(base_class) = ext
                .base_def_id
                .and_then(|def_id| tree.get_class_by_def_id(def_id))
                .or_else(|| find_class_in_tree(tree, &base_name))
            {
                let owner = selected_type_package(&ext.base_name, Some(base_class)).or(package);
                stack.push((base_class, owner));
            }
        }
    }
    chain
}

/// A single attribute modification `name = value` of a type chain element.
fn type_attribute_modification(expr: &ast::Expression) -> Option<(&str, &ast::Expression)> {
    match expr {
        ast::Expression::Modification { target, value, .. } if target.parts.len() == 1 => {
            Some((target.parts[0].ident.text.as_ref(), value))
        }
        ast::Expression::NamedArgument { name, value, .. } => Some((name.text.as_ref(), value)),
        _ => None,
    }
}

/// The component whose attributes the declared type chain completes.
pub(super) struct TypeAttributeMerge<'a, 'e> {
    pub(super) ctx: &'a InstantiateContext,
    pub(super) comp: &'a ast::Component,
    pub(super) class_def: Option<&'a ast::ClassDef>,
    pub(super) eval_ctx: &'a InstantiateEvalCtx<'e>,
    pub(super) type_overrides: &'a TypeOverrideMap,
}

/// Validation and value selection use the same outer-to-inner layers.
fn type_attribute_layers<'a>(
    class: &'a ast::ClassDef,
    overrides: &'a TypeOverrideMap,
) -> impl Iterator<Item = &'a [ast::ExtendModification]> {
    overrides
        .type_attribute_layers(class.def_id)
        .chain(class.extends.iter().map(|ext| ext.modifications.as_slice()))
}

/// Fill the attributes that neither an outer modification nor the component
/// declaration sets from the declared type chain (MLS §4.8.1, §4.9).
///
/// The component modifier wins, then the innermost type definition, then its
/// base types in order (MLS §7.2.3). Only components of a predefined type
/// carry these attributes, so the caller applies this to primitive components.
/// Each value is evaluated in the scope it was written in: the type
/// definition, not the component declaration.
pub(super) fn merge_type_hierarchy_attributes(
    merge: &TypeAttributeMerge<'_, '_>,
    attrs: &mut ExtractedAttributes,
) -> InstantiateResult<()> {
    let state_select_path = ast::QualifiedName::from_ident(&merge.comp.name).child("stateSelect");
    let mut state_select_set = merge.comp.modifications.contains_key("stateSelect")
        || merge.eval_ctx.mod_env.get(&state_select_path).is_some();
    let declaration_scope = component_declaration_source_scope(merge.ctx, merge.comp);
    let package = selected_type_package(&merge.comp.type_name, merge.class_def);
    let chain = type_chain(merge.eval_ctx.tree, merge.class_def, package);
    // A value's rank is the dimension count of the class that wrote it: its
    // own subscripts plus those of its bases.
    let modifications = chain
        .iter()
        .enumerate()
        .flat_map(|(index, (class, owner))| {
            let value_rank = chain[index..]
                .iter()
                .map(|(class, _)| class.array_subscripts.len())
                .sum::<usize>();
            type_attribute_layers(class, merge.type_overrides)
                .flatten()
                .filter(|modification| !modification.redeclare)
                .map(move |modification| (value_rank, *owner, modification))
        });
    // A type inherited through A.L keeps the modifications of A, even
    // when a sibling B.L resolves to the very same L declaration.
    let empty = ast::ModificationEnvironment::new();
    for (value_rank, package, modification) in modifications {
        let Some((name, value)) = type_attribute_modification(&modification.expr) else {
            continue;
        };
        let written_scope = expression_source_scope(merge.ctx, value);
        if name == "stateSelect" {
            if !state_select_set {
                attrs.state_select =
                    parse_required_state_select(value, merge.eval_ctx, &[], written_scope)?;
                state_select_set = true;
            }
            continue;
        }
        let value = TypeAttributeValue {
            name,
            value,
            written_scope,
            declaration_scope,
        };
        let owner = if matches!(name, "unit" | "displayUnit" | "quantity")
            && !matches!(value.value, ast::Expression::Terminal { .. })
        {
            package.and_then(|id| type_package_members(merge, id))
        } else {
            None
        };
        let scoped = owner.as_ref().map(|members| InstantiateEvalCtx {
            effective_components: members,
            mod_env: &empty,
            ..*merge.eval_ctx
        });
        if merge_type_attribute(scoped.as_ref().unwrap_or(merge.eval_ctx), attrs, &value)? {
            let rank = if modification.each { 0 } else { value_rank };
            attrs.ranks.insert(name.to_string(), rank);
        }
    }
    Ok(())
}

fn selected_type_package(name: &ast::Name, class: Option<&ast::ClassDef>) -> Option<DefId> {
    let [.., owner, member] = name.resolved_path.as_slice() else {
        return None;
    };
    (Some(*member) == class?.def_id).then_some(*owner)
}

fn type_package_members(
    merge: &TypeAttributeMerge<'_, '_>,
    owner: DefId,
) -> Option<rumoca_eval_ast::eval_instantiate::ClassComponents> {
    let tree = merge.eval_ctx.tree;
    let package = tree.get_class_by_def_id(owner)?;
    if package.class_type != rumoca_core::ClassType::Package {
        return None;
    }
    Some(merge.eval_ctx.resolvers.class_components(tree, package))
}

struct TypeAttributeValue<'a> {
    name: &'a str,
    value: &'a ast::Expression,
    written_scope: Option<ast::SourceScope>,
    declaration_scope: Option<rumoca_core::DefId>,
}

/// Set one attribute from the type chain unless it is already set; returns
/// whether it was set.
fn merge_type_attribute(
    eval_ctx: &InstantiateEvalCtx<'_>,
    attrs: &mut ExtractedAttributes,
    attr: &TypeAttributeValue<'_>,
) -> InstantiateResult<bool> {
    let slot = match attr.name {
        "start" => &mut attrs.start,
        "min" => &mut attrs.min,
        "max" => &mut attrs.max,
        "nominal" => &mut attrs.nominal,
        "quantity" if attrs.quantity.is_none() => {
            attrs.quantity = Some(parse_required_text(
                attr.value,
                attr.name,
                eval_ctx,
                &[],
                attr.written_scope,
            )?);
            return Ok(false);
        }
        "unit" if attrs.unit.is_none() => {
            attrs.unit = Some(parse_required_text(
                attr.value,
                attr.name,
                eval_ctx,
                &[],
                attr.written_scope,
            )?);
            return Ok(false);
        }
        "displayUnit" if attrs.display_unit.is_none() => {
            attrs.display_unit = Some(parse_required_text(
                attr.value,
                attr.name,
                eval_ctx,
                &[],
                attr.written_scope,
            )?);
            return Ok(false);
        }
        "fixed" if attrs.fixed.is_none() => {
            attrs.fixed = Some(parse_required_fixed(
                attr.value,
                eval_ctx,
                &[],
                attr.written_scope,
            )?);
            return Ok(true);
        }
        _ => return Ok(false),
    };
    if slot.is_some() {
        return Ok(false);
    }
    *slot = Some(attr.value.clone());
    if attr.name == "start" {
        attrs.start_is_explicit = true;
        attrs.start_source = StartSource::Type;
    }
    if let Some(scope) = attr.written_scope
        && Some(scope) != attr.declaration_scope.map(ast::SourceScope::Lexical)
        && !attrs.source_scopes.contains_key(attr.name)
    {
        attrs.source_scopes.insert(attr.name.to_string(), scope);
    }
    Ok(true)
}

/// Keep only broadcasts. Flat lowers expression attributes to `fill`.
/// `fixed` is already a Boolean vector, with length one for a shared value.
pub(super) fn prepare_attribute_broadcasts(
    dims: &[i64],
    dims_expr: &[ast::Subscript],
    attrs: &mut ExtractedAttributes,
) {
    // Symbolic dimensions are resolved by instanced type checking. An empty
    // dims vector here can still mean an array, e.g. Q[n].
    if dims_expr.is_empty() {
        attrs.ranks.retain(|_, rank| *rank < dims.len());
    }
    if let Some(rank) = attrs.ranks.shift_remove("fixed")
        && rank > 0
        && rank < dims.len()
        && let Some(fixed) = attrs.fixed.as_mut()
        && let Some(count) = dims[..dims.len() - rank]
            .iter()
            .try_fold(1usize, |n, &dim| n.checked_mul(usize::try_from(dim).ok()?))
    {
        *fixed = fixed.repeat(count);
    }
}

pub(super) fn validate_final_type_attribute_overrides(
    tree: &ast::ClassTree,
    class_def: Option<&ast::ClassDef>,
    comp: &ast::Component,
    mod_env: &ast::ModificationEnvironment,
    type_overrides: &TypeOverrideMap,
) -> InstantiateResult<()> {
    let final_attrs = final_type_attribute_names(tree, class_def, type_overrides)?;
    for attr_name in comp.final_attributes.iter().chain(final_attrs.iter()) {
        let attr_path = ast::QualifiedName::from_ident(&comp.name).child(attr_name);
        if let Some(mod_value) = mod_env.get(&attr_path) {
            let span = required_modifier_value_span(mod_value, "final type attribute override")?;
            // The modifier that made the attribute final, carried here a
            // second time (a short class's `p(final a = 1)` adopted onto its
            // declaration, §4.6), restates it rather than overriding it: no
            // modifier written elsewhere can share its source text.
            if comp
                .modifications
                .get(attr_name)
                .is_some_and(|own| own.span() == span)
            {
                continue;
            }
            return Err(Box::new(InstantiateError::redeclare_final(
                format!("{}.{}", comp.name, attr_name),
                span,
            )));
        }
    }
    // MLS §7.2.6: the declaration's own modifier is a modification too, so it
    // cannot override an attribute the declared type made final.
    for attr_name in &final_attrs {
        if let Some(value) = comp.modifications.get(attr_name)
            && !crate::inheritance::written_in_short_class(tree, class_def, value)
        {
            return Err(final_override_error(
                format!("{}.{}", comp.name, attr_name),
                value,
            ));
        }
    }
    Ok(())
}

pub(crate) fn final_override_error(name: String, value: &ast::Expression) -> Box<InstantiateError> {
    let span = value.span();
    if span.is_dummy() {
        return Box::new(InstantiateError::missing_source_context(
            "final type attribute override is missing source provenance",
        ));
    }
    Box::new(InstantiateError::redeclare_final(name, span))
}

fn required_modifier_value_span(
    mod_value: &ast::ModificationValue,
    context: &'static str,
) -> InstantiateResult<rumoca_core::Span> {
    let expr = mod_value.source.as_ref().unwrap_or(&mod_value.value);
    let span = expr.span();
    if span.is_dummy() {
        return Err(Box::new(InstantiateError::missing_source_context(format!(
            "{context} is missing source provenance"
        ))));
    }
    Ok(span)
}

/// Names the declared type chain makes final, rejecting a derived type that
/// modifies an element a base type made final (MLS §7.2.6).
fn final_type_attribute_names(
    tree: &ast::ClassTree,
    class_def: Option<&ast::ClassDef>,
    type_overrides: &TypeOverrideMap,
) -> InstantiateResult<indexmap::IndexSet<String>> {
    let mut final_attrs = indexmap::IndexSet::new();
    // Modifications written by the classes already walked. While every class
    // walked has a single base, they all derive from the classes still to come;
    // past a class with several bases the walk order no longer implies that.
    let mut derived_modifications = IndexMap::<String, &ast::Expression>::default();
    let mut single_base_chain = true;
    for (class, _) in type_chain(tree, class_def, None) {
        for modification in type_attribute_layers(class, type_overrides).flatten() {
            let Some(name) = type_attribute_modification_name(&modification.expr) else {
                continue;
            };
            if modification.final_
                && single_base_chain
                && let Some(expr) = derived_modifications.get(&name)
            {
                return Err(final_override_error(name, expr));
            }
            if modification.final_ {
                final_attrs.insert(name.clone());
            }
            derived_modifications
                .entry(name)
                .or_insert(&modification.expr);
        }
        single_base_chain &= class.extends.len() <= 1;
    }
    Ok(final_attrs)
}

fn type_attribute_modification_name(expr: &ast::Expression) -> Option<String> {
    match expr {
        ast::Expression::Modification { target, .. }
        | ast::Expression::ClassModification { target, .. } => {
            target.parts.first().map(|part| part.ident.text.to_string())
        }
        ast::Expression::NamedArgument { name, .. } => Some(name.text.to_string()),
        _ => None,
    }
}

fn should_promote_binding_to_start(
    comp: &ast::Component,
    attrs: &ExtractedAttributes,
    binding_from_modification: bool,
) -> bool {
    matches!(
        comp.variability,
        rumoca_core::Variability::Parameter(_) | rumoca_core::Variability::Constant(_)
    ) && !attrs.start_is_explicit
        && !binding_from_modification
}

/// Extract attributes from a component's modifications.
///
/// MLS §4.9: Attributes like start, fixed, min, max, nominal, quantity, unit,
/// displayUnit, stateSelect can be specified via modifications.
///
/// MLS §7.2: The modification environment is checked for overriding
/// modifications from outer scopes. Outer modifications override inner ones per
/// MLS §7.2.4.
pub(super) fn extract_attributes(
    comp: &ast::Component,
    mod_env: &ast::ModificationEnvironment,
    comp_name: &str,
    eval_ctx: &InstantiateEvalCtx<'_>,
    imports: &[(String, String)],
) -> InstantiateResult<ExtractedAttributes> {
    let mut source_scopes = IndexMap::default();
    let start_path = ast::QualifiedName::from_ident(comp_name).child("start");
    let start_modification = mod_env.get(&start_path);
    let mut ranks = IndexMap::default();
    // Pick the value and its rank together. An outer modifier overrides
    // both the declaration expression and its `each` (MLS §7.2.3).
    let mut attribute = |name: &str| {
        let path = ast::QualifiedName::from_ident(comp_name).child(name);
        let (expr, each) = if let Some(value) = mod_env.get(&path) {
            if let Some(scope) = &value.source_scope {
                source_scopes.insert(name.to_string(), *scope);
            }
            // Dotted modifiers may also carry a pre-evaluated structural
            // value. Preserve their parameter dependencies like Q(each ...).
            let each = value.applies_each_at(&path);
            let expr = if each { value.source.as_ref() } else { None };
            (expr.unwrap_or(&value.value), each)
        } else {
            (
                comp.modifications.get(name)?,
                comp.each_modifications.contains(name),
            )
        };
        if each {
            ranks.insert(name.to_string(), 0);
        }
        Some(expr.clone())
    };
    let start = attribute("start");
    let start_source = match start_modification {
        Some(value) => StartSource::Modifier(value.level),
        None if start.is_some() => StartSource::Declaration,
        None => StartSource::Unwritten,
    };
    let state_select_path = ast::QualifiedName::from_ident(comp_name).child("stateSelect");
    let outer_state_select = mod_env.get(&state_select_path);
    let outer_state_select = match outer_state_select {
        Some(value) => Some(parse_required_state_select(
            &value.value,
            eval_ctx,
            imports,
            value.written_scope(),
        )?),
        None => None,
    };
    let has_outer_state_select = outer_state_select.is_some();
    let mut attrs = ExtractedAttributes {
        start_is_explicit: start.is_some(),
        start_source,
        binding_modifier_level: None,
        start,
        fixed: extract_fixed_attribute(comp, comp_name, eval_ctx, imports)?,
        min: attribute("min"),
        max: attribute("max"),
        nominal: attribute("nominal"),
        ranks,
        source_scopes,
        quantity: outer_text_attribute(mod_env, comp_name, "quantity", eval_ctx, imports)?,
        unit: outer_text_attribute(mod_env, comp_name, "unit", eval_ctx, imports)?,
        display_unit: outer_text_attribute(mod_env, comp_name, "displayUnit", eval_ctx, imports)?,
        state_select: outer_state_select.unwrap_or_default(),
    };

    for (name, value) in &comp.modifications {
        match name.as_str() {
            "quantity" if attrs.quantity.is_none() => {
                attrs.quantity = Some(parse_required_text(
                    value, "quantity", eval_ctx, imports, None,
                )?)
            }
            "unit" if attrs.unit.is_none() => {
                attrs.unit = Some(parse_required_text(value, "unit", eval_ctx, imports, None)?)
            }
            "displayUnit" if attrs.display_unit.is_none() => {
                attrs.display_unit = Some(parse_required_text(
                    value,
                    "displayUnit",
                    eval_ctx,
                    imports,
                    None,
                )?)
            }
            "stateSelect" if !has_outer_state_select => {
                attrs.state_select = parse_required_state_select(value, eval_ctx, imports, None)?
            }
            _ => {}
        }
    }

    if attrs.start.is_none() && !matches!(comp.start, ast::Expression::Empty { .. }) {
        attrs.start = Some(comp.start.clone());
        if comp.start_has_each {
            attrs.ranks.insert("start".to_string(), 0);
        }
        attrs.start_is_explicit = comp.start_is_modification;
        if comp.start_is_modification {
            attrs.start_source = StartSource::Declaration;
        }
    }

    Ok(attrs)
}

fn extract_fixed_attribute(
    comp: &ast::Component,
    comp_name: &str,
    eval_ctx: &InstantiateEvalCtx<'_>,
    imports: &[(String, String)],
) -> InstantiateResult<Option<Vec<bool>>> {
    let path = ast::QualifiedName::from_ident(comp_name).child("fixed");
    match eval_ctx.mod_env.get(&path) {
        Some(value) => {
            parse_required_fixed(&value.value, eval_ctx, imports, value.written_scope()).map(Some)
        }
        None => comp
            .modifications
            .get("fixed")
            .map(|value| parse_required_fixed(value, eval_ctx, imports, None))
            .transpose(),
    }
}

fn outer_text_attribute(
    mod_env: &ast::ModificationEnvironment,
    comp_name: &str,
    name: &str,
    eval_ctx: &InstantiateEvalCtx<'_>,
    imports: &[(String, String)],
) -> InstantiateResult<Option<String>> {
    let path = ast::QualifiedName::from_ident(comp_name).child(name);
    mod_env
        .get(&path)
        .map(|value| {
            parse_required_text(&value.value, name, eval_ctx, imports, value.written_scope())
        })
        .transpose()
}

fn parse_required_text(
    value: &ast::Expression,
    name: &str,
    eval_ctx: &InstantiateEvalCtx<'_>,
    imports: &[(String, String)],
    source_scope: Option<ast::SourceScope>,
) -> InstantiateResult<String> {
    let source_scope = crate::scope_paths::written_path(&eval_ctx.resolvers, source_scope)?;
    try_eval_string_expr_with_source_scope(eval_ctx, value, source_scope.as_ref())
        .or_else(|| {
            let qualified = crate::dims::qualify_shape_expr_imports(eval_ctx.tree, value, imports);
            try_eval_string_expr_with_source_scope(eval_ctx, &qualified, source_scope.as_ref())
        })
        .ok_or_else(|| {
            Box::new(InstantiateError::InvalidTypeAttribute {
                attribute: name.to_string(),
                value: value.to_string(),
                span: value.span(),
            })
        })
}

fn parse_required_fixed(
    value: &ast::Expression,
    eval_ctx: &InstantiateEvalCtx<'_>,
    imports: &[(String, String)],
    source_scope: Option<ast::SourceScope>,
) -> InstantiateResult<Vec<bool>> {
    let source_scope = crate::scope_paths::written_path(&eval_ctx.resolvers, source_scope)?;
    let source_scope = source_scope.as_ref();
    eval_boolean_attribute_values(eval_ctx, value, source_scope)
        .or_else(|| {
            let qualified = crate::dims::qualify_shape_expr_imports(eval_ctx.tree, value, imports);
            eval_boolean_attribute_values(eval_ctx, &qualified, source_scope)
        })
        .ok_or_else(|| {
            Box::new(InstantiateError::UnsupportedFixedAttribute {
                value: value.to_string(),
                span: value.span(),
            })
        })
}

fn parse_required_state_select(
    value: &ast::Expression,
    eval_ctx: &InstantiateEvalCtx<'_>,
    imports: &[(String, String)],
    source_scope: Option<ast::SourceScope>,
) -> InstantiateResult<rumoca_core::StateSelect> {
    let source_scope = crate::scope_paths::written_path(&eval_ctx.resolvers, source_scope)?;
    let source_scope = source_scope.as_ref();
    parse_state_select(eval_ctx.tree, value)
        .or_else(|| eval_state_select_expr_with_source_scope(eval_ctx, value, source_scope))
        .or_else(|| {
            // Enclosing-scope constants (MLS §5.3.2) appear unqualified in
            // declaration-side attributes; qualify them through the package
            // constant aliases and retry before failing.
            let qualified = crate::dims::qualify_shape_expr_imports(eval_ctx.tree, value, imports);
            eval_state_select_expr_with_source_scope(eval_ctx, &qualified, source_scope)
        })
        .ok_or_else(|| {
            Box::new(InstantiateError::InvalidTypeAttribute {
                attribute: "stateSelect".to_string(),
                value: value.to_string(),
                span: value.span(),
            })
        })
}
