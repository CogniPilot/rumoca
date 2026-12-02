use super::*;
use crate::record_constant_arrays::try_extract_record_array_constructor_constant;
use crate::source_spans::required_location_span;
use rumoca_eval_flat::constant::DeclaredScalar;

mod assertion_levels;
mod component_binding_values;
mod context;
mod function_resolution;
mod structural_asserts;

pub(crate) use assertion_levels::{predefined_assertion_levels, settle_assertion_levels};
pub(crate) use component_binding_values::collect_component_binding_values;
pub(crate) use context::{ConstantOccurrenceId, Context, RecordConstructorInput};
pub(crate) use function_resolution::resolve_function_name;
pub(crate) use structural_asserts::fold_structural_initial_asserts;

const NAMED_CONSTRUCTOR_ARG_PREFIX: &str = "__rumoca_named_arg__.";

fn required_owner_span(
    span: rumoca_core::Span,
    context: &'static str,
) -> Option<rumoca_core::Span> {
    span.require_provenance(context)
        .ok()
        .map(rumoca_core::ProvenanceSpan::span)
}

pub(crate) fn inject_class_extends_constants(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    scope: &str,
    class_def: &ClassDef,
    resolve_context: &str,
    ctx: &mut Context,
) {
    extract_constants_from_class_with_prefix_and_imports(
        tree,
        class_index,
        scope,
        class_def,
        resolve_context,
        ctx,
    );
    for ext in &class_def.extends {
        apply_extends_constants_for_scope(
            tree,
            class_index,
            scope,
            (class_def, ext),
            resolve_context,
            ctx,
        );
    }
}

pub(crate) fn apply_extends_constants_for_scope(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    scope: &str,
    (owner, ext): (&ClassDef, &rumoca_ir_ast::Extend),
    resolve_context: &str,
    ctx: &mut Context,
) {
    extract_extends_modification_constants(tree, class_index, scope, ext, resolve_context, ctx);
    if let Some(base_qname) =
        resolve_extends_base_qname(class_index, &ext.base_name.to_string(), resolve_context)
        && base_qname != scope
    {
        extract_extends_modification_constants(
            tree,
            class_index,
            &base_qname,
            ext,
            &base_qname,
            ctx,
        );
    }
    extract_extends_redeclare_package_constants(
        tree,
        class_index,
        scope,
        ext,
        resolve_context,
        ctx,
    );
    extract_extends_chain_constants(
        tree,
        class_index,
        scope,
        (owner, &ext.base_name.to_string()),
        resolve_context,
        ctx,
    );
}

pub(crate) fn inject_nested_class_constants(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    comp_scope: &str,
    nested_scope: &str,
    nested_class: &ClassDef,
    resolve_context: &str,
    ctx: &mut Context,
) {
    // `<comp>.<alias>.<const>`
    extract_constants_from_class_with_prefix_and_imports(
        tree,
        class_index,
        nested_scope,
        nested_class,
        resolve_context,
        ctx,
    );
    // `<comp>.<const>`
    extract_constants_from_class_with_prefix_and_imports(
        tree,
        class_index,
        comp_scope,
        nested_class,
        resolve_context,
        ctx,
    );

    for ext in &nested_class.extends {
        apply_extends_constants_for_scope(
            tree,
            class_index,
            nested_scope,
            (nested_class, ext),
            resolve_context,
            ctx,
        );
        apply_extends_constants_for_scope(
            tree,
            class_index,
            comp_scope,
            (nested_class, ext),
            resolve_context,
            ctx,
        );
    }
}

pub(crate) fn inject_alias_component_package_constants(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    comp_scope: &str,
    alias_name: &str,
    alias_comp: &rumoca_ir_ast::Component,
    resolve_context: &str,
    ctx: &mut Context,
) {
    if !alias_name.starts_with(char::is_uppercase) {
        return;
    }

    let Some((alias_class, alias_context)) =
        resolve_alias_component_class(tree, class_index, alias_comp, resolve_context)
    else {
        return;
    };
    if !matches!(
        alias_class.class_type,
        rumoca_core::ClassType::Package
            | rumoca_core::ClassType::Record
            | rumoca_core::ClassType::Class
    ) {
        return;
    }

    let alias_scope = format!("{comp_scope}.{alias_name}");
    extract_constants_from_class_with_prefix_and_imports(
        tree,
        class_index,
        &alias_scope,
        alias_class,
        &alias_context,
        ctx,
    );
    let type_alias = crate::path_utils::leaf_segment(&alias_context);
    let type_alias_scope = (!type_alias.is_empty() && type_alias != alias_name)
        .then(|| format!("{comp_scope}.{type_alias}"));
    if let Some(type_alias_scope) = &type_alias_scope {
        extract_constants_from_class_with_prefix_and_imports(
            tree,
            class_index,
            type_alias_scope,
            alias_class,
            &alias_context,
            ctx,
        );
    }
    if matches!(alias_class.class_type, rumoca_core::ClassType::Package) {
        extract_constants_from_class_with_prefix_and_imports(
            tree,
            class_index,
            comp_scope,
            alias_class,
            &alias_context,
            ctx,
        );
    }
    for ext in &alias_class.extends {
        apply_extends_constants_for_scope(
            tree,
            class_index,
            &alias_scope,
            (alias_class, ext),
            &alias_context,
            ctx,
        );
        if let Some(type_alias_scope) = &type_alias_scope {
            apply_extends_constants_for_scope(
                tree,
                class_index,
                type_alias_scope,
                (alias_class, ext),
                &alias_context,
                ctx,
            );
        }
        if matches!(alias_class.class_type, rumoca_core::ClassType::Package) {
            apply_extends_constants_for_scope(
                tree,
                class_index,
                comp_scope,
                (alias_class, ext),
                &alias_context,
                ctx,
            );
        }
    }
}

fn resolve_alias_component_class<'tree>(
    tree: &ClassTree,
    class_index: &'tree rumoca_ir_ast::ClassDefIndex<'tree>,
    alias_comp: &rumoca_ir_ast::Component,
    resolve_context: &str,
) -> Option<(&'tree ClassDef, String)> {
    let alias_type_name = alias_comp.type_name.to_string();
    alias_comp
        .type_def_id
        .or(alias_comp.type_name.def_id)
        .and_then(|def_id| {
            let class = class_index.get(def_id)?;
            let context = tree
                .def_map
                .get(&def_id)
                .cloned()
                .unwrap_or_else(|| alias_type_name.clone());
            Some((class, context))
        })
        .or_else(|| {
            let (class, resolved_name) =
                resolve_class_in_scope_indexed(class_index, &alias_type_name, resolve_context);
            class.map(|class| {
                (
                    class,
                    resolved_name.unwrap_or_else(|| alias_type_name.clone()),
                )
            })
        })
        .or_else(|| {
            class_index
                .get_by_qualified_name(&alias_type_name)
                .map(|class| (class, alias_type_name))
        })
}

/// Collect a class and all ancestors, using resolved DefIds for class-body
/// access whenever the tree already carries them.
pub(crate) fn collect_ancestor_classes_with_index<'a>(
    tree: &'a ClassTree,
    class_index: &'a rumoca_ir_ast::ClassDefIndex<'a>,
    class_name: &str,
) -> Vec<&'a ClassDef> {
    let mut result = Vec::new();
    let mut queue: Vec<(String, String, Option<rumoca_core::DefId>)> =
        vec![(class_name.to_string(), class_name.to_string(), None)];
    let mut visited = std::collections::HashSet::new();
    while let Some((name, context, def_id)) = queue.pop() {
        let (class_def, qname) = if let Some(def_id) = def_id {
            let Some(class_def) = class_index.get(def_id) else {
                continue;
            };
            let Some(qname) = tree.def_map.get(&def_id).cloned() else {
                continue;
            };
            (class_def, qname)
        } else {
            let (class_def, resolved_qname) =
                resolve_class_in_scope_indexed(class_index, &name, &context);
            let Some(class_def) = class_def else { continue };
            (class_def, resolved_qname.unwrap_or_else(|| name.clone()))
        };
        if !visited.insert(qname.clone()) {
            continue;
        }
        for ext in &class_def.extends {
            queue.push((ext.base_name.to_string(), qname.clone(), ext.base_def_id));
        }
        result.push(class_def);
    }
    result
}

/// Resolve a potentially relative class name using a prebuilt class index.
pub(crate) fn resolve_class_in_scope_indexed<'a>(
    class_index: &'a rumoca_ir_ast::ClassDefIndex<'a>,
    name: &str,
    context: &str,
) -> (Option<&'a ClassDef>, Option<String>) {
    if let Some(cls) = class_index.get_by_qualified_name(name) {
        return (Some(cls), Some(name.to_string()));
    }
    if !context.is_empty() {
        let qualified = format!("{}.{}", context, name);
        if let Some(cls) = class_index.get_by_qualified_name(&qualified) {
            return (Some(cls), Some(qualified));
        }
    }
    for scope in crate::path_utils::enclosing_scopes(context) {
        let qualified = format!("{scope}.{name}");
        if let Some(cls) = class_index.get_by_qualified_name(&qualified) {
            return (Some(cls), Some(qualified));
        }
    }
    (None, None)
}

pub(crate) fn resolve_extends_base_qname(
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    base_name: &str,
    resolve_context: &str,
) -> Option<String> {
    if class_index.get_by_qualified_name(base_name).is_some() {
        return Some(base_name.to_string());
    }
    resolve_class_in_scope_indexed(class_index, base_name, resolve_context).1
}

/// Multi-pass extraction of integer constants and array dimensions from ancestor classes
/// (MLS §4.5, §7.1).
///
/// Each ancestor contributes its inherited constants under its *own* scope, not
/// only under the base class that declared them. MLS §7.2.5 makes an extends
/// modification part of the inheriting class's environment, so a base binding
/// that reads another inherited constant (`constant Integer nX = nS;` with
/// `extends PartialMedium(nS = 2)`) has to be re-evaluated there: the derived
/// class sees `nX = 2` while the base class still sees `nX = 1`. Recording only
/// the base-scope value leaves every dependent constant — the whole
/// `substanceNames`/`nS`/`nX`/`nXi` chain that sizes the Media arrays — at the
/// unmodified default.
pub(crate) fn extract_ancestor_constants_multi_pass(
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
    _resolve_context: &str,
    ancestors: &[&ClassDef],
    ctx: &mut Context,
) -> Result<(), FlattenError> {
    const MAX_PASSES: usize = 5;
    for _pass in 0..MAX_PASSES {
        let prev = ctx.parameter_values.len()
            + ctx.array_dimensions.len()
            + ctx.boolean_parameter_values.len()
            + ctx.real_parameter_values.len()
            + ctx.enum_parameter_values.len()
            + ctx.constant_values.len();
        for ancestor in ancestors {
            let ancestor_scope = class_scope_name(tree, ancestor)?;
            for ext in &ancestor.extends {
                apply_extends_constants_for_scope(
                    tree,
                    class_index,
                    &ancestor_scope,
                    (ancestor, ext),
                    &ancestor_scope,
                    ctx,
                );
            }
            extract_constants_from_class(ancestor, ctx);
        }
        let new = ctx.parameter_values.len()
            + ctx.array_dimensions.len()
            + ctx.boolean_parameter_values.len()
            + ctx.real_parameter_values.len()
            + ctx.enum_parameter_values.len()
            + ctx.constant_values.len();
        if new == prev {
            break;
        }
    }
    Ok(())
}

fn class_scope_name(tree: &ClassTree, class_def: &ClassDef) -> Result<String, FlattenError> {
    let span = required_location_span(
        &tree.source_map,
        &class_def.location,
        "ancestor constant injection",
    )?;
    let def_id = class_def.def_id.ok_or_else(|| {
        FlattenError::missing_resolved_class_metadata(
            class_def.name.text.to_string(),
            "ancestor constant injection",
            span,
        )
    })?;
    tree.def_map.get(&def_id).cloned().ok_or_else(|| {
        FlattenError::missing_resolved_class_metadata(
            class_def.name.text.to_string(),
            "ancestor constant injection",
            span,
        )
    })
}

/// Extract integer constants and array dimensions from a class definition (MLS §4.5).
pub(crate) fn extract_constants_from_class(class_def: &ClassDef, ctx: &mut Context) {
    for (name, comp) in &class_def.components {
        if !matches!(
            comp.variability,
            rumoca_core::Variability::Constant(_) | rumoca_core::Variability::Parameter(_)
        ) {
            continue;
        }
        // MLS §4.4.4: a constant/parameter's value is its declaration binding.
        // `start` is an initial guess (MLS §4.9) that the parser seeds with the
        // declared type's default, so an unbound declaration contributes no
        // constant here rather than an invented `0`/`0.0`/`false` (SPEC_0008).
        let Some(expr) = comp.binding.as_ref() else {
            continue;
        };
        let declared = ctx.declared_type(comp.def_id);
        if !ctx.constant_values.contains_key(name)
            && let Some(val) = try_extract_record_array_constructor_constant(expr, ctx, "", name)
        {
            ctx.constant_values.insert(name.clone(), val);
        }
        if !ctx.constant_values.contains_key(name)
            && let Some(val) = try_extract_named_record_constructor_constant(expr, ctx, "", name)
        {
            ctx.constant_values.insert(name.clone(), val);
        }
        if !ctx.constant_values.contains_key(name)
            && let Some(val) = try_eval_const_flat_expr_with_scope(expr, ctx, "")
        {
            ctx.constant_values.insert(name.clone(), val);
        }
        // Integer constants
        if declared == DeclaredType::Scalar(DeclaredScalar::Integer)
            && !ctx.parameter_values.contains_key(name)
            && let Some(val) = try_eval_const_integer_with_scope(expr, ctx, "")
        {
            ctx.parameter_values.insert(name.clone(), val);
        }
        // Boolean constants
        if declared == DeclaredType::Scalar(DeclaredScalar::Boolean)
            && !ctx.boolean_parameter_values.contains_key(name)
            && let Some(val) = try_eval_const_boolean_with_scope(expr, ctx, "")
        {
            ctx.boolean_parameter_values.insert(name.clone(), val);
        }
        // Array dimensions from shape
        if !ctx.array_dimensions.contains_key(name) && !comp.shape.is_empty() {
            let dims: Vec<i64> = comp.shape.iter().map(|&d| d as i64).collect();
            ctx.array_dimensions.insert(name.clone(), dims);
        }
        // Array dimensions from binding (array literal length)
        if !ctx.array_dimensions.contains_key(name)
            && let Some(dims) = infer_dims_from_expr(expr, ctx, "")
        {
            ctx.array_dimensions.insert(name.clone(), dims);
        }
        if let Some(def_id) = comp.def_id {
            let value = ctx.constant_values.get(name).cloned().or_else(|| {
                ctx.parameter_values
                    .get(name)
                    .map(|value| rumoca_core::Expression::Literal {
                        value: rumoca_core::Literal::Integer(*value),
                        span: expr.span(),
                    })
            });
            if let Some(value) = value {
                ctx.record_constant_value(name, def_id, value);
            }
        }
    }
}

/// Lookup helper with lexical scope traversal.
///
/// Tries `scope.name`, then progressively shorter scopes, then bare `name`.
/// Aliases and class scopes must be explicit before this point; this lookup
/// does not recover structure from suffix matches.
pub(crate) fn lookup_with_scope<V: Clone + PartialEq>(
    name: &str,
    scope: &str,
    map: &rustc_hash::FxHashMap<String, V>,
) -> Option<V> {
    let name_path = QualifiedName::from_dotted(name);
    let scope_path = QualifiedName::from_dotted(scope);
    lookup_with_qualified_scope(&name_path, &scope_path, map)
}

pub(crate) fn lookup_with_qualified_scope<V: Clone + PartialEq>(
    name: &QualifiedName,
    scope: &QualifiedName,
    map: &rustc_hash::FxHashMap<String, V>,
) -> Option<V> {
    let mut current_scope = Some(scope.clone());
    loop {
        let qualified = match &current_scope {
            Some(scope) if !scope.is_empty() => scope.join(name).to_flat_string(),
            _ => name.to_flat_string(),
        };
        if let Some(val) = map.get(&qualified) {
            return Some(val.clone());
        }
        current_scope = match current_scope {
            Some(scope) if !scope.is_empty() => scope.parent(),
            _ => break,
        };
    }
    let bare_name = name.to_flat_string();
    if let Some(val) = map.get(&bare_name) {
        return Some(val.clone());
    }
    None
}

/// Scope-aware constant integer evaluation.
pub(crate) fn try_eval_const_integer_with_scope(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<i64> {
    crate::boolean_eval::try_eval_integer_with_scope(expr, ctx, scope)
}

/// Scope-aware constant real evaluation.
pub(crate) fn try_eval_const_real_with_scope(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<f64> {
    crate::boolean_eval::try_eval_real_with_scope(expr, ctx, scope)
}

pub(crate) fn eval_const_real_function_with_scope(
    comp: &rumoca_ir_ast::ComponentReference,
    args: &[ast::Expression],
    ctx: &Context,
    scope: &str,
) -> Option<f64> {
    let fn_name = comp
        .parts
        .last()
        .map(|p| p.ident.text.as_ref())
        .unwrap_or("");
    let eval = |e: &ast::Expression| try_eval_const_real_with_scope(e, ctx, scope);
    if args.len() == 1
        && let Some(function) = rumoca_core::BuiltinFunction::from_name(fn_name)
        && let Some(arg) = eval(&args[0])
        && let Some(value) = rumoca_core::apply_scalar_unary_math(function, arg)
    {
        return Some(value);
    }
    if args.len() == 2
        && let Some(function) = rumoca_core::BuiltinFunction::from_name(fn_name)
        && let Some(lhs) = eval(&args[0])
        && let Some(rhs) = eval(&args[1])
        && let Some(value) = rumoca_core::apply_scalar_binary_math(function, lhs, rhs)
    {
        return Some(value);
    }
    match fn_name {
        "size" if args.len() == 2 => {
            eval_size_call_with_scope(&args[0], &args[1], ctx, scope).map(|v| v as f64)
        }
        "abs" if args.len() == 1 => eval(&args[0]).map(f64::abs),
        "sign" if args.len() == 1 => eval(&args[0]).map(rumoca_core::modelica_sign),
        "sqrt" if args.len() == 1 => eval(&args[0]).map(f64::sqrt),
        "integer" if args.len() == 1 => Some(rumoca_core::modelica_integer_value(eval(&args[0])?)),
        _ => None,
    }
}

pub(crate) fn try_eval_const_flat_expr_with_scope(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<rumoca_core::Expression> {
    if let Some(value) = try_eval_const_terminal_expr(expr) {
        return Some(value);
    }

    match expr {
        ast::Expression::ComponentReference(cr) => {
            try_eval_const_component_ref_expr(cr, ctx, scope)
        }
        ast::Expression::Unary {
            op: OpUnary::Minus,
            rhs,
            ..
        } => match try_eval_const_flat_expr_with_scope(rhs, ctx, scope)? {
            rumoca_core::Expression::Literal {
                value: Literal::Real(v),
                ..
            } => Some(rumoca_core::Expression::Literal {
                value: Literal::Real(-v),
                span: expr.span(),
            }),
            rumoca_core::Expression::Literal {
                value: Literal::Integer(v),
                ..
            } => Some(rumoca_core::Expression::Literal {
                value: Literal::Integer(-v),
                span: expr.span(),
            }),
            _ => None,
        },
        // MLS 3.7 §3.5: `not` of a constant expression is a constant
        // expression, kept as the operator over its constant operand like a
        // binary operator below.
        ast::Expression::Unary {
            op: OpUnary::Not,
            rhs,
            ..
        } => Some(rumoca_core::Expression::Unary {
            op: OpUnary::Not,
            rhs: Box::new(try_eval_const_flat_expr_with_scope(rhs, ctx, scope)?),
            span: expr.span(),
        }),
        ast::Expression::Parenthesized { inner, .. } => {
            try_eval_const_flat_expr_with_scope(inner, ctx, scope)
        }
        ast::Expression::Binary { lhs, rhs, op, .. } => {
            let lhs = try_eval_const_flat_expr_with_scope(lhs, ctx, scope)?;
            let rhs = try_eval_const_flat_expr_with_scope(rhs, ctx, scope)?;
            Some(rumoca_core::Expression::Binary {
                op: op.clone(),
                lhs: Box::new(lhs),
                rhs: Box::new(rhs),
                span: expr.span(),
            })
        }
        ast::Expression::Array { elements, kind, .. } => {
            try_eval_const_array_expr(elements, *kind, expr.span(), ctx, scope)
        }
        ast::Expression::Tuple { elements, .. } => {
            try_eval_const_tuple_expr(elements, expr.span(), ctx, scope)
        }
        ast::Expression::Range {
            start, step, end, ..
        } => Some(rumoca_core::Expression::Range {
            start: Box::new(try_eval_const_flat_expr_with_scope(start, ctx, scope)?),
            step: if let Some(step_expr) = step {
                Some(Box::new(try_eval_const_flat_expr_with_scope(
                    step_expr, ctx, scope,
                )?))
            } else {
                None
            },
            end: Box::new(try_eval_const_flat_expr_with_scope(end, ctx, scope)?),
            span: expr.span(),
        }),
        ast::Expression::FunctionCall { comp, args, .. } => {
            try_eval_const_function_call_expr(comp, args, expr.span(), ctx, scope)
        }
        ast::Expression::FieldAccess {
            base,
            field,
            field_def_id,
            ..
        } => {
            if let Some(value) =
                try_eval_const_field_access_expr(base, field, expr.span(), ctx, scope)
            {
                return Some(value);
            }
            Some(rumoca_core::Expression::FieldAccess {
                base: Box::new(try_eval_const_flat_expr_with_scope(base, ctx, scope)?),
                field: field.clone(),
                field_def_id: (*field_def_id)?,
                span: expr.span(),
            })
        }
        ast::Expression::If {
            branches,
            else_branch,
            ..
        } => try_eval_const_if_expr(branches, else_branch, ctx, scope),
        _ => None,
    }
}

fn try_eval_const_field_access_expr(
    base: &ast::Expression,
    field: &str,
    span: rumoca_core::Span,
    ctx: &Context,
    scope: &str,
) -> Option<rumoca_core::Expression> {
    let ast::Expression::ComponentReference(base_ref) = base else {
        return None;
    };
    let name = QualifiedName::from_component_reference(base_ref).child(field);
    let name_text = name.to_flat_string();
    let scope_path = QualifiedName::from_dotted(scope);

    if let Some(value) = lookup_constant_expr_with_scope(&name_text, scope, &ctx.constant_values) {
        return Some(value.with_span(span));
    }
    if let Some(value) = lookup_with_qualified_scope(&name, &scope_path, &ctx.real_parameter_values)
        && value.is_finite()
    {
        return Some(rumoca_core::Expression::Literal {
            value: Literal::Real(value),
            span,
        });
    }
    if let Some(value) = lookup_with_qualified_scope(&name, &scope_path, &ctx.parameter_values) {
        return Some(rumoca_core::Expression::Literal {
            value: Literal::Integer(value),
            span,
        });
    }
    if let Some(value) =
        lookup_with_qualified_scope(&name, &scope_path, &ctx.boolean_parameter_values)
    {
        return Some(rumoca_core::Expression::Literal {
            value: Literal::Boolean(value),
            span,
        });
    }
    if let Some(value) = lookup_with_qualified_scope(&name, &scope_path, &ctx.enum_parameter_values)
    {
        return Some(rumoca_core::Expression::VarRef {
            name: rumoca_core::Reference::generated(value),
            subscripts: vec![],
            span,
        });
    }
    None
}

pub(crate) fn try_extract_named_record_constructor_constant(
    expr: &ast::Expression,
    ctx: &mut Context,
    scope: &str,
    full_name: &str,
) -> Option<rumoca_core::Expression> {
    if calls_declared_constructor(expr, ctx)
        || refuse_record_call_binding_a_final_field(ctx, full_name, expr)
    {
        return None;
    }
    let (constructor, named_fields) = extract_named_record_constructor_fields(expr)?;

    if named_fields.is_empty() {
        return None;
    }

    // Evaluate named fields with bounded fixed-point passes so references like
    // `R_s = R_NASA_2002 / H2O.MM` resolve once `H2O.MM` is available.
    let mut pending = named_fields;
    let mut resolved: Vec<(String, rumoca_core::Expression)> = Vec::new();
    let max_passes = pending.len().max(1);
    for _ in 0..max_passes {
        let mut next_pending = Vec::new();
        let mut progress = false;
        for (field_name, field_expr) in std::mem::take(&mut pending) {
            let field_full_name = format!("{full_name}.{field_name}");
            // MLS 3.7 §12.6: a field that is itself a record (`i = Inner(x =
            // 2)`, or `Inner(2, 3)`) is extracted the same way, which records
            // its own fields (`W0.i.x`).
            // A positional record value is bound to its fields first; the plain
            // evaluation would keep it as an unmapped call.
            let value =
                try_lower_positional_record_value(&field_expr, ctx, scope, &field_full_name)
                    .or_else(|| {
                        (!is_record_constructor_call(&field_expr, ctx))
                            .then(|| try_eval_const_flat_expr_with_scope(&field_expr, ctx, scope))
                            .flatten()
                    })
                    .or_else(|| {
                        try_extract_named_record_constructor_constant(
                            &field_expr,
                            ctx,
                            scope,
                            &field_full_name,
                        )
                    });
            if let Some(value) = value {
                let declared = record_field_type(ctx, &constructor, &field_name);
                register_named_record_field_constant(
                    ctx,
                    (full_name, &field_name, &field_full_name),
                    declared,
                    &value,
                );
                resolved.push((field_name, value));
                progress = true;
            } else {
                next_pending.push((field_name, field_expr));
            }
        }
        if !progress {
            return None;
        }
        if next_pending.is_empty() {
            break;
        }
        pending = next_pending;
    }
    if !pending.is_empty() {
        return None;
    }

    let ctor_args = resolved
        .into_iter()
        .map(|field| named_record_constructor_arg(field, expr.span()))
        .collect::<Option<Vec<_>>>()?;
    Some(rumoca_core::Expression::FunctionCall {
        name: constructor,
        args: ctor_args,
        is_constructor: true,
        span: expr.span(),
    })
}

/// Whether `expr` calls a record that declares its own constructors, so its
/// arguments are a constructor function's inputs (MLS 3.7 §14.3).
fn calls_declared_constructor(expr: &ast::Expression, ctx: &Context) -> bool {
    matches!(expr, ast::Expression::FunctionCall { comp, .. }
        if comp
            .target_def_id()
            .is_some_and(|class| ctx.declared_constructor_records.contains(&class)))
}

/// A record constructor call with any mix of positional and named arguments
/// (`Data(2, c = 20)`, MLS 3.7 §12.6), each argument lowered, the named ones
/// in the named-argument form. The positional ones are left for the caller,
/// which binds them to the constructor's inputs in order.
pub(crate) fn try_lower_record_constructor_call(
    expr: &ast::Expression,
    ctx: &mut Context,
    scope: &str,
) -> Option<rumoca_core::Expression> {
    let ast::Expression::FunctionCall { comp, args, .. } = expr else {
        return None;
    };
    let constructor = rumoca_core::Reference::with_component_reference(
        QualifiedName::from_component_reference(comp).to_flat_string(),
        core_component_reference_from_ast(comp)?,
    );
    let mut lowered = Vec::with_capacity(args.len());
    for arg in args {
        lowered.push(match arg {
            ast::Expression::NamedArgument { name, value, .. } => {
                let value = try_eval_const_flat_expr_with_scope(value, ctx, scope)?;
                named_record_constructor_arg((name.text.to_string(), value), expr.span())?
            }
            positional => try_eval_const_flat_expr_with_scope(positional, ctx, scope)?,
        });
    }
    Some(rumoca_core::Expression::FunctionCall {
        name: constructor,
        args: lowered,
        is_constructor: false,
        span: expr.span(),
    })
}

/// The value of a record written as a constructor call with positional
/// arguments (`Inner(9)`, `Inner(9, y = 1)`, MLS 3.7 §12.6): the call lowered,
/// its positional arguments bound to the constructor's inputs in order, and
/// each field recorded under `full_name`, as a named constructor's are.
/// `None` when the call does not lower or its arguments do not map.
pub(crate) fn try_lower_positional_record_value(
    expr: &ast::Expression,
    ctx: &mut Context,
    scope: &str,
    full_name: &str,
) -> Option<rumoca_core::Expression> {
    let rumoca_core::Expression::FunctionCall {
        name, args, span, ..
    } = try_lower_record_constructor_call(expr, ctx, scope)?
    else {
        return None;
    };
    let record =
        crate::constant_extraction::positional_record_constructor(ctx, name, args, span).ok()?;
    register_record_value_fields(ctx, full_name, &record);
    Some(record)
}

/// Refuse (EF038) a call of the constructor of a record with a `final` field
/// that passes a positional argument or names the `final` field: MLS 3.7
/// §12.6 makes no `final` field an input, and this compiler binds such calls
/// as if it were one, so the record would read the wrong values. Returns
/// whether the call was refused.
pub(crate) fn refuse_record_call_binding_a_final_field(
    ctx: &mut Context,
    full_name: &str,
    expr: &ast::Expression,
) -> bool {
    let ast::Expression::FunctionCall { comp, args, .. } = expr else {
        return false;
    };
    let Some(inputs) = comp
        .target_def_id()
        .and_then(|class| ctx.record_constructor_inputs.get(&class))
    else {
        return false;
    };
    let Some(first_final) = inputs.iter().find(|input| input.final_) else {
        return false;
    };
    let named_final = args.iter().find_map(|arg| match arg {
        ast::Expression::NamedArgument { name, .. }
            if inputs
                .iter()
                .any(|input| input.final_ && input.name == name.text.as_ref()) =>
        {
            Some(name.text.to_string())
        }
        _ => None,
    });
    let positional = args
        .iter()
        .any(|arg| !matches!(arg, ast::Expression::NamedArgument { .. }));
    let reason = match named_final {
        Some(field) => format!("its field `{field}` is final, so it is not an input of `{comp}`"),
        None if positional => format!(
            "positional arguments of `{comp}` are not bound while its field `{}` is final",
            first_final.name
        ),
        None => return false,
    };
    ctx.refuse_record_modification(crate::FlattenError::unapplied_record_modification(
        full_name,
        full_name,
        reason,
        expr.span(),
    ));
    true
}

/// Whether `expr` calls a record class's constructor: its value comes only
/// from binding the arguments to the record's fields, never from evaluating
/// the call as written (an unmapped call names no field).
pub(crate) fn is_record_constructor_call(expr: &ast::Expression, ctx: &Context) -> bool {
    matches!(expr, ast::Expression::FunctionCall { comp, .. }
        if comp.target_def_id().is_some_and(|class| ctx.record_constructor_inputs.contains_key(&class)))
}

/// The declared type of `field` of the record `constructor` builds.
fn record_field_type(
    ctx: &Context,
    constructor: &rumoca_core::Reference,
    field: &str,
) -> DeclaredType {
    constructor
        .target_def_id()
        .and_then(|class| ctx.record_constructor_inputs.get(&class))
        .and_then(|inputs| inputs.iter().find(|input| input.name == field))
        .map_or(DeclaredType::Unknown, |input| input.declared)
}

/// Record each field of the named record constructor `record` under
/// `full_name`, nested records included (`W0.i.x`).
fn register_record_value_fields(
    ctx: &mut Context,
    full_name: &str,
    record: &rumoca_core::Expression,
) {
    let rumoca_core::Expression::FunctionCall {
        name: constructor,
        args,
        ..
    } = record
    else {
        return;
    };
    for arg in args {
        if let rumoca_core::Expression::FunctionCall { name, args, .. } = arg
            && let Some(field) = name.as_str().strip_prefix(NAMED_CONSTRUCTOR_ARG_PREFIX)
            && let [value] = args.as_slice()
        {
            let field_full_name = format!("{full_name}.{field}");
            let declared = record_field_type(ctx, constructor, field);
            register_named_record_field_constant(
                ctx,
                (full_name, field, &field_full_name),
                declared,
                value,
            );
            register_record_value_fields(ctx, &field_full_name, value);
        }
    }
}

fn named_record_constructor_arg(
    (field_name, value): (String, rumoca_core::Expression),
    owner_span: rumoca_core::Span,
) -> Option<rumoca_core::Expression> {
    let span = value
        .span()
        .or_else(|| (!owner_span.is_dummy()).then_some(owner_span))?;
    Some(rumoca_core::Expression::FunctionCall {
        name: rumoca_core::Reference::generated(format!(
            "{NAMED_CONSTRUCTOR_ARG_PREFIX}{field_name}"
        )),
        args: vec![value],
        is_constructor: true,
        span,
    })
}

fn extract_named_record_constructor_fields(
    expr: &ast::Expression,
) -> Option<(rumoca_core::Reference, Vec<(String, ast::Expression)>)> {
    match expr {
        ast::Expression::FunctionCall { comp, args, .. } => {
            if args.is_empty() {
                return None;
            }
            let ctor_name = QualifiedName::from_component_reference(comp).to_flat_string();
            let constructor = rumoca_core::Reference::with_component_reference(
                ctor_name,
                core_component_reference_from_ast(comp)?,
            );
            let mut named_fields = Vec::new();
            for arg in args {
                let ast::Expression::NamedArgument { name, value, .. } = arg else {
                    return None;
                };
                named_fields.push((name.text.to_string(), value.as_ref().clone()));
            }
            Some((constructor, named_fields))
        }
        ast::Expression::ClassModification {
            target,
            modifications,
            ..
        } => {
            if modifications.is_empty() {
                return None;
            }
            let ctor_name = target.to_string();
            let constructor = rumoca_core::Reference::with_component_reference(
                ctor_name,
                core_component_reference_from_ast(target)?,
            );
            let mut named_fields = Vec::new();
            for modification in modifications {
                match modification {
                    ast::Expression::NamedArgument { name, value, .. } => {
                        named_fields.push((name.text.to_string(), value.as_ref().clone()));
                    }
                    ast::Expression::Modification { target, value, .. } => {
                        let field_name = single_target_field_name(target)?;
                        named_fields.push((field_name, value.as_ref().clone()));
                    }
                    _ => return None,
                }
            }
            Some((constructor, named_fields))
        }
        _ => None,
    }
}

fn single_target_field_name(target: &ast::ComponentReference) -> Option<String> {
    let [single_part] = target.parts.as_slice() else {
        return None;
    };
    Some(single_part.ident.text.to_string())
}

fn register_named_record_field_constant(
    ctx: &mut Context,
    (record_prefix, field_name, field_full_name): (&str, &str, &str),
    declared: DeclaredType,
    value: &rumoca_core::Expression,
) {
    insert_with_prefix(
        &mut ctx.constant_values,
        record_prefix,
        field_name,
        field_full_name,
        value.clone(),
    );
    // MLS 3.7 §7.2.4: a field the instantiated model already gave a value keeps
    // it; the constructor here may carry only the declaration's default.
    if ctx.flat_parameter_constant_keys.contains(field_full_name)
        && (ctx.parameter_values.contains_key(field_full_name)
            || ctx.real_parameter_values.contains_key(field_full_name)
            || ctx.boolean_parameter_values.contains_key(field_full_name)
            || ctx.enum_parameter_values.contains_key(field_full_name))
    {
        return;
    }
    match value {
        // A Real field given an Integer literal holds that Real (MLS §10.6.13).
        rumoca_core::Expression::Literal {
            value: Literal::Integer(v),
            ..
        } if declared == DeclaredType::Scalar(DeclaredScalar::Real) => {
            insert_with_prefix(
                &mut ctx.real_parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                *v as f64,
            );
        }
        rumoca_core::Expression::Literal {
            value: Literal::Integer(v),
            ..
        } => {
            insert_with_prefix(
                &mut ctx.parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                *v,
            );
        }
        rumoca_core::Expression::Literal {
            value: Literal::Real(v),
            ..
        } if v.is_finite() => {
            insert_with_prefix(
                &mut ctx.real_parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                *v,
            );
        }
        rumoca_core::Expression::Literal {
            value: Literal::Boolean(v),
            ..
        } => {
            insert_with_prefix(
                &mut ctx.boolean_parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                *v,
            );
        }
        rumoca_core::Expression::VarRef {
            name, subscripts, ..
        } if subscripts.is_empty() => {
            insert_with_prefix(
                &mut ctx.enum_parameter_values,
                record_prefix,
                field_name,
                field_full_name,
                name.as_str().to_string(),
            );
        }
        _ => {}
    }
}

pub(crate) fn try_eval_const_component_ref_expr(
    cr: &rumoca_ir_ast::ComponentReference,
    ctx: &Context,
    scope: &str,
) -> Option<rumoca_core::Expression> {
    let owner_span = required_owner_span(cr.span, "constant component reference evaluation")?;
    if cr.parts.iter().any(|part| {
        part.subs
            .as_ref()
            .is_some_and(|subscripts| !subscripts.is_empty())
    }) {
        let Ok(lowered) = crate::ast_lower::expression_from_ast_with_context(
            &ast::Expression::ComponentReference(cr.clone()),
            crate::ast_lower::LoweringContext {
                predefined_intrinsics: ctx.predefined_intrinsics,
                ..crate::ast_lower::LoweringContext::default()
            },
        ) else {
            return None;
        };
        let Ok(substituted) = crate::postprocess::substitute_known_constants_expr(
            lowered.clone(),
            ctx,
            &rustc_hash::FxHashSet::default(),
            &std::collections::HashSet::new(),
            scope,
        ) else {
            return None;
        };
        if substituted != lowered {
            return Some(substituted);
        }
    }

    let name = QualifiedName::from_component_reference(cr);
    let name_text = name.to_flat_string();
    let scope_path = QualifiedName::from_dotted(scope);
    if let Some(v) = lookup_constant_expr_with_scope(&name_text, scope, &ctx.constant_values) {
        if component_ref_has_array_shape(&name, ctx, scope)
            && !constant_expr_preserves_array_shape(&v)
        {
            return None;
        }
        return Some(v);
    }
    if component_ref_has_array_shape(&name, ctx, scope) {
        return None;
    }
    if let Some(v) = lookup_with_qualified_scope(&name, &scope_path, &ctx.real_parameter_values) {
        return Some(rumoca_core::Expression::Literal {
            value: Literal::Real(v),
            span: owner_span,
        });
    }
    if let Some(v) = lookup_with_qualified_scope(&name, &scope_path, &ctx.parameter_values) {
        return Some(rumoca_core::Expression::Literal {
            value: Literal::Integer(v),
            span: owner_span,
        });
    }
    if let Some(v) = lookup_with_qualified_scope(&name, &scope_path, &ctx.boolean_parameter_values)
    {
        return Some(rumoca_core::Expression::Literal {
            value: Literal::Boolean(v),
            span: owner_span,
        });
    }
    if let Some(enum_name) =
        lookup_with_qualified_scope(&name, &scope_path, &ctx.enum_parameter_values)
    {
        let component = core_component_reference_from_ast(cr)?;
        return Some(rumoca_core::Expression::VarRef {
            name: rumoca_core::Reference::with_component_reference(enum_name, component),
            subscripts: vec![],
            span: owner_span,
        });
    }
    let resolved = resolve_component_ref_through_constant_aliases(&name, ctx, scope);
    let resolved_text = resolved.as_ref().unwrap_or(&name).to_flat_string();
    try_eval_resolved_const_ref(&resolved_text, ctx, owner_span).or_else(|| {
        if !looks_like_enum_literal_path(&resolved_text) {
            return None;
        }
        let component = core_component_reference_from_ast(cr)?;
        Some(rumoca_core::Expression::VarRef {
            name: rumoca_core::Reference::with_component_reference(&resolved_text, component),
            subscripts: vec![],
            span: owner_span,
        })
    })
}

fn try_eval_resolved_const_ref(
    name: &str,
    ctx: &Context,
    owner_span: rumoca_core::Span,
) -> Option<rumoca_core::Expression> {
    if let Some(v) = lookup_constant_expr_with_scope(name, "", &ctx.constant_values) {
        if lookup_with_scope(name, "", &ctx.array_dimensions).is_some_and(|dims| !dims.is_empty())
            && !constant_expr_preserves_array_shape(&v)
        {
            return None;
        }
        return Some(v);
    }
    if lookup_with_scope(name, "", &ctx.array_dimensions).is_some_and(|dims| !dims.is_empty()) {
        return None;
    }
    if let Some(v) = lookup_with_scope(name, "", &ctx.real_parameter_values) {
        return Some(rumoca_core::Expression::Literal {
            value: Literal::Real(v),
            span: owner_span,
        });
    }
    if let Some(v) = lookup_with_scope(name, "", &ctx.parameter_values) {
        return Some(rumoca_core::Expression::Literal {
            value: Literal::Integer(v),
            span: owner_span,
        });
    }
    if let Some(v) = lookup_with_scope(name, "", &ctx.boolean_parameter_values) {
        return Some(rumoca_core::Expression::Literal {
            value: Literal::Boolean(v),
            span: owner_span,
        });
    }
    lookup_with_scope(name, "", &ctx.enum_parameter_values).map(|enum_name| {
        rumoca_core::Expression::VarRef {
            name: rumoca_core::Reference::generated(enum_name),
            subscripts: vec![],
            span: owner_span,
        }
    })
}

fn component_ref_has_array_shape(name: &QualifiedName, ctx: &Context, scope: &str) -> bool {
    lookup_with_qualified_scope(
        name,
        &QualifiedName::from_dotted(scope),
        &ctx.array_dimensions,
    )
    .is_some_and(|dims| !dims.is_empty())
}

fn resolve_component_ref_through_constant_aliases(
    name: &QualifiedName,
    ctx: &Context,
    scope: &str,
) -> Option<QualifiedName> {
    let mut current = name.clone();
    let mut visited = rustc_hash::FxHashSet::default();
    loop {
        if !visited.insert(current.to_flat_string()) {
            return None;
        }
        let mut replaced = false;
        for split_idx in (1..current.parts.len()).rev() {
            let prefix = QualifiedName {
                parts: current.parts[..split_idx].to_vec(),
            };
            let suffix = QualifiedName {
                parts: current.parts[split_idx..].to_vec(),
            };
            let Some(alias_expr) = lookup_constant_expr_with_scope(
                &prefix.to_flat_string(),
                scope,
                &ctx.constant_values,
            ) else {
                continue;
            };
            let rumoca_core::Expression::VarRef {
                name: alias_name,
                subscripts,
                ..
            } = alias_expr
            else {
                continue;
            };
            if !subscripts.is_empty() {
                continue;
            }
            current = QualifiedName::from_dotted(alias_name.as_str()).join(&suffix);
            replaced = true;
            break;
        }
        if !replaced {
            return (current != *name).then_some(current);
        }
    }
}

fn try_eval_const_function_call_expr(
    comp: &rumoca_ir_ast::ComponentReference,
    args: &[ast::Expression],
    owner_span: rumoca_core::Span,
    ctx: &Context,
    scope: &str,
) -> Option<rumoca_core::Expression> {
    let owner_span = required_owner_span(owner_span, "constant function call evaluation")?;
    let evaluated_args: Vec<_> = args
        .iter()
        .map(|arg| try_eval_const_flat_expr_with_scope(arg, ctx, scope))
        .collect::<Option<Vec<_>>>()?;

    let textual_name = QualifiedName::from_component_reference(comp).to_flat_string();
    let short_name = comp
        .parts
        .last()
        .map(|part| part.ident.text.as_ref())
        .unwrap_or(textual_name.as_str());

    if short_name == "array" {
        return Some(rumoca_core::Expression::Array {
            elements: evaluated_args,
            kind: rumoca_core::ArrayConstructor::Array,
            span: owner_span,
        });
    }

    if let Some(function) = rumoca_core::BuiltinFunction::from_name(short_name) {
        return Some(rumoca_core::Expression::BuiltinCall {
            function,
            args: evaluated_args,
            span: owner_span,
        });
    }

    if let Some(function) =
        rumoca_core::BuiltinFunction::from_name(&short_name.to_ascii_lowercase())
    {
        return Some(rumoca_core::Expression::BuiltinCall {
            function,
            args: evaluated_args,
            span: owner_span,
        });
    }

    Some(rumoca_core::Expression::FunctionCall {
        name: rumoca_core::Reference::with_component_reference(
            textual_name,
            core_component_reference_from_ast(comp)?,
        ),
        args: evaluated_args,
        is_constructor: false,
        span: owner_span,
    })
}

fn core_component_reference_from_ast(
    comp: &rumoca_ir_ast::ComponentReference,
) -> Option<rumoca_core::ComponentReference> {
    let parts = comp
        .parts
        .iter()
        .map(|part| {
            Some(rumoca_core::ComponentRefPart {
                ident: part.ident.text.to_string(),
                span: comp.span,
                subs: Vec::new(),
                def_id: part.def_id?,
            })
        })
        .collect::<Option<Vec<_>>>()?;
    rumoca_core::ComponentReference::construct(comp.local, comp.span, parts).ok()
}

pub(crate) fn try_eval_const_array_expr(
    elements: &[ast::Expression],
    kind: rumoca_core::ArrayConstructor,
    owner_span: rumoca_core::Span,
    ctx: &Context,
    scope: &str,
) -> Option<rumoca_core::Expression> {
    let owner_span = required_owner_span(owner_span, "constant array evaluation")?;
    let mut out = Vec::with_capacity(elements.len());
    for el in elements {
        out.push(try_eval_const_flat_expr_with_scope(el, ctx, scope)?);
    }
    Some(rumoca_core::Expression::Array {
        elements: out,
        kind,
        span: owner_span,
    })
}

pub(crate) fn try_eval_const_tuple_expr(
    elements: &[ast::Expression],
    owner_span: rumoca_core::Span,
    ctx: &Context,
    scope: &str,
) -> Option<rumoca_core::Expression> {
    let owner_span = required_owner_span(owner_span, "constant tuple evaluation")?;
    let mut out = Vec::with_capacity(elements.len());
    for el in elements {
        out.push(try_eval_const_flat_expr_with_scope(el, ctx, scope)?);
    }
    Some(rumoca_core::Expression::Tuple {
        elements: out,
        span: owner_span,
    })
}

pub(crate) fn try_eval_const_if_expr(
    branches: &[(ast::Expression, ast::Expression)],
    else_branch: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<rumoca_core::Expression> {
    let selected = select_const_if_branch(branches, else_branch, ctx, scope)?;
    try_eval_const_flat_expr_with_scope(selected, ctx, scope)
}

fn select_const_if_branch<'a>(
    branches: &'a [(ast::Expression, ast::Expression)],
    else_branch: &'a ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<&'a ast::Expression> {
    for (cond, then_expr) in branches {
        match try_eval_const_boolean_with_scope(cond, ctx, scope) {
            Some(true) => return Some(then_expr),
            Some(false) => continue,
            None => return None,
        }
    }
    Some(else_branch)
}

pub(crate) fn lookup_constant_expr_with_scope(
    name: &str,
    scope: &str,
    map: &rustc_hash::FxHashMap<String, rumoca_core::Expression>,
) -> Option<rumoca_core::Expression> {
    let name_path = QualifiedName::from_dotted(name);
    let scope_path = QualifiedName::from_dotted(scope);
    lookup_constant_expr_with_qualified_scope(&name_path, &scope_path, map)
}

fn lookup_constant_expr_with_qualified_scope(
    name: &QualifiedName,
    scope: &QualifiedName,
    map: &rustc_hash::FxHashMap<String, rumoca_core::Expression>,
) -> Option<rumoca_core::Expression> {
    let mut current_scope = Some(scope.clone());
    loop {
        let qualified = match &current_scope {
            Some(scope) if !scope.is_empty() => scope.join(name).to_flat_string(),
            _ => name.to_flat_string(),
        };
        if let Some(val) = map.get(&qualified) {
            return Some(val.clone());
        }
        current_scope = match current_scope {
            Some(scope) if !scope.is_empty() => scope.parent(),
            _ => break,
        };
    }
    let bare_name = name.to_flat_string();
    if let Some(val) = map.get(&bare_name) {
        return Some(val.clone());
    }
    None
}

/// Scope-aware builtin integer function evaluation.
pub(crate) fn eval_const_integer_function_with_scope(
    comp: &rumoca_ir_ast::ComponentReference,
    args: &[ast::Expression],
    ctx: &Context,
    scope: &str,
) -> Option<i64> {
    let fn_name = comp
        .parts
        .last()
        .map(|p| p.ident.text.as_ref())
        .unwrap_or("");
    let eval = |e: &ast::Expression| try_eval_const_integer_with_scope(e, ctx, scope);
    match fn_name {
        "size" if args.len() == 2 => eval_size_call_with_scope(&args[0], &args[1], ctx, scope),
        "abs" if args.len() == 1 => eval(&args[0]).map(|v| v.abs()),
        "sign" if args.len() == 1 => eval(&args[0]).map(|v| v.signum()),
        "integer" if args.len() == 1 => eval(&args[0]),
        "max" if args.len() == 2 => Some(eval(&args[0])?.max(eval(&args[1])?)),
        "min" if args.len() == 2 => Some(eval(&args[0])?.min(eval(&args[1])?)),
        "div" if args.len() == 2 => {
            let (x, y) = (eval(&args[0])?, eval(&args[1])?);
            rumoca_core::eval_integer_div_builtin(x, y)
        }
        "mod" if args.len() == 2 => {
            let (x, y) = (eval(&args[0])?, eval(&args[1])?);
            rumoca_core::eval_integer_mod_builtin(x, y)
        }
        "rem" if args.len() == 2 => {
            let (x, y) = (eval(&args[0])?, eval(&args[1])?);
            rumoca_core::eval_integer_rem_builtin(x, y)
        }
        _ => None,
    }
}

/// Scope-aware constant boolean evaluation.
pub(crate) fn try_eval_const_boolean_with_scope(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<bool> {
    crate::boolean_eval::try_eval_boolean_with_scope(expr, ctx, scope)
}

/// Scope-aware constant enum evaluation.
///
/// Supports direct enum literals (`Type.Literal`), references to enum-valued
/// constants/parameters in scope, and if-expressions with constant conditions.
pub(crate) fn try_eval_const_enum_with_scope(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<String> {
    match expr {
        ast::Expression::ComponentReference(cr) => {
            let name = QualifiedName::from_component_reference(cr).to_flat_string();

            lookup_with_scope(&name, scope, &ctx.enum_parameter_values).or_else(|| {
                // Enum literals are valid constant references even when no
                // enum-valued parameter exists at the same path.
                looks_like_enum_literal_path(&name).then_some(name)
            })
        }
        ast::Expression::Parenthesized { inner, .. } => {
            try_eval_const_enum_with_scope(inner, ctx, scope)
        }
        ast::Expression::If {
            branches,
            else_branch,
            ..
        } => {
            let selected = select_const_if_branch(branches, else_branch, ctx, scope)?;
            try_eval_const_enum_with_scope(selected, ctx, scope)
        }
        _ => None,
    }
}

/// Scope-aware `size(array, dim)` evaluation.
pub(crate) fn eval_size_call_with_scope(
    array_expr: &ast::Expression,
    dim_expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<i64> {
    let dim = try_eval_const_integer_with_scope(dim_expr, ctx, scope)?;
    if dim < 1 {
        return None;
    }
    let dims = match array_expr {
        ast::Expression::ComponentReference(cr) => {
            let arr_name = QualifiedName::from_component_reference(cr).to_flat_string();
            lookup_size_array_dims_with_scope(&arr_name, scope, ctx)
        }
        // MLS §10.3.1: size() depends on the argument's type shape, not its
        // element values. In particular, string/Boolean/enum matrix literals
        // must not be evaluated merely to answer size(A, i).
        _ => infer_dims_from_expr(array_expr, ctx, scope),
    }?;
    dims.get((dim - 1) as usize).copied()
}

fn lookup_size_array_dims_with_scope(
    arr_name: &str,
    scope: &str,
    ctx: &Context,
) -> Option<Vec<i64>> {
    lookup_with_scope(arr_name, scope, &ctx.array_dimensions)
        .or_else(|| lookup_scoped_class_member_array_dims(arr_name, scope, ctx))
}

fn lookup_scoped_class_member_array_dims(
    arr_name: &str,
    scope: &str,
    ctx: &Context,
) -> Option<Vec<i64>> {
    let arr_path = QualifiedName::from_dotted(arr_name);
    if scope.is_empty() || !arr_path.is_dotted() {
        return None;
    }
    let last_segment = arr_path.last_name()?;
    let scoped_member = format!("{scope}.{last_segment}");
    if let Some(dims) = ctx.get_array_dims(&scoped_member) {
        return Some(dims);
    }
    for candidate in crate::path_utils::unindexed_lookup_variants(&scoped_member) {
        if let Some(dims) = ctx.get_array_dims(&candidate) {
            return Some(dims);
        }
    }
    None
}

/// Infer array dimensions from an expression (array literal length).
pub(crate) fn infer_dims_from_expr(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<Vec<i64>> {
    match expr {
        ast::Expression::Array { .. } | ast::Expression::Range { .. } => {
            infer_dims_via_eval_ast_i64(expr, ctx, scope)
        }
        ast::Expression::FunctionCall { comp, args, .. } => {
            let fn_name = comp
                .parts
                .last()
                .map(|p| p.ident.text.as_ref())
                .unwrap_or("");
            if fn_name == "fill" && args.len() >= 2 {
                let mut dims: Vec<i64> = args[1..]
                    .iter()
                    .map(|a| try_eval_const_integer_with_scope(a, ctx, scope))
                    .collect::<Option<Vec<_>>>()?;
                let mut seed_dims = infer_dims_via_eval_ast_i64(&args[0], ctx, scope)?;
                dims.append(&mut seed_dims);
                Some(dims)
            } else {
                None
            }
        }
        _ => None,
    }
}

fn infer_dims_via_eval_ast_i64(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<Vec<i64>> {
    infer_dims_via_eval_ast(expr, ctx, scope).and_then(|dims| {
        dims.into_iter()
            .map(|dim| i64::try_from(dim).ok())
            .collect::<Option<Vec<_>>>()
    })
}

/// Borrowed semantic facts for the shared AST dimension walk.
///
/// Flatten owns these maps and updates them while constants stabilize. Keeping
/// the adapter borrowed makes every inference observe the current facts without
/// rebuilding a parallel evaluator or recovering structure from rendered text.
struct FlattenDimensionContext<'a> {
    context: &'a Context,
}

impl rumoca_eval_ast::eval::DimensionInferenceContext for FlattenDimensionContext<'_> {
    fn is_declared_scalar_reference(&self, reference: &ast::ComponentReference) -> bool {
        self.context
            .declared_dimensions
            .proves_scalar_reference(reference)
    }

    fn lookup_dimensions(&self, name: &str, scope: &str) -> Option<Vec<usize>> {
        lookup_size_array_dims_with_scope(name, scope, self.context)?
            .into_iter()
            .map(|dimension| usize::try_from(dimension).ok())
            .collect()
    }

    fn scalar_value_known(&self, name: &str, scope: &str) -> bool {
        lookup_with_scope(name, scope, &self.context.parameter_values).is_some()
            || lookup_with_scope(name, scope, &self.context.real_parameter_values).is_some()
            || lookup_with_scope(name, scope, &self.context.boolean_parameter_values).is_some()
            || lookup_with_scope(name, scope, &self.context.enum_parameter_values).is_some()
    }

    fn eval_integer(&self, expression: &ast::Expression, scope: &str) -> Option<i64> {
        try_eval_const_integer_with_scope(expression, self.context, scope)
    }

    fn eval_real(&self, expression: &ast::Expression, scope: &str) -> Option<f64> {
        try_eval_const_real_with_scope(expression, self.context, scope)
    }

    fn eval_boolean(&self, expression: &ast::Expression, scope: &str) -> Option<bool> {
        try_eval_const_boolean_with_scope(expression, self.context, scope)
    }
}

fn infer_dims_via_eval_ast(
    expr: &ast::Expression,
    ctx: &Context,
    scope: &str,
) -> Option<Vec<usize>> {
    rumoca_eval_ast::eval::infer_dimensions_from_binding_with_scope(
        expr,
        &FlattenDimensionContext { context: ctx },
        scope,
    )
}

/// Pre-evaluate structural equations (MLS §4.4.4).
///
/// Scans equations for simple assignments `var = expr` where `var` is a discrete
/// Boolean variable and `expr` depends only on parameters. If we can evaluate
/// the RHS at compile time, we add the result to the context for if-equation
/// branch selection.
///
/// This handles cases like LossyGear's `ideal = isEqual(lossTable, [0,1,1,0,0], eps)`
/// where `lossTable` is a parameter with a default value.
pub(crate) fn pre_evaluate_structural_equations(
    ctx: &mut Context,
    flat: &Model,
    overlay: &InstanceOverlay,
    tree: &ClassTree,
) -> Result<(), FlattenError> {
    let eval_ctx = build_structural_eval_context(ctx, flat, tree)?;

    // Scan all class instances for structural Boolean equations
    for (_def_id, class_data) in &overlay.classes {
        let prefix = &class_data.qualified_name;
        for eq_entry in &class_data.equations {
            if let Some((var_name, bool_val)) =
                try_eval_structural_equation(&eq_entry.equation, prefix, ctx, &eval_ctx)?
            {
                #[cfg(feature = "tracing")]
                tracing::debug!(
                    var = %var_name,
                    value = bool_val,
                    "pre-evaluated structural Boolean equation"
                );
                ctx.boolean_parameter_values.insert(var_name, bool_val);
            }
        }
    }
    Ok(())
}

/// Build an evaluation context populated with known parameters, functions, constants,
/// and qualified component bindings from Flat.
pub(crate) fn build_structural_eval_context(
    ctx: &Context,
    flat: &Model,
    tree: &ClassTree,
) -> Result<rumoca_eval_flat::constant::EvalContext, FlattenError> {
    use rumoca_eval_flat::constant::{EvalContext, Value};

    let parameter_capacity = ctx.parameter_values.len()
        + ctx.real_parameter_values.len()
        + ctx.boolean_parameter_values.len();
    let mut eval_ctx = EvalContext::with_capacity(parameter_capacity, 0, ctx.functions.len() * 2);
    for (name, value) in &ctx.parameter_values {
        eval_ctx.add_parameter(name.clone(), Value::Integer(*value));
    }
    for (name, value) in &ctx.real_parameter_values {
        eval_ctx.add_parameter(name.clone(), Value::Real(*value));
    }
    for (name, value) in &ctx.boolean_parameter_values {
        eval_ctx.add_parameter(name.clone(), Value::Bool(*value));
    }
    for (name, value) in &ctx.aggregate_parameter_values {
        eval_ctx.add_parameter(name.clone(), value.clone());
    }
    for func in ctx.functions.values() {
        eval_ctx.add_function(func.clone());
    }

    resolve_constants_from_tree(tree, &mut eval_ctx)?;
    collect_component_binding_values(flat, &mut eval_ctx);

    Ok(eval_ctx)
}

/// Try to evaluate a simple equation as a structural Boolean assignment.
/// Returns `Some((qualified_var_name, bool_value))` if successful.
pub(crate) fn try_eval_structural_equation(
    equation: &rumoca_ir_ast::Equation,
    prefix: &QualifiedName,
    ctx: &Context,
    eval_ctx: &rumoca_eval_flat::constant::EvalContext,
) -> Result<Option<(String, bool)>, FlattenError> {
    let ast::Equation::Simple { lhs, rhs } = equation else {
        return Ok(None);
    };

    let ast::Expression::ComponentReference(cr) = lhs else {
        return Ok(None);
    };
    if cr.parts.len() != 1 || cr.parts[0].subs.is_some() {
        return Ok(None);
    }

    let var_name_part = cr.parts[0].ident.text.as_ref();
    let qualified_var = if prefix.is_empty() {
        var_name_part.to_string()
    } else {
        format!("{}.{}", prefix.to_flat_string(), var_name_part)
    };

    if ctx.boolean_parameter_values.contains_key(&qualified_var) {
        return Ok(None);
    }

    let flat_rhs = qualify_expression(rhs, prefix)?;
    let val = match rumoca_eval_flat::constant::eval_expr(&flat_rhs, eval_ctx) {
        Ok(v) => v,
        Err(_e) => {
            return Ok(None);
        }
    };
    let Some(bool_val) = val.as_bool() else {
        return Ok(None);
    };

    Ok(Some((qualified_var, bool_val)))
}

/// Collect function call names from an equation recursively.
/// Uses the ClassTree to resolve def_ids to fully qualified names.
pub(crate) fn collect_function_calls_from_equation(
    eq: &rumoca_ir_ast::Equation,
    calls: &mut crate::functions::FunctionRequests,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) {
    match eq {
        ast::Equation::Simple { lhs, rhs } => {
            collect_function_calls_from_expression(lhs, calls, tree, class_index);
            collect_function_calls_from_expression(rhs, calls, tree, class_index);
        }
        ast::Equation::For { indices, equations } => {
            for idx in indices {
                collect_function_calls_from_expression(&idx.range, calls, tree, class_index);
            }
            for inner_eq in equations {
                collect_function_calls_from_equation(inner_eq, calls, tree, class_index);
            }
        }
        ast::Equation::If {
            cond_blocks,
            else_block,
        } => {
            for block in cond_blocks {
                collect_function_calls_from_expression(&block.cond, calls, tree, class_index);
                for inner_eq in &block.eqs {
                    collect_function_calls_from_equation(inner_eq, calls, tree, class_index);
                }
            }
            if let Some(else_eqs) = else_block {
                for inner_eq in else_eqs {
                    collect_function_calls_from_equation(inner_eq, calls, tree, class_index);
                }
            }
        }
        ast::Equation::When(blocks) => {
            for block in blocks {
                collect_function_calls_from_expression(&block.cond, calls, tree, class_index);
                for inner_eq in &block.eqs {
                    collect_function_calls_from_equation(inner_eq, calls, tree, class_index);
                }
            }
        }
        ast::Equation::Connect { lhs, rhs } => {
            // Component references in connect don't contain function calls
            let _ = (lhs, rhs);
        }
        ast::Equation::FunctionCall { comp, args, .. } => {
            calls.insert(resolve_function_request(comp, tree, class_index));
            for arg in args {
                collect_function_calls_from_expression(arg, calls, tree, class_index);
            }
        }
        ast::Equation::Assert {
            condition,
            message,
            level,
        } => {
            collect_function_calls_from_expression(condition, calls, tree, class_index);
            collect_function_calls_from_expression(message, calls, tree, class_index);
            if let Some(level) = level {
                collect_function_calls_from_expression(level, calls, tree, class_index);
            }
        }
        ast::Equation::Empty => {}
    }
}

fn resolve_function_request(
    comp: &rumoca_ir_ast::ComponentReference,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) -> crate::functions::FunctionRequest {
    crate::functions::FunctionRequest::from_resolved_ast_reference(
        resolve_function_name(comp, tree, class_index),
        comp,
    )
}

/// Collect function call names from an expression recursively.
/// Uses the ClassTree to resolve def_ids to fully qualified names.
pub(crate) fn collect_function_calls_from_expression(
    expr: &ast::Expression,
    calls: &mut crate::functions::FunctionRequests,
    tree: &ClassTree,
    class_index: &rumoca_ir_ast::ClassDefIndex<'_>,
) {
    use rumoca_ir_ast::visitor::Visitor;
    use std::ops::ControlFlow;

    struct FunctionCallCollector<'a, 'tree> {
        calls: &'a mut crate::functions::FunctionRequests,
        tree: &'tree ClassTree,
        class_index: &'tree rumoca_ir_ast::ClassDefIndex<'tree>,
    }

    impl Visitor for FunctionCallCollector<'_, '_> {
        fn visit_expr_function_call(
            &mut self,
            comp: &ast::ComponentReference,
            args: &[ast::Expression],
        ) -> ControlFlow<()> {
            self.calls
                .insert(resolve_function_request(comp, self.tree, self.class_index));
            self.visit_each(args, Self::visit_expression)
        }
    }

    let mut collector = FunctionCallCollector {
        calls,
        tree,
        class_index,
    };
    let _ = collector.visit_expression(expr);
}

#[cfg(test)]
mod constant_folding_tests;

#[cfg(test)]
mod lookup_scope_tests;
