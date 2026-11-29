//! Constants an extends clause gives: the walk of a package's extends chain,
//! each clause's modifications, and the packages a clause redeclares.

use super::*;

/// Recursively extract constants from an extends chain, using a prefix alias.
/// Uses scope-based resolution for relative extends names.
pub(crate) fn extract_extends_chain_constants(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    alias: &str,
    (owner, base_name): (&ast::ClassDef, &str),
    resolve_context: &str,
    ctx: &mut Context,
) {
    // MLS §7.1: the package whose extends clause starts the chain inherits
    // every constant the chain declares, and their bindings name its members.
    let exposing_package = owner
        .def_id
        .filter(|_| owner.class_type == rumoca_core::ClassType::Package)
        .and_then(|package| Some((class_index.qualified_name(package)?, package)));
    let mut walk = ExtendsChainWalk {
        visited: std::collections::HashSet::new(),
        exposing_package,
    };
    extract_extends_chain_constants_inner(
        tree,
        class_index,
        alias,
        base_name,
        resolve_context,
        ctx,
        &mut walk,
    );
}

/// The state of one extends-chain walk: the classes already visited and the
/// package that inherits their constants.
pub(crate) struct ExtendsChainWalk<'a> {
    visited: std::collections::HashSet<String>,
    exposing_package: Option<(&'a str, rumoca_core::DefId)>,
}

pub(crate) fn extract_extends_chain_constants_inner(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    alias: &str,
    base_name: &str,
    resolve_context: &str,
    ctx: &mut Context,
    walk: &mut ExtendsChainWalk<'_>,
) {
    let (base_class, resolved_qname) =
        resolve_class_in_scope_indexed(class_index, base_name, resolve_context);
    let Some(base_class) = base_class else {
        return;
    };
    let qname = resolved_qname.unwrap_or_else(|| base_name.to_string());
    if !walk.visited.insert(qname.clone()) {
        return;
    }
    extract_scoped_constants_from_class_with_prefix(
        class_index,
        alias,
        base_class,
        ctx,
        walk.exposing_package
            .map(|exposing_package| FunctionCanonicalScope {
                tree,
                class_index,
                source_scope: exposing_package.0,
                exposing_package: Some(exposing_package),
            }),
    );
    for ext in &base_class.extends {
        extract_inner_extends_modification_constants(tree, class_index, alias, ext, &qname, ctx);
        if let Some(base_qname) =
            resolve_extends_base_qname(class_index, &ext.base_name.to_string(), &qname)
            && base_qname != alias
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
        extract_extends_chain_constants_inner(
            tree,
            class_index,
            alias,
            &ext.base_name.to_string(),
            &qname,
            ctx,
            walk,
        );
    }
}

/// Extract constant-affecting extends modifiers into the flatten context.
///
/// MLS §7.2/§7.3: extends modifiers override inherited constants and must be
/// applied before evaluating dependent constants such as nS/nX/nXi.
pub(crate) fn extract_extends_modification_constants(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    ext: &rumoca_ir_ast::Extend,
    resolve_context: &str,
    ctx: &mut Context,
) {
    for ext_mod in ext
        .modifications
        .iter()
        .filter(|ext_mod| !ext_mod.redeclare)
    {
        for expr in value_modifications(class_index, &ext_mod.expr) {
            record_extends_modification(tree, class_index, prefix, &expr, resolve_context, ctx);
        }
    }
}

/// The modifications of an extends clause an outer clause's chain reaches, in
/// `prefix`, the package that outer clause extends from.
///
/// MLS 3.7 §7.2.4: the outer modification wins. The outer clause's
/// modifications are recorded before its chain is walked, so a constant one
/// of them modified in `prefix`, or a field of a record one of them modified
/// whole, keeps that value; this inner clause only gives the constants no
/// outer clause modified.
fn extract_inner_extends_modification_constants(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    ext: &rumoca_ir_ast::Extend,
    resolve_context: &str,
    ctx: &mut Context,
) {
    for ext_mod in ext
        .modifications
        .iter()
        .filter(|ext_mod| !ext_mod.redeclare)
    {
        for expr in value_modifications(class_index, &ext_mod.expr) {
            let outer_modified = matches!(
                &expr,
                ast::Expression::Modification { target, .. }
                    if modified_by_outer_clause(
                        &ctx.modified_constant_keys,
                        &make_prefixed_name(prefix, &target.to_string()),
                    )
            );
            if !outer_modified {
                record_extends_modification(tree, class_index, prefix, &expr, resolve_context, ctx);
            }
        }
    }
}

/// Whether an outer clause modified `key`, or a record or array `key` is a
/// field or element of: a whole modification `data = Air` covers `data.MM`
/// and `data[1].x`.
fn modified_by_outer_clause(modified: &rustc_hash::FxHashSet<String>, key: &str) -> bool {
    modified.contains(key)
        || key
            .match_indices(['.', '['])
            .any(|(end, _)| modified.contains(&key[..end]))
}

/// An extends modification as the value modifications it makes (MLS 3.7
/// §7.2): `data = Air` is itself, and a class modification of a component,
/// `data(MM = 5)`, modifies that component's fields, so it is `data.MM = 5`.
/// A class modification of a class (`Temperature(min = 0)` on a type) gives
/// no constant a value and makes none.
fn value_modifications(
    class_index: &ast::ClassDefIndex<'_>,
    expr: &ast::Expression,
) -> Vec<ast::Expression> {
    let mut values = Vec::new();
    push_value_modifications(class_index, expr, &mut values);
    values
}

fn push_value_modifications(
    class_index: &ast::ClassDefIndex<'_>,
    expr: &ast::Expression,
    values: &mut Vec<ast::Expression>,
) {
    match expr {
        ast::Expression::Modification { .. } => values.push(expr.clone()),
        ast::Expression::ClassModification {
            target,
            modifications,
            ..
        // A target Resolve left without a declaration (a bare `final` target,
        // for one) names no component whose fields could be modified.
        } if target
            .target_def_id()
            .is_some_and(|def_id| class_index.get(def_id).is_none()) =>
        {
            for field in modifications {
                match field {
                    ast::Expression::Modification {
                        target: field_target,
                        value,
                        span,
                    } => values.push(ast::Expression::Modification {
                        target: field_of(target, field_target),
                        value: value.clone(),
                        span: *span,
                    }),
                    ast::Expression::ClassModification {
                        target: field_target,
                        ..
                    } => {
                        let nested = retargeted(field, field_of(target, field_target));
                        push_value_modifications(class_index, &nested, values);
                    }
                    _ => {}
                }
            }
        }
        _ => {}
    }
}

/// The class modification `modification` with its target replaced by `target`
/// (`i(x = 9)` inside `wrap(...)` as `wrap.i(x = 9)`).
fn retargeted(modification: &ast::Expression, target: ast::ComponentReference) -> ast::Expression {
    let mut modification = modification.clone();
    if let ast::Expression::ClassModification { target: old, .. } = &mut modification {
        *old = target;
    }
    modification
}

/// The reference to `field` of the component `component` refers to.
fn field_of(
    component: &ast::ComponentReference,
    field: &ast::ComponentReference,
) -> ast::ComponentReference {
    let mut joined = component.clone();
    joined.parts.extend(field.parts.iter().cloned());
    joined.qualified_display_name = None;
    joined
}

/// Record one value modification of an extends clause in `prefix`.
fn record_extends_modification(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    expr: &ast::Expression,
    resolve_context: &str,
    ctx: &mut Context,
) {
    // MLS 3.7 §7.2: the modification gives the inherited declaration its
    // value in `prefix`, the package that extends with it (FLAT-C02).
    if let Some((def_id, value)) =
        extract_extends_modification_value(tree, class_index, prefix, expr, resolve_context, ctx)
        && let ast::Expression::Modification { target, .. } = expr
    {
        let full_name = make_prefixed_name(prefix, &target.to_string());
        if target.parts.len() > 1 {
            ctx.extends_field_values
                .insert(full_name.clone(), (value.clone(), expr.span()));
        }
        if let Some(def_id) = def_id {
            let is_record = declaration_component(ctx, class_index, def_id)
                .is_some_and(|component| component_type_is_record(component, class_index));
            let value = if is_record {
                let at = RecordScope {
                    class_index,
                    scope: resolve_context,
                };
                merge_modified_fields(ctx, at, &full_name, value)
            } else {
                value
            };
            ctx.record_constant_value(&full_name, def_id, value);
        }
    }
}

/// The whole value of the record constant `full_name` given `value`, with
/// the fields an extends modification gave values replaced (MLS 3.7 §7.2):
/// `B`'s `data = Gas` under `extends B(data(MM = 5))` is
/// `Data(MM = 5, c = Gas.c)`. Its field reads take the same values from
/// `extends_field_values`, so a field read and a whole read of the record
/// agree. A field value that cannot be applied to the record's value is
/// refused (EF037) rather than leaving the two reads disagreeing.
pub(crate) fn merge_modified_fields(
    ctx: &mut Context,
    at: RecordScope<'_, '_>,
    full_name: &str,
    value: rumoca_core::Expression,
) -> rumoca_core::Expression {
    match with_modified_fields(ctx, at, full_name, value.clone()) {
        Ok(merged) => {
            // A read by name (`data` in a model of the package) takes the
            // merged record too, not the alias or default it was built from.
            if !merged.semantically_eq_ignoring_spans(&value) {
                ctx.constant_values
                    .insert(full_name.to_string(), merged.clone());
            }
            merged
        }
        Err(refusal) => {
            ctx.refuse_record_modification(refusal);
            value
        }
    }
}

/// The merge itself, for [`merge_modified_fields`].
fn with_modified_fields(
    ctx: &mut Context,
    at: RecordScope<'_, '_>,
    full_name: &str,
    value: rumoca_core::Expression,
) -> Result<rumoca_core::Expression, FlattenError> {
    let mut fields = ctx
        .extends_field_values
        .iter()
        .filter_map(|(key, (field, span))| {
            let path = key.strip_prefix(full_name)?.strip_prefix('.')?;
            Some((key.clone(), path.to_string(), field.clone(), *span))
        })
        .collect::<Vec<_>>();
    if fields.is_empty() {
        return Ok(value);
    }
    fields.sort_by(|a, b| a.0.cmp(&b.0));
    let refuse = |key: &str, span, reason: &str| {
        FlattenError::unapplied_record_modification(key, full_name, reason, span)
    };
    let mut record =
        record_constructor_value(ctx, at, value, &mut Vec::new()).map_err(|reason| {
            let (key, _, _, span) = &fields[0];
            refuse(key, *span, &reason)
        })?;
    for (key, path, field, span) in fields {
        record = replace_record_field(ctx, at, record, &path, field)
            .map_err(|reason| refuse(&key, span, &reason))?;
    }
    Ok(record)
}

/// Where a record value is read: the tree and the scope its names resolve in.
#[derive(Clone, Copy)]
pub(crate) struct RecordScope<'a, 'tree> {
    pub(crate) class_index: &'a ast::ClassDefIndex<'tree>,
    pub(crate) scope: &'a str,
}

/// `value` as a record constructor call, following references to record
/// constants (`followed` holds the ones already followed, so a cycle of
/// bindings is refused rather than followed forever). `Err` says why the
/// value has no constructor.
fn record_constructor_value(
    ctx: &mut Context,
    at: RecordScope<'_, '_>,
    value: rumoca_core::Expression,
    followed: &mut Vec<String>,
) -> Result<rumoca_core::Expression, String> {
    match value {
        rumoca_core::Expression::FunctionCall {
            is_constructor: true,
            ..
        } => Ok(value),
        rumoca_core::Expression::VarRef { ref name, .. } => {
            let reference = name.as_str().to_string();
            if followed.contains(&reference) {
                followed.push(reference);
                return Err(format!("its binding is cyclic ({})", followed.join(" -> ")));
            }
            followed.push(reference.clone());
            let bound = lookup_constant_expr_with_scope(&reference, at.scope, &ctx.constant_values)
                .filter(|bound| !bound.semantically_eq_ignoring_spans(&value))
                .or_else(|| declared_record_constructor(ctx, at, name.target_def_id()?))
                .ok_or_else(|| format!("`{reference}` has no record constructor value"))?;
            record_constructor_value(ctx, at, bound, followed)
        }
        rumoca_core::Expression::FunctionCall {
            name, args, span, ..
        } => positional_record_constructor(at, name, args, span),
        _ => Err("its value is not a record constructor".to_string()),
    }
}

/// A call of a record's constructor with positional arguments (`Data(2, 20)`,
/// MLS 3.7 §12.6) as the named form the merge works on: the arguments bind the
/// record's fields in declaration order. A record that extends another, or has
/// constant fields, takes its field order from flattening, so it is refused
/// here rather than guessed.
fn positional_record_constructor(
    at: RecordScope<'_, '_>,
    name: rumoca_core::Reference,
    args: Vec<rumoca_core::Expression>,
    span: rumoca_core::Span,
) -> Result<rumoca_core::Expression, String> {
    let record = name
        .target_def_id()
        .and_then(|class| at.class_index.get(class))
        .filter(|class| class.class_type == rumoca_core::ClassType::Record)
        .ok_or_else(|| "its value is not a record constructor".to_string())?;
    if !record.extends.is_empty() {
        return Err(format!(
            "positional arguments of `{}`, a record that extends another, are not mapped to its fields",
            name.as_str()
        ));
    }
    let fields = record.components.values().collect::<Vec<_>>();
    if fields
        .iter()
        .any(|field| matches!(field.variability, rumoca_core::Variability::Constant(_)))
        || args.len() > fields.len()
    {
        return Err(format!(
            "positional arguments of `{}` are not mapped to its fields",
            name.as_str()
        ));
    }
    let named = args
        .into_iter()
        .zip(fields)
        .map(|(value, field)| rumoca_core::Expression::FunctionCall {
            name: rumoca_core::Reference::generated(format!("__rumoca_named_arg__.{}", field.name)),
            args: vec![value],
            is_constructor: true,
            span,
        })
        .collect();
    Ok(rumoca_core::Expression::FunctionCall {
        name,
        args: named,
        is_constructor: true,
        span,
    })
}

/// The component the declaration `declaration` names, from the class that
/// declares it.
pub(crate) fn declaration_component<'tree>(
    ctx: &Context,
    class_index: &ast::ClassDefIndex<'tree>,
    declaration: rumoca_core::DefId,
) -> Option<&'tree ast::Component> {
    let qualified = ctx.target_def_names.get(&declaration)?;
    let (owner, _) = crate::path_utils::scope_split(qualified)?;
    class_index
        .get_by_qualified_name(owner)?
        .components
        .values()
        .find(|component| component.def_id == Some(declaration))
}

/// The constructor the record constant `declaration` is declared with: its
/// binding, or its modifiers (`constant Data Gas(MM = 2, c = 20)` is
/// `Data(MM = 2, c = 20)`, MLS 3.7 §7.2). Built from the declaration itself,
/// since a chain walk can reach it before its own package records it.
fn declared_record_constructor(
    ctx: &mut Context,
    at: RecordScope<'_, '_>,
    declaration: rumoca_core::DefId,
) -> Option<rumoca_core::Expression> {
    let component = declaration_component(ctx, at.class_index, declaration)?;
    let qualified = ctx.target_def_names.get(&declaration)?.clone();
    let (owner, _) = crate::path_utils::scope_split(&qualified)?;
    let synthesized;
    let expr = match component.binding.as_ref() {
        Some(binding) => binding,
        None => {
            synthesized = crate::record_constant_arrays::synthesize_component_modification_binding(
                component,
                at.class_index,
            )?;
            &synthesized
        }
    };
    // A positional binding (`Data(2, 20)`) is lowered as it is written;
    // `record_constructor_value` maps its arguments to the fields.
    try_extract_named_record_constructor_constant(expr, ctx, owner, &qualified)
        .or_else(|| try_eval_const_flat_expr_with_scope(expr, ctx, owner))
}

/// `record` with the field at `path` (`MM`, or `inner.x` through a nested
/// record) replaced by `field`; `Err` says why it cannot be.
fn replace_record_field(
    ctx: &mut Context,
    at: RecordScope<'_, '_>,
    record: rumoca_core::Expression,
    path: &str,
    field: rumoca_core::Expression,
) -> Result<rumoca_core::Expression, String> {
    let (name, rest) =
        crate::path_utils::root_split(path).map_or((path, None), |(a, b)| (a, Some(b)));
    let rumoca_core::Expression::FunctionCall {
        name: constructor,
        mut args,
        is_constructor: true,
        span,
    } = record
    else {
        return Err("its value is not a record constructor".to_string());
    };
    let named = format!("__rumoca_named_arg__.{name}");
    let arg = args
        .iter_mut()
        .find_map(|arg| match arg {
            rumoca_core::Expression::FunctionCall { name, args, .. }
                if name.as_str() == named && args.len() == 1 =>
            {
                Some(&mut args[0])
            }
            _ => None,
        })
        .ok_or_else(|| {
            format!(
                "its constructor `{}` has no named argument `{name}`",
                constructor.as_str()
            )
        })?;
    *arg = match rest {
        None => field,
        Some(rest) => {
            let inner = record_constructor_value(ctx, at, arg.clone(), &mut Vec::new())?;
            replace_record_field(ctx, at, inner, rest, field)?
        }
    };
    Ok(rumoca_core::Expression::FunctionCall {
        name: constructor,
        args,
        is_constructor: true,
        span,
    })
}

/// Apply `redeclare package Alias = SomePackage` extends modifiers by injecting
/// constants from the redeclared package into the current scope.
pub(crate) fn extract_extends_redeclare_package_constants(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    ext: &rumoca_ir_ast::Extend,
    resolve_context: &str,
    ctx: &mut Context,
) {
    for ext_mod in &ext.modifications {
        if !ext_mod.redeclare {
            continue;
        }
        let ast::Expression::Modification { target, value, .. } = &ext_mod.expr else {
            continue;
        };
        if target.parts.len() != 1 {
            continue;
        }

        let alias_name = target.parts[0].ident.text.as_ref();
        if !alias_name.starts_with(char::is_uppercase) {
            continue;
        }

        let package_name = match value.as_ref() {
            ast::Expression::ClassModification { target, .. } => target.to_string(),
            ast::Expression::ComponentReference(cr) => cr.to_string(),
            _ => continue,
        };

        let package_class =
            resolve_class_in_scope_indexed(class_index, &package_name, resolve_context)
                .0
                .or_else(|| class_index.get_by_qualified_name(&package_name));
        let Some(package_class) = package_class else {
            continue;
        };
        if !matches!(package_class.class_type, rumoca_core::ClassType::Package) {
            continue;
        }

        let alias_scope = make_prefixed_name(prefix, alias_name);
        extract_constants_from_class_with_prefix(class_index, &alias_scope, package_class, ctx);
        extract_constants_from_class_with_prefix(class_index, prefix, package_class, ctx);

        for pkg_ext in &package_class.extends {
            extract_extends_modification_constants(
                tree,
                class_index,
                &alias_scope,
                pkg_ext,
                resolve_context,
                ctx,
            );
            extract_extends_chain_constants(
                tree,
                class_index,
                &alias_scope,
                (package_class, &pkg_ext.base_name.to_string()),
                resolve_context,
                ctx,
            );

            extract_extends_modification_constants(
                tree,
                class_index,
                prefix,
                pkg_ext,
                resolve_context,
                ctx,
            );
            extract_extends_chain_constants(
                tree,
                class_index,
                prefix,
                (package_class, &pkg_ext.base_name.to_string()),
                resolve_context,
                ctx,
            );
        }
    }
}

/// Walk an extends-modification expression and record scalar/dimension overrides.
pub(crate) fn extract_extends_modification_expr(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    expr: &ast::Expression,
    resolve_context: &str,
    ctx: &mut Context,
) -> Option<(rumoca_core::DefId, rumoca_core::Expression)> {
    let (def_id, value) =
        extract_extends_modification_value(tree, class_index, prefix, expr, resolve_context, ctx)?;
    Some((def_id?, value))
}

/// [`extract_extends_modification_expr`], with the value also when the target
/// carries no declaration of its own: a field of a record constant
/// (`data.MM`), whose value the record's whole value is built with.
fn extract_extends_modification_value(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    expr: &ast::Expression,
    resolve_context: &str,
    ctx: &mut Context,
) -> Option<(Option<rumoca_core::DefId>, rumoca_core::Expression)> {
    if let ast::Expression::Modification { target, value, .. } = expr {
        let target_name = target.to_string();
        let full_name = make_prefixed_name(prefix, &target_name);
        let mut imports = crate::qualify::ImportMap::default();
        crate::qualify::collect_lexical_package_aliases(
            tree,
            class_index,
            resolve_context,
            &mut imports,
        );
        let qualified_value = crate::qualify::qualify_expression_with_imports(
            value,
            &ast::QualifiedName::new(),
            crate::qualify::QualifyOptions::default(),
            &imports,
        );
        let alias_ref = constant_reference_name(&qualified_value);
        // MLS §7.2: extends modifiers override inherited declarations.
        // Preserve explicitly modified keys from later default-constant extraction.
        ctx.modified_constant_keys.insert(full_name.clone());
        extract_extends_numeric_modification(
            ctx,
            prefix,
            &target_name,
            &full_name,
            &qualified_value,
        );
        extract_extends_constant_modification(
            ctx,
            prefix,
            &target_name,
            &full_name,
            &qualified_value,
        );
        extract_extends_shape_and_alias_modification(
            ctx,
            prefix,
            &target_name,
            &full_name,
            &qualified_value,
            alias_ref,
        );
        return try_eval_const_flat_expr_with_scope(&qualified_value, ctx, prefix)
            .map(|value| (target.target_def_id(), value));
    }
    None
}

pub(crate) fn extract_class_occurrence_modifiers(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    class_name: &str,
    owner: rumoca_core::InstanceId,
    ctx: &mut Context,
) {
    let classes = collect_ancestor_classes_with_index(tree, class_index, class_name);
    for class in classes.into_iter().rev() {
        let resolve_context = class
            .def_id
            .and_then(|def_id| tree.def_map.get(&def_id))
            .map_or(class_name, String::as_str);
        for modification in class
            .extends
            .iter()
            .flat_map(|extend| &extend.modifications)
            .filter(|modification| !modification.redeclare)
        {
            if let Some((declaration, value)) = extract_extends_modification_expr(
                tree,
                class_index,
                prefix,
                &modification.expr,
                resolve_context,
                ctx,
            ) {
                ctx.constant_values_by_occurrence
                    .insert(ConstantOccurrenceId::new(owner, declaration), value);
            }
        }
    }
}

fn extract_extends_numeric_modification(
    ctx: &mut Context,
    prefix: &str,
    target_name: &str,
    full_name: &str,
    qualified_value: &ast::Expression,
) {
    if let Some(val) = try_eval_const_integer_with_scope(qualified_value, ctx, prefix) {
        insert_with_prefix(
            &mut ctx.parameter_values,
            prefix,
            target_name,
            full_name,
            val,
        );
    }
    if let Some(val) = try_eval_const_boolean_with_scope(qualified_value, ctx, prefix) {
        insert_with_prefix(
            &mut ctx.boolean_parameter_values,
            prefix,
            target_name,
            full_name,
            val,
        );
    }
    if let Some(val) = try_eval_const_real_with_scope(qualified_value, ctx, prefix)
        && val.is_finite()
    {
        insert_with_prefix(
            &mut ctx.real_parameter_values,
            prefix,
            target_name,
            full_name,
            val,
        );
    }
}

fn extract_extends_constant_modification(
    ctx: &mut Context,
    prefix: &str,
    target_name: &str,
    full_name: &str,
    qualified_value: &ast::Expression,
) {
    if let Some(val) = try_eval_const_flat_expr_with_scope(qualified_value, ctx, prefix) {
        insert_with_prefix(
            &mut ctx.constant_values,
            prefix,
            target_name,
            full_name,
            val,
        );
    } else if let Some(val) =
        try_extract_record_array_constructor_constant(qualified_value, ctx, prefix, full_name)
    {
        insert_with_prefix(
            &mut ctx.constant_values,
            prefix,
            target_name,
            full_name,
            val,
        );
    } else if let Some(val) =
        try_extract_named_record_constructor_constant(qualified_value, ctx, prefix, full_name)
    {
        insert_with_prefix(
            &mut ctx.constant_values,
            prefix,
            target_name,
            full_name,
            val,
        );
    } else if let ast::Expression::ComponentReference(_) = qualified_value
        && let Ok(symbolic) = crate::ast_lower::expression_from_ast_with_intrinsics(
            qualified_value,
            ctx.predefined_intrinsics,
        )
    {
        insert_with_prefix(
            &mut ctx.constant_values,
            prefix,
            target_name,
            full_name,
            symbolic,
        );
    }
}

fn extract_extends_shape_and_alias_modification(
    ctx: &mut Context,
    prefix: &str,
    target_name: &str,
    full_name: &str,
    qualified_value: &ast::Expression,
    alias_ref: Option<String>,
) {
    if let Some(val) = try_eval_const_enum_with_scope(qualified_value, ctx, prefix) {
        insert_with_prefix(
            &mut ctx.enum_parameter_values,
            prefix,
            target_name,
            full_name,
            val,
        );
    }
    if let Some(dims) = infer_dims_from_expr(qualified_value, ctx, prefix) {
        insert_with_prefix(
            &mut ctx.array_dimensions,
            prefix,
            target_name,
            full_name,
            dims,
        );
    }
    if let Some(alias_name) = alias_ref {
        materialize_record_constant_alias_fields(ctx, prefix, target_name, full_name, &alias_name);
    }
}

#[cfg(test)]
mod tests {
    use super::{RecordScope, modified_by_outer_clause, replace_record_field};
    use crate::pipeline::Context;

    fn real(value: f64) -> rumoca_core::Expression {
        rumoca_core::Expression::Literal {
            value: rumoca_core::Literal::Real(value),
            span: rumoca_core::Span::DUMMY,
        }
    }

    /// `constructor(field = value, ...)`, as lowering spells a record value.
    fn record(
        constructor: &str,
        fields: Vec<(&str, rumoca_core::Expression)>,
    ) -> rumoca_core::Expression {
        let args = fields
            .into_iter()
            .map(|(field, value)| rumoca_core::Expression::FunctionCall {
                name: rumoca_core::Reference::new(format!("__rumoca_named_arg__.{field}")),
                args: vec![value],
                is_constructor: true,
                span: rumoca_core::Span::DUMMY,
            })
            .collect();
        rumoca_core::Expression::FunctionCall {
            name: rumoca_core::Reference::new(constructor),
            args,
            is_constructor: true,
            span: rumoca_core::Span::DUMMY,
        }
    }

    /// A field of a nested record (`wrap(i(x = 9))`) replaces that field of
    /// the inner record and keeps every other field; a path the record does
    /// not have leaves no value to use.
    #[test]
    fn a_nested_field_modification_rebuilds_the_inner_record() {
        let tree = rumoca_ir_ast::ClassTree::default();
        let class_index = rumoca_ir_ast::ClassDefIndex::from_tree(&tree);
        let at = RecordScope {
            class_index: &class_index,
            scope: "",
        };
        let mut ctx = Context::new();
        let wrap = |x| {
            record(
                "Wrap",
                vec![
                    ("a", real(1.0)),
                    ("i", record("Inner", vec![("x", real(x)), ("y", real(3.0))])),
                ],
            )
        };
        let replaced = replace_record_field(&mut ctx, at, wrap(2.0), "i.x", real(9.0))
            .expect("the record has the field");
        assert!(replaced.semantically_eq_ignoring_spans(&wrap(9.0)));
        assert!(replace_record_field(&mut ctx, at, wrap(2.0), "i.z", real(9.0)).is_err());
        assert!(replace_record_field(&mut ctx, at, wrap(2.0), "b", real(9.0)).is_err());
    }

    #[test]
    fn an_outer_whole_record_modification_covers_its_fields_only() {
        let modified = ["D.data".to_string()].into_iter().collect();
        assert!(modified_by_outer_clause(&modified, "D.data"));
        assert!(modified_by_outer_clause(&modified, "D.data.MM"));
        assert!(modified_by_outer_clause(&modified, "D.data.inner.x"));
        assert!(modified_by_outer_clause(&modified, "D.data[1].x"));
        assert!(!modified_by_outer_clause(&modified, "D.database"));
        assert!(!modified_by_outer_clause(&modified, "D.datas[1]"));
        assert!(!modified_by_outer_clause(&modified, "D"));
        assert!(!modified_by_outer_clause(&modified, "E.data.MM"));
    }
}
