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
    for ext_mod in &ext.modifications {
        if !ext_mod.redeclare {
            record_extends_modification(tree, class_index, prefix, ext_mod, resolve_context, ctx);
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
    for ext_mod in &ext.modifications {
        let outer_modified = matches!(
            &ext_mod.expr,
            ast::Expression::Modification { target, .. }
                if modified_by_outer_clause(
                    &ctx.modified_constant_keys,
                    &make_prefixed_name(prefix, &target.to_string()),
                )
        );
        if !ext_mod.redeclare && !outer_modified {
            record_extends_modification(tree, class_index, prefix, ext_mod, resolve_context, ctx);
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

/// Record one extends modification in `prefix`.
fn record_extends_modification(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    ext_mod: &rumoca_ir_ast::ExtendModification,
    resolve_context: &str,
    ctx: &mut Context,
) {
    // MLS 3.7 §7.2: the modification gives the inherited declaration its
    // value in `prefix`, the package that extends with it (FLAT-C02).
    if let Some((def_id, value)) = extract_extends_modification_expr(
        tree,
        class_index,
        prefix,
        &ext_mod.expr,
        resolve_context,
        ctx,
    ) && let ast::Expression::Modification { target, .. } = &ext_mod.expr
    {
        let full_name = make_prefixed_name(prefix, &target.to_string());
        ctx.record_constant_value(&full_name, def_id, value);
    }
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
        return target
            .target_def_id()
            .zip(try_eval_const_flat_expr_with_scope(
                &qualified_value,
                ctx,
                prefix,
            ));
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
    use super::modified_by_outer_clause;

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
