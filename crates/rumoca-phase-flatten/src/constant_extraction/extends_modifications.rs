//! Constants an extends clause gives: the walk of a package's extends chain,
//! each clause's modifications, and the packages a clause redeclares.

use super::*;

/// Recursively extract constants from an extends chain, using a prefix alias.
/// Uses scope-based resolution for relative extends names.
///
/// MLS 3.7 section 7.3: a package an inner clause of the chain redeclares
/// (`Mid extends Base(redeclare package Sub = SubB)`) is the one the chain's
/// constants read, unless a clause nearer `ext` redeclared it first.
pub(crate) fn extract_extends_chain_constants(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    alias: &str,
    (owner, ext): (&ast::ClassDef, &rumoca_ir_ast::Extend),
    resolve_context: &str,
    ctx: &mut Context,
) {
    let redeclared = redeclared_packages(ext)
        .map(|(alias_name, _)| alias_name.to_string())
        .collect();
    walk_extends_chain(
        tree,
        class_index,
        alias,
        (owner, &ext.base_name.to_string()),
        resolve_context,
        ctx,
        Some(redeclared),
    );
}

/// The chain walk of [`extract_extends_chain_constants`]. `redeclared` holds
/// the aliases a clause nearer the start redeclared; `None` walks a
/// redeclared package's own chain, whose clauses' redeclarations are not
/// applied.
fn walk_extends_chain(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    alias: &str,
    (owner, base_name): (&ast::ClassDef, &str),
    resolve_context: &str,
    ctx: &mut Context,
    redeclared: Option<std::collections::HashSet<String>>,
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
        redeclared,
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

/// The state of one extends-chain walk: the classes already visited, the
/// package that inherits their constants, and the package aliases a clause
/// already redeclared (`None` when redeclarations are not applied).
pub(crate) struct ExtendsChainWalk<'a> {
    visited: std::collections::HashSet<String>,
    exposing_package: Option<(&'a str, rumoca_core::DefId)>,
    redeclared: Option<std::collections::HashSet<String>>,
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
        if let Some(redeclared) = walk.redeclared.as_mut() {
            extract_inner_extends_redeclare_package_constants(
                tree,
                class_index,
                alias,
                (ext, &qname),
                redeclared,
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

/// The packages an inner clause `ext` of a chain redeclares, in `prefix`,
/// except the aliases a clause nearer the start of the chain redeclared
/// (`redeclared`, to which this clause's are added): the nearest
/// redeclaration wins (MLS 3.7 section 7.2.4).
fn extract_inner_extends_redeclare_package_constants(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    (ext, resolve_context): (&rumoca_ir_ast::Extend, &str),
    redeclared: &mut std::collections::HashSet<String>,
    ctx: &mut Context,
) {
    for (alias_name, package_name) in redeclared_packages(ext) {
        if redeclared.insert(alias_name.to_string()) {
            apply_redeclared_package_constants(
                tree,
                class_index,
                prefix,
                (alias_name, &package_name),
                resolve_context,
                ctx,
            );
        }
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
        let (values, refusals) = value_modifications(ctx, class_index, &ext_mod.expr);
        for refusal in refusals {
            ctx.refuse_constant(refusal);
        }
        for expr in values {
            record_extends_modification(
                tree,
                class_index,
                (prefix, ext.base_def_id),
                &expr,
                resolve_context,
                ctx,
            );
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
        let (values, refusals) = value_modifications(ctx, class_index, &ext_mod.expr);
        for refusal in refusals {
            ctx.refuse_constant(refusal);
        }
        for expr in values {
            let outer_modified = matches!(
                &expr,
                ast::Expression::Modification { target, .. }
                    if modified_by_outer_clause(
                        &ctx.modified_constant_keys,
                        &make_prefixed_name(prefix, &target.to_string()),
                    )
            );
            if !outer_modified {
                record_extends_modification(
                    tree,
                    class_index,
                    (prefix, ext.base_def_id),
                    &expr,
                    resolve_context,
                    ctx,
                );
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
/// A modification of a field that is itself a record recurses
/// (`wrap(i(x = 9))` is `wrap.i.x = 9`). The fields are found by name in the
/// record's type, since Resolve leaves a target nested in a modification
/// without a declaration of its own; a class modification of a field that is
/// not a record modifies its attributes (`x(start = 1)`) and gives no value.
/// A class modification of a class (`Temperature(min = 0)` on a type), or of
/// a target Resolve left without a declaration (a bare `final` target, for
/// one), gives no constant a value and makes none. A class modification of
/// a name the record has no field for, or of a multi-part target, is refused
/// (EF038) rather than dropped.
fn value_modifications(
    ctx: &Context,
    class_index: &ast::ClassDefIndex<'_>,
    expr: &ast::Expression,
) -> (Vec<ast::Expression>, Vec<FlattenError>) {
    let mut values = Vec::new();
    let mut refusals = Vec::new();
    match expr {
        ast::Expression::Modification { .. } => values.push(expr.clone()),
        ast::Expression::ClassModification {
            target,
            modifications,
            ..
        } => {
            if let Some(declaration) = target
                .target_def_id()
                .filter(|def_id| class_index.get(*def_id).is_none())
            {
                let record = declaration_component(ctx, class_index, declaration)
                    .and_then(|component| record_type(class_index, component));
                push_field_modifications(
                    class_index,
                    (target, record),
                    modifications,
                    &mut values,
                    &mut refusals,
                );
            }
        }
        _ => {}
    }
    (values, refusals)
}

/// The record class a component is declared with, if it is a record.
fn record_type<'tree>(
    class_index: &ast::ClassDefIndex<'tree>,
    component: &ast::Component,
) -> Option<&'tree ast::ClassDef> {
    component
        .type_def_id
        .and_then(|type_def_id| class_index.get(type_def_id))
        .filter(|class_def| class_def.class_type == rumoca_core::ClassType::Record)
}

/// The value modifications `modifications` of the component `target` make,
/// `record` its record type when known.
fn push_field_modifications(
    class_index: &ast::ClassDefIndex<'_>,
    (target, record): (&ast::ComponentReference, Option<&ast::ClassDef>),
    modifications: &[ast::Expression],
    values: &mut Vec<ast::Expression>,
    refusals: &mut Vec<FlattenError>,
) {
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
                modifications: field_modifications,
                ..
            } => {
                let Some(record) = record else {
                    continue;
                };
                let refuse = |reason: String| {
                    FlattenError::unapplied_record_modification(
                        field_of(target, field_target).to_string(),
                        target.to_string(),
                        reason,
                        field.span(),
                    )
                };
                let [name] = field_target.parts.as_slice() else {
                    refusals.push(refuse(format!(
                        "a multi-part target `{field_target}` in a modification of record `{}` is not applied",
                        record.name.text
                    )));
                    continue;
                };
                let inputs =
                    crate::functions::record_constructor_input_components(class_index, record);
                let Some((_, component)) = inputs
                    .into_iter()
                    .find(|(field, _)| *field == name.ident.text.as_ref())
                else {
                    refusals.push(refuse(format!(
                        "record `{}` has no field `{}`",
                        record.name.text, name.ident.text
                    )));
                    continue;
                };
                // A field that is not a record: its attributes are modified
                // (`x(start = 3)`), which gives no value.
                if let Some(field_record) = record_type(class_index, component) {
                    push_field_modifications(
                        class_index,
                        (&field_of(target, field_target), Some(field_record)),
                        field_modifications,
                        values,
                        refusals,
                    );
                }
            }
            _ => {}
        }
    }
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

/// Record one value modification of an extends clause of `base` in `prefix`.
fn record_extends_modification(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    (prefix, base): (&str, Option<rumoca_core::DefId>),
    expr: &ast::Expression,
    resolve_context: &str,
    ctx: &mut Context,
) {
    // MLS 3.7 §7.2: the modification gives the inherited declaration its
    // value in `prefix`, the package that extends with it (FLAT-C02).
    if let Some((def_id, value)) = extract_extends_modification_value(
        tree,
        class_index,
        (prefix, base),
        expr,
        resolve_context,
        prefix,
        ctx,
    ) && let ast::Expression::Modification { target, .. } = expr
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
            if let Some(id) = class_index.def_id_by_qualified_name(prefix)
                && let Some(package) = ctx
                    .package_modifiers
                    .get_mut(&crate::pipeline::PackageBinding::Package(id))
            {
                package.argument(def_id);
            }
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
/// refused (EF038) rather than leaving the two reads disagreeing.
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
            ctx.refuse_constant(refusal);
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
pub(crate) fn record_constructor_value(
    ctx: &mut Context,
    at: RecordScope<'_, '_>,
    value: rumoca_core::Expression,
    followed: &mut Vec<String>,
) -> Result<rumoca_core::Expression, String> {
    match value {
        rumoca_core::Expression::FunctionCall {
            name,
            mut args,
            is_constructor: true,
            span,
        } => {
            if let Some(inputs) = name
                .target_def_id()
                .and_then(|class| ctx.record_constructor_inputs.get(&class))
                .cloned()
            {
                complete_omitted_inputs(ctx, &name, &inputs, &mut args, span)?;
            }
            Ok(rumoca_core::Expression::FunctionCall {
                name,
                args,
                is_constructor: true,
                span,
            })
        }
        rumoca_core::Expression::VarRef { ref name, .. } => {
            let reference = name.as_str().to_string();
            if followed.contains(&reference) {
                followed.push(reference);
                return Err(format!("its binding is cyclic ({})", followed.join(" -> ")));
            }
            followed.push(reference.clone());
            let bound = lookup_with_scope(&reference, at.scope, &ctx.constant_values)
                .filter(|bound| !bound.semantically_eq_ignoring_spans(&value))
                .or_else(|| declared_record_constructor(ctx, at, name.target_def_id()?))
                .ok_or_else(|| format!("`{reference}` has no record constructor value"))?;
            record_constructor_value(ctx, at, bound, followed)
        }
        rumoca_core::Expression::FunctionCall {
            name, args, span, ..
        } => positional_record_constructor(ctx, name, args, span),
        _ => Err("its value is not a record constructor".to_string()),
    }
}

/// A call of a record's constructor with positional arguments (`Data(2, 20)`,
/// `Data(2, c = 20)`, MLS 3.7 §12.6) as the named form the merge works on.
/// The leading positional arguments bind the constructor's inputs in the
/// order the constructor itself is built with
/// (`Context::record_constructor_inputs`, from
/// [`crate::functions::record_constructor_input_components`]), extended
/// records included; named arguments stay as they are. A record with a
/// `final` or constant field is refused: such a field is not an input of the
/// constructor (MLS 3.7 §12.6) but is laid out as one, so an argument could
/// bind the wrong field.
pub(crate) fn positional_record_constructor(
    ctx: &mut Context,
    name: rumoca_core::Reference,
    args: Vec<rumoca_core::Expression>,
    span: rumoca_core::Span,
) -> Result<rumoca_core::Expression, String> {
    let inputs = name
        .target_def_id()
        .and_then(|class| ctx.record_constructor_inputs.get(&class))
        .cloned()
        .ok_or_else(|| "its value is not a record constructor".to_string())?;
    if let Some(input) = inputs.iter().find(|input| input.fixed) {
        return Err(format!(
            "positional arguments of `{}` are not mapped to its fields, since its field `{}` is final or constant",
            name.as_str(),
            input.name
        ));
    }
    let named_field = |arg: &rumoca_core::Expression| match arg {
        rumoca_core::Expression::FunctionCall { name, .. } => name
            .as_str()
            .strip_prefix("__rumoca_named_arg__.")
            .map(str::to_string),
        _ => None,
    };
    let positional = args
        .iter()
        .take_while(|arg| named_field(arg).is_none())
        .count();
    if positional > inputs.len()
        || args[positional..]
            .iter()
            .any(|arg| named_field(arg).is_none())
    {
        return Err(format!(
            "the arguments of `{}` do not match its fields",
            name.as_str()
        ));
    }
    let mut record = Vec::with_capacity(inputs.len());
    let mut args = args.into_iter();
    for (input, value) in inputs.iter().zip(args.by_ref().take(positional)) {
        record.push(named_argument(&input.name, value, span));
    }
    record.extend(args);
    complete_omitted_inputs(ctx, &name, &inputs, &mut record, span)?;
    Ok(rumoca_core::Expression::FunctionCall {
        name,
        args: record,
        is_constructor: true,
        span,
    })
}

/// `field = value` as the named-argument form a record constructor call carries.
fn named_argument(
    field: &str,
    value: rumoca_core::Expression,
    span: rumoca_core::Span,
) -> rumoca_core::Expression {
    rumoca_core::Expression::FunctionCall {
        name: rumoca_core::Reference::generated(format!("__rumoca_named_arg__.{field}")),
        args: vec![value],
        is_constructor: true,
        span,
    }
}

/// The field a named argument binds and its value.
fn named_argument_value(arg: &rumoca_core::Expression) -> Option<(&str, &rumoca_core::Expression)> {
    match arg {
        rumoca_core::Expression::FunctionCall { name, args, .. } => {
            let field = name.as_str().strip_prefix("__rumoca_named_arg__.")?;
            Some((field, args.first()?))
        }
        _ => None,
    }
}

/// Give each input of `inputs` that `record` (named arguments) does not bind
/// its declared default, in declaration order (MLS 3.7 §12.6). The default is
/// evaluated once, here, as in the record: its names resolve in the record's
/// scope, and a name of another field reads the value this call binds to it
/// (`y = 2*x`). An input whose default does not lower to a constant refuses
/// the call.
fn complete_omitted_inputs(
    ctx: &mut Context,
    name: &rumoca_core::Reference,
    inputs: &[crate::pipeline::RecordConstructorInput],
    record: &mut Vec<rumoca_core::Expression>,
    span: rumoca_core::Span,
) -> Result<(), String> {
    for input in inputs {
        if record
            .iter()
            .filter_map(named_argument_value)
            .any(|(field, _)| field == input.name)
        {
            continue;
        }
        // A declared default is evaluated at this call only, so a default that
        // reads another field always reads this call's value of it.
        let default = default_at_call(ctx, input, record).ok_or_else(|| {
            format!(
                "its field `{}` has no argument and no default that lowers to a constant in `{}`",
                input.name,
                name.as_str()
            )
        })?;
        record.push(named_argument(&input.name, default, span));
    }
    Ok(())
}

/// `input`'s declared default evaluated in its record's scope, with the fields
/// `record` binds visible under that scope for the one evaluation.
fn default_at_call(
    ctx: &mut Context,
    input: &crate::pipeline::RecordConstructorInput,
    record: &[rumoca_core::Expression],
) -> Option<rumoca_core::Expression> {
    let declared = input.declared_default.as_ref()?;
    let shadowed = record
        .iter()
        .filter_map(named_argument_value)
        .map(|(field, value)| {
            let key = format!("{}.{field}", input.scope);
            let previous = ctx.constant_values.insert(key.clone(), value.clone());
            (key, previous)
        })
        .collect::<Vec<_>>();
    let value = crate::pipeline::try_eval_const_flat_expr_with_scope(declared, ctx, &input.scope);
    for (key, previous) in shadowed.into_iter().rev() {
        match previous {
            Some(previous) => ctx.constant_values.insert(key, previous),
            None => ctx.constant_values.remove(&key),
        };
    }
    value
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
    // A binding with positional arguments (`Data(2, 20)`, `Data(2, c = 20)`) is
    // lowered as it is written, its positional arguments bound to the
    // constructor's inputs.
    try_extract_named_record_constructor_constant(expr, ctx, owner, &qualified)
        .or_else(|| {
            crate::pipeline::try_lower_positional_record_value(expr, ctx, owner, &qualified)
        })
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
    for (alias_name, package_name) in redeclared_packages(ext) {
        apply_redeclared_package_constants(
            tree,
            class_index,
            prefix,
            (alias_name, &package_name),
            resolve_context,
            ctx,
        );
    }
}

/// The package redeclarations of an extends clause: `(Alias, package name)`
/// for each `redeclare package Alias = SomePackage` modifier.
fn redeclared_packages(ext: &rumoca_ir_ast::Extend) -> impl Iterator<Item = (&str, String)> {
    ext.modifications
        .iter()
        .filter(|ext_mod| ext_mod.redeclare)
        .filter_map(|ext_mod| {
            let ast::Expression::Modification { target, value, .. } = &ext_mod.expr else {
                return None;
            };
            let [part] = target.parts.as_slice() else {
                return None;
            };
            let alias_name = part.ident.text.as_ref();
            if !alias_name.starts_with(char::is_uppercase) {
                return None;
            }
            let package_name = match value.as_ref() {
                ast::Expression::ClassModification { target, .. } => target.to_string(),
                ast::Expression::ComponentReference(cr) => cr.to_string(),
                _ => return None,
            };
            Some((alias_name, package_name))
        })
}

/// Inject the constants of the package `package_name` that a clause
/// redeclares as `alias_name`, in `prefix` and in `prefix.alias_name`.
fn apply_redeclared_package_constants(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    prefix: &str,
    (alias_name, package_name): (&str, &str),
    resolve_context: &str,
    ctx: &mut Context,
) {
    let package_class = resolve_class_in_scope_indexed(class_index, package_name, resolve_context)
        .0
        .or_else(|| class_index.get_by_qualified_name(package_name));
    let Some(package_class) = package_class else {
        return;
    };
    if !matches!(package_class.class_type, rumoca_core::ClassType::Package) {
        return;
    }

    let alias_scope = make_prefixed_name(prefix, alias_name);
    extract_constants_from_class_with_prefix(class_index, &alias_scope, package_class, ctx);
    extract_constants_from_class_with_prefix(class_index, prefix, package_class, ctx);

    for pkg_ext in &package_class.extends {
        for scope in [alias_scope.as_str(), prefix] {
            extract_extends_modification_constants(
                tree,
                class_index,
                scope,
                pkg_ext,
                resolve_context,
                ctx,
            );
            walk_extends_chain(
                tree,
                class_index,
                scope,
                (package_class, &pkg_ext.base_name.to_string()),
                resolve_context,
                ctx,
                None,
            );
        }
    }
}

/// Walk an extends-modification expression and record scalar/dimension overrides
/// in `prefix`. `base` is the type the clause extends. A forwarded class
/// modifier reads in the original `written` occurrence and writes its
/// value into the selected package of the receiving occurrence (MLS §7.2).
pub(crate) fn extract_extends_modification_expr(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    (prefix, base): (&str, Option<rumoca_core::DefId>),
    expr: &ast::Expression,
    resolve_context: &str,
    written: &str,
    ctx: &mut Context,
) -> Option<(rumoca_core::DefId, rumoca_core::Expression)> {
    let (def_id, value) = extract_extends_modification_value(
        tree,
        class_index,
        (prefix, base),
        expr,
        resolve_context,
        written,
        ctx,
    )?;
    Some((def_id?, value))
}

/// [`extract_extends_modification_expr`], with the value also when the target
/// carries no declaration of its own: a field of a record constant
/// (`data.MM`), whose value the record's whole value is built with.
fn extract_extends_modification_value(
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    (prefix, base): (&str, Option<rumoca_core::DefId>),
    expr: &ast::Expression,
    resolve_context: &str,
    written: &str,
    ctx: &mut Context,
) -> Option<(Option<rumoca_core::DefId>, rumoca_core::Expression)> {
    if let ast::Expression::Modification { target, value, .. } = expr {
        let target_name = target.to_string();
        let full_name = make_prefixed_name(prefix, &target_name);
        let mut imports = crate::qualify::ImportMap::default();
        crate::qualify::collect_lexical_package_aliases(class_index, resolve_context, &mut imports);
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
        let declared = extends_target_type(ctx, tree, class_index, target, base);
        extract_extends_numeric_modification(
            ctx,
            (prefix, &target_name, &full_name),
            declared,
            &qualified_value,
            written,
        );
        extract_extends_constant_modification(
            ctx,
            prefix,
            &target_name,
            &full_name,
            &qualified_value,
            written,
        );
        extract_extends_shape_and_alias_modification(
            ctx,
            prefix,
            &target_name,
            &full_name,
            &qualified_value,
            alias_ref,
            written,
        );
        // A record value given as a constructor (`i = Inner(x = 9)`, or
        // `Inner(9)` and `Inner(9, y = 1)`, MLS 3.7 §12.6) is extracted as a
        // record constant is, which records its fields (`wrap.i.x`) too.
        let value = crate::pipeline::try_lower_positional_record_value(
            &qualified_value,
            ctx,
            written,
            &full_name,
        )
        .or_else(|| {
            (!crate::pipeline::is_record_constructor_call(&qualified_value, ctx))
                .then(|| try_eval_const_flat_expr_with_scope(&qualified_value, ctx, written))
                .flatten()
        })
        .or_else(|| {
            try_extract_named_record_constructor_constant(
                &qualified_value,
                ctx,
                written,
                &full_name,
            )
        });
        // A record constructor value that cannot be lowered is refused, not
        // dropped: the field would keep its old value (EF038).
        if value.is_none()
            && crate::pipeline::is_record_constructor_call(&qualified_value, ctx)
            && let ast::Expression::FunctionCall { comp, .. } = &qualified_value
        {
            ctx.refuse_constant(FlattenError::unapplied_record_modification(
                full_name.clone(),
                full_name.clone(),
                format!("its record value `{comp}(...)` does not lower to a record constructor"),
                expr.span(),
            ));
        }
        return value.map(|value| (target.target_def_id(), value));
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
        for (base, modification) in class
            .extends
            .iter()
            .flat_map(|extend| extend.modifications.iter().map(|m| (extend.base_def_id, m)))
            .filter(|(_, modification)| !modification.redeclare)
        {
            if let Some((declaration, value)) = extract_extends_modification_expr(
                tree,
                class_index,
                (prefix, base),
                &modification.expr,
                resolve_context,
                prefix,
                ctx,
            ) {
                ctx.constant_values_by_occurrence
                    .insert(ConstantOccurrenceId::new(owner, declaration), value);
            }
        }
    }
}

/// The declared type of what an extends modification sets. A part with no
/// declaration of its own is a member of the part before it or, for the first
/// part, of the extended type `base`: a component of a class (`data.MM`), or
/// an attribute of a predefined type (`type T = Real(min = 0)`, MLS 3.7 §4.9),
/// which has that type (`min` and `max` name built-in functions too, so an
/// attribute is told by its owner and not by its declaration).
fn extends_target_type(
    ctx: &Context,
    tree: &ast::ClassTree,
    class_index: &ast::ClassDefIndex<'_>,
    target: &ast::ComponentReference,
    base: Option<rumoca_core::DefId>,
) -> DeclaredType {
    let mut owner = base;
    for part in &target.parts {
        let name = part.ident.text.as_ref();
        if let DeclaredType::Scalar(scalar) = ctx.declared_type(owner) {
            return match name {
                "min" | "max" | "start" | "nominal" => DeclaredType::Scalar(scalar),
                "fixed" | "unbounded" => DeclaredType::Scalar(DeclaredScalar::Boolean),
                _ => DeclaredType::Other,
            };
        }
        if let Some(declaration) = part.def_id {
            owner = Some(declaration);
            continue;
        }
        owner = owner
            .and_then(|owner| declaration_component(ctx, class_index, owner))
            .and_then(|component| component.type_def_id)
            .and_then(|class| class_index.get(class)?.scope_id)
            .and_then(|scope| {
                let name = rumoca_core::ComponentPath::from_flat_path(name);
                tree.scope_tree.lookup_member(scope, &name)
            });
    }
    ctx.declared_type(owner)
}

fn extract_extends_numeric_modification(
    ctx: &mut Context,
    (prefix, target_name, full_name): (&str, &str, &str),
    declared: DeclaredType,
    qualified_value: &ast::Expression,
    written: &str,
) {
    if declared.is(DeclaredScalar::Integer)
        && let Some(val) = try_eval_const_integer_with_scope(qualified_value, ctx, written)
    {
        insert_with_prefix(
            ctx.values.integers_mut(),
            prefix,
            target_name,
            full_name,
            val,
        );
    }
    if declared.is(DeclaredScalar::Boolean)
        && let Some(val) = try_eval_const_boolean_with_scope(qualified_value, ctx, written)
    {
        insert_with_prefix(
            ctx.values.booleans_mut(),
            prefix,
            target_name,
            full_name,
            val,
        );
    }
    if declared.is(DeclaredScalar::Real)
        && let Some(val) = try_eval_const_real_with_scope(qualified_value, ctx, written)
        && val.is_finite()
    {
        insert_with_prefix(ctx.values.reals_mut(), prefix, target_name, full_name, val);
    }
}

fn extract_extends_constant_modification(
    ctx: &mut Context,
    prefix: &str,
    target_name: &str,
    full_name: &str,
    qualified_value: &ast::Expression,
    written: &str,
) {
    if let Some(val) = try_eval_const_flat_expr_with_scope(qualified_value, ctx, written) {
        insert_with_prefix(
            &mut ctx.constant_values,
            prefix,
            target_name,
            full_name,
            val,
        );
    } else if let Some(val) =
        try_extract_record_array_constructor_constant(qualified_value, ctx, written, full_name)
    {
        insert_with_prefix(
            &mut ctx.constant_values,
            prefix,
            target_name,
            full_name,
            val,
        );
    } else if let Some(val) =
        try_extract_named_record_constructor_constant(qualified_value, ctx, written, full_name)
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
    written: &str,
) {
    if let Some(val) = try_eval_const_enum_with_scope(qualified_value, ctx, written) {
        insert_with_prefix(
            ctx.values.enumerations_mut(),
            prefix,
            target_name,
            full_name,
            val,
        );
    }
    if let Some(dims) = infer_dims_from_expr(qualified_value, ctx, written) {
        insert_with_prefix(
            ctx.values.dimensions_mut(),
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
    use super::{
        RecordScope, modified_by_outer_clause, record_constructor_value, replace_record_field,
    };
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
    fn literal(expr: &rumoca_core::Expression) -> String {
        match expr {
            rumoca_core::Expression::Literal {
                value: rumoca_core::Literal::Integer(value),
                ..
            } => value.to_string(),
            rumoca_core::Expression::Literal {
                value: rumoca_core::Literal::Real(value),
                ..
            } => value.to_string(),
            _ => "?".to_string(),
        }
    }

    /// `record` as `field=value, ...`, or `Err` with the reason it is refused.
    fn rendered(record: Result<rumoca_core::Expression, String>) -> Result<String, String> {
        let rumoca_core::Expression::FunctionCall { args, .. } = record? else {
            return Err("not a constructor call".to_string());
        };
        Ok(args
            .iter()
            .map(|arg| match arg {
                rumoca_core::Expression::FunctionCall { name, args, .. } => format!(
                    "{}={}",
                    name.as_str().trim_start_matches("__rumoca_named_arg__."),
                    args.iter().map(literal).collect::<String>()
                ),
                other => format!("positional {}", literal(other)),
            })
            .collect::<Vec<_>>()
            .join(", "))
    }

    /// Positional arguments bind the constructor's inputs in its own order
    /// (MLS 3.7 §12.6): an extended record's fields first, fewer arguments
    /// than fields (the rest from their defaults), and positional arguments
    /// before named ones. A record with
    /// a `final` field is refused, since that field is not an input.
    #[test]
    fn positional_constructor_arguments_bind_the_constructor_inputs_in_order() {
        const SOURCE: &str = r#"
package L
  record Base0
    Real MM;
  end Base0;
  record Ext
    extends Base0;
    Real c;
  end Ext;
  record Def
    Real MM;
    Real c = 20;
  end Def;
  record Fin
    Real MM;
    final Real b = 1;
    Real c;
  end Fin;
  constant Ext E = Ext(2, 20);
  constant Def D1 = Def(2);
  constant Def D2 = Def(2, c = 30);
  constant Fin F = Fin(2, 20);
end L;
"#;
        let stored = rumoca_phase_parse::parse_to_ast(SOURCE, "records.mo").expect("parses");
        let mut tree = rumoca_ir_ast::ClassTree::from_parsed(stored);
        tree.source_map.add("records.mo", SOURCE);
        let tree = rumoca_phase_resolve::resolve(rumoca_ir_ast::ParsedTree::new(tree))
            .expect("resolves")
            .into_inner();
        let class_index = rumoca_ir_ast::ClassDefIndex::from_tree(&tree);
        let package = class_index.get_by_qualified_name("L").expect("package L");
        let at = RecordScope {
            class_index: &class_index,
            scope: "L",
        };
        let mut ctx = Context::new();
        ctx.seed_record_constructor_inputs(&class_index);
        let lowered = |name: &str| {
            let binding = package.components[name]
                .binding
                .as_ref()
                .expect("a binding");
            super::try_eval_const_flat_expr_with_scope(binding, &ctx, "L").expect("lowers")
        };
        let (e, d1, f) = (lowered("E"), lowered("D1"), lowered("F"));
        let mixed = crate::pipeline::try_lower_record_constructor_call(
            package.components["D2"]
                .binding
                .as_ref()
                .expect("a binding"),
            &mut ctx,
            "L",
        )
        .expect("a constructor call lowers");
        let mut map = |value| {
            rendered(record_constructor_value(
                &mut ctx,
                at,
                value,
                &mut Vec::new(),
            ))
        };
        assert_eq!(map(e).as_deref(), Ok("MM=2, c=20"));
        assert_eq!(map(d1).as_deref(), Ok("MM=2, c=20"));
        assert_eq!(map(mixed).as_deref(), Ok("MM=2, c=30"));
        let refused = map(f);
        assert!(
            refused
                .as_ref()
                .is_err_and(|reason| reason.contains("`b` is final")),
            "{refused:?}"
        );
    }
}
