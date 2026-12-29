use super::*;

pub(super) fn append_replaceable_function_modifier_args(
    current_ref: &rumoca_core::Reference,
    rewrite: &ResolvedFunctionRewrite,
    mut args: Vec<Expression>,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<Vec<Expression>, FlattenError> {
    let existing_names = named_function_arg_names(&args);
    if let Some((override_target, receiver_scope)) =
        exact_override_function_target_and_receiver_scope(
            current_ref,
            rewrite,
            ctx,
            &existing_names,
            span,
        )?
    {
        args.extend(
            override_target
                .modifier_args
                .iter()
                .filter(|arg| !existing_names.contains(arg.name.as_str()))
                .map(|arg| {
                    let scope = arg.scope.as_ref().map_or(&receiver_scope, |(_, path)| path);
                    let mut value = qualify_redeclare_function_arg(&arg.value, scope, ctx);
                    if let Some((owner, _)) = &arg.scope {
                        attach_reference_scope(&mut value, *owner)?;
                    }
                    Ok(named_function_arg(&arg.name, value, arg.span))
                })
                .collect::<Result<Vec<_>, FlattenError>>()?,
        );
    }
    let existing_names = named_function_arg_names(&args);
    let declaration_receiver_scope = exact_receiver_scope_for_function_modifier(current_ref, ctx);
    args.extend(
        replaceable_function_modifier_args(
            rewrite.selection,
            current_ref,
            &declaration_receiver_scope,
            ctx,
            span,
        )?
        .into_iter()
        .filter(|(name, _, _)| !existing_names.contains(name))
        .map(|(name, value, span)| named_function_arg(&name, value, span)),
    );
    Ok(args)
}

fn replaceable_function_modifier_args(
    selection: FunctionSelection,
    current_ref: &rumoca_core::Reference,
    receiver_scope: &ComponentPath,
    ctx: &FunctionOverrideRewriteContext<'_>,
    span: rumoca_core::Span,
) -> Result<Vec<(String, Expression, rumoca_core::Span)>, FlattenError> {
    let class_def = ctx.class_index.get(selection.exposure).ok_or_else(|| {
        FlattenError::missing_function_selection_identity(
            current_ref.as_str(),
            "exposed function DefId is absent from the resolved class index",
            span,
        )
    })?;
    let mut result = Vec::new();
    for ext in &class_def.extends {
        let Some(base_def_id) = ext.base_def_id else {
            return Err(FlattenError::missing_function_selection_identity(
                current_ref.as_str(),
                "function base has no resolved DefId",
                span,
            ));
        };
        if base_def_id != selection.implementation
            && !(selection.implementation == selection.exposure
                && ext.modifications.iter().any(|modifier| {
                    modifier.redeclare
                        || crate::functions::deferred_members::inherited_body_value(
                            ctx.class_index,
                            ext.base_def_id,
                            modifier,
                        )
                        .is_some()
                }))
        {
            continue;
        }
        // A redeclared class selects a member in the inherited body (MLS §7.3).
        // Only value modifications can supply actual call arguments.
        for modifier in ext.modifications.iter().filter(|m| {
            !m.redeclare
                && crate::functions::deferred_members::inherited_body_value(
                    ctx.class_index,
                    ext.base_def_id,
                    m,
                )
                .is_none()
        }) {
            if let Some(arg) =
                replaceable_function_modifier_arg(&modifier.expr, receiver_scope, ctx)
            {
                result.push(arg);
            }
        }
    }
    Ok(result)
}

fn exact_override_function_target_and_receiver_scope<'a>(
    current_ref: &rumoca_core::Reference,
    rewrite: &ResolvedFunctionRewrite,
    ctx: &'a FunctionOverrideRewriteContext<'a>,
    provided: &FxHashSet<String>,
    span: rumoca_core::Span,
) -> Result<Option<(&'a OverrideTarget, ComponentPath)>, FlattenError> {
    let (overrides, _) = ctx.function_override_scope(current_ref);
    let mut matches = overrides
        .into_iter()
        .flat_map(|map| map.values())
        .filter(|target| {
            target.class_type == rumoca_core::ClassType::Function
                && match rewrite.modifier_slot {
                    Some(slot) => target.function_slot == FunctionSlot::Exact(slot),
                    None => target.def_id == rewrite.selection.implementation,
                }
                && target
                    .modifier_args
                    .iter()
                    .any(|arg| !provided.contains(&arg.name))
        });
    let target = matches.next();
    if matches.next().is_some() {
        return Err(FlattenError::missing_function_selection_identity(
            current_ref.as_str(),
            "selected function has multiple exact modifier owners",
            span,
        ));
    }
    Ok(target.map(|target| {
        (
            target,
            exact_receiver_scope_for_function_modifier(current_ref, ctx),
        )
    }))
}

fn exact_receiver_scope_for_function_modifier(
    current_ref: &rumoca_core::Reference,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> ComponentPath {
    let Some(scope) = current_ref.component_scope() else {
        return ctx.active_scope.clone();
    };
    let prefix_parts = scope.prefix_parts();
    let Some(prefix) = prefix_parts.last() else {
        return ctx.active_scope.clone();
    };
    if ctx.class_index.get(prefix.def_id).is_some() {
        return ctx.active_scope.clone();
    }
    // MLS §5.4 / §7.3: modifier actuals belong to the selected receiver
    // instance, not the same-spelled relative receiver in its class.
    ctx.selected_component_receiver_scope(current_ref)
        .unwrap_or_else(|| {
            ComponentPath::from_parts(prefix_parts.iter().map(|part| part.ident.as_str()))
        })
}

fn qualify_redeclare_function_arg(
    value: &rumoca_ir_ast::Expression,
    receiver_scope: &ComponentPath,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Expression {
    let value = QualifyReplaceableFunctionModifier {
        receiver_alias: receiver_scope,
    }
    .transform_expression(value.clone());
    crate::ast_lower::expression_from_ast_with_intrinsics(
        &value,
        ctx.class_index.predefined().intrinsics(),
    )
    .expect("redeclare function modifier expression lowering failed")
}

fn replaceable_function_modifier_arg(
    expr: &rumoca_ir_ast::Expression,
    receiver_scope: &ComponentPath,
    ctx: &FunctionOverrideRewriteContext<'_>,
) -> Option<(String, Expression, rumoca_core::Span)> {
    let (name, value) = match expr {
        rumoca_ir_ast::Expression::NamedArgument { name, value, .. } => {
            (name.text.to_string(), value.as_ref().clone())
        }
        rumoca_ir_ast::Expression::Modification { target, value, .. } => {
            (single_component_ref_name(target)?, value.as_ref().clone())
        }
        _ => return None,
    };
    let value = QualifyReplaceableFunctionModifier {
        receiver_alias: receiver_scope,
    }
    .transform_expression(value);
    Some((
        name,
        crate::ast_lower::expression_from_ast_with_intrinsics(
            &value,
            ctx.class_index.predefined().intrinsics(),
        )
        .expect("replaceable function modifier expression lowering failed"),
        expr.span(),
    ))
}

pub(super) fn single_component_ref_name(
    comp: &rumoca_ir_ast::ComponentReference,
) -> Option<String> {
    let [part] = comp.parts.as_slice() else {
        return None;
    };
    Some(part.ident.text.to_string())
}
