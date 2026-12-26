use super::*;

pub(super) fn mismatched_if_equation_description(
    ctx: &Context,
    cond_blocks: &[ast::EquationBlock],
    else_block: &Option<Vec<ast::Equation>>,
    prefix: &ast::QualifiedName,
    span: rumoca_core::Span,
) -> Result<String, FlattenError> {
    let scalar_count = |eqs: Vec<SimpleEquation>| -> usize {
        eqs.iter()
            .map(|row| infer_simple_equation_scalar_count(&row.lhs, &row.rhs, prefix, ctx))
            .sum()
    };
    let mut counts = cond_blocks
        .iter()
        .map(|block| expand_to_simple_equations(ctx, &block.eqs, prefix, span).map(scalar_count))
        .collect::<Result<Vec<_>, _>>()?;
    let else_count = else_block
        .as_ref()
        .map(|eqs| expand_to_simple_equations(ctx, eqs, prefix, span).map(scalar_count))
        .transpose()?;
    if let Some(count) = else_count {
        counts.push(count);
    }
    let conditions = cond_blocks
        .iter()
        .map(|block| format_subscript_expr(&block.cond))
        .collect::<Vec<_>>()
        .join("; ");
    let references = cond_blocks
        .iter()
        .flat_map(|block| condition_reference_debug(ctx, &block.cond, prefix))
        .collect::<Vec<_>>()
        .join(", ");
    let enum_candidates = cond_blocks
        .iter()
        .flat_map(|block| condition_enum_candidates(ctx, &block.cond))
        .collect::<Vec<_>>()
        .join(", ");
    Ok(format!(
        "if-equation branches have mismatched equation counts in scope `{}`: conditions [{}], refs [{}], enum candidates [{}], branch counts {:?}, else count {}",
        prefix.to_flat_string(),
        conditions,
        references,
        enum_candidates,
        counts,
        else_count
            .map(|count| count.to_string())
            .unwrap_or_else(|| "none".to_string())
    ))
}

fn condition_enum_candidates(ctx: &Context, expr: &ast::Expression) -> Vec<String> {
    match expr {
        ast::Expression::ComponentReference(cr) => {
            let name = cr.to_string();
            let suffix = format!(".{name}");
            ctx.values
                .enumerations()
                .iter()
                .filter(|(key, _)| key.as_str() == name || key.ends_with(&suffix))
                .take(12)
                .map(|(key, value)| format!("{key}={value}"))
                .collect()
        }
        ast::Expression::Binary { lhs, rhs, .. } => {
            let mut refs = condition_enum_candidates(ctx, lhs);
            refs.extend(condition_enum_candidates(ctx, rhs));
            refs
        }
        ast::Expression::Unary { rhs, .. } => condition_enum_candidates(ctx, rhs),
        ast::Expression::Parenthesized { inner, .. } => condition_enum_candidates(ctx, inner),
        ast::Expression::FunctionCall { args, .. } => args
            .iter()
            .flat_map(|arg| condition_enum_candidates(ctx, arg))
            .collect(),
        _ => Vec::new(),
    }
}

fn condition_reference_debug(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> Vec<String> {
    match expr {
        ast::Expression::ComponentReference(cr) => {
            let name = cr.to_string();
            let enum_value =
                try_resolve_enum_value(Some(ctx), expr, prefix).unwrap_or_else(|| "-".to_string());
            let bool_value = try_eval_boolean_with_ctx_inner(expr, Some(ctx), prefix)
                .map(|value| value.to_string())
                .unwrap_or_else(|| "-".to_string());
            let int_value = lookup_parameter_in_scope(ctx, cr, prefix)
                .map(|value| value.to_string())
                .unwrap_or_else(|| "-".to_string());
            vec![format!(
                "{name}:int={int_value}:enum={enum_value}:bool={bool_value}"
            )]
        }
        ast::Expression::Binary { lhs, rhs, .. } => {
            let mut refs = condition_reference_debug(ctx, lhs, prefix);
            refs.extend(condition_reference_debug(ctx, rhs, prefix));
            refs
        }
        ast::Expression::Unary { rhs, .. } => condition_reference_debug(ctx, rhs, prefix),
        ast::Expression::Parenthesized { inner, .. } => {
            condition_reference_debug(ctx, inner, prefix)
        }
        ast::Expression::FunctionCall { args, .. } => args
            .iter()
            .flat_map(|arg| condition_reference_debug(ctx, arg, prefix))
            .collect(),
        _ => Vec::new(),
    }
}
