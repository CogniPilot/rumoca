use std::sync::Arc;

use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

use crate::boolean_eval::{
    try_eval_evaluable_boolean, try_eval_integer_for_comparison, try_eval_structural_boolean,
};
use crate::errors::FlattenError;
use crate::{Context, qualify_expression_imports_with_def_map_ctx};

use super::FlattenedEquations;

pub(super) struct AssertEquationLowering<'a> {
    ctx: &'a Context,
    prefix: &'a ast::QualifiedName,
    span: rumoca_core::Span,
    def_map: Option<&'a crate::ResolveDefMap>,
    origin: flat::EquationOrigin,
}

impl<'a> AssertEquationLowering<'a> {
    pub(super) fn new(
        ctx: &'a Context,
        prefix: &'a ast::QualifiedName,
        span: rumoca_core::Span,
        def_map: Option<&'a crate::ResolveDefMap>,
        origin: flat::EquationOrigin,
    ) -> Self {
        Self {
            ctx,
            prefix,
            span,
            def_map,
            origin,
        }
    }
}

pub(super) fn flatten_assert_equation(
    lowering: AssertEquationLowering<'_>,
    condition: &ast::Expression,
    message: &ast::Expression,
    level: Option<&ast::Expression>,
) -> Result<FlattenedEquations, FlattenError> {
    // MLS §8.3.7: preserve assert-equations for runtime checks in flat output.
    // They do not contribute to the DAE residual equation system.
    let assert_eq = flat::AssertEquation::new(
        qualify_assert_condition(lowering.ctx, condition, lowering.prefix, lowering.def_map)?,
        qualify_expression_imports_with_def_map_ctx(
            message,
            lowering.prefix,
            &lowering.ctx.current_imports,
            lowering.def_map,
            lowering.ctx,
            None,
        )?,
        level
            .map(|expr| {
                qualify_expression_imports_with_def_map_ctx(
                    expr,
                    lowering.prefix,
                    &lowering.ctx.current_imports,
                    lowering.def_map,
                    lowering.ctx,
                    None,
                )
            })
            .transpose()?,
        lowering.span,
        lowering.origin,
    );
    Ok(assert_equation_result(assert_eq))
}

pub(super) fn is_assert_function_call(comp: &ast::ComponentReference) -> bool {
    comp.parts
        .last()
        .map(|part| part.ident.text.as_ref() == "assert")
        .unwrap_or(false)
}

/// A function-call equation that is kept for evaluation: every call written
/// as an equation except `assert` (lowered above), the `Connections` graph
/// operators (which feed the virtual connection graph), and `terminate`,
/// which is not lowered here.
pub(super) fn is_evaluated_call_equation(ctx: &Context, comp: &ast::ComponentReference) -> bool {
    let first = comp.parts.first().map(|part| part.ident.text.as_ref());
    !(comp.parts.len() >= 2 && first == Some("Connections"))
        && !ctx
            .predefined_intrinsics
            .is_termination(comp.target_def_id())
}

/// MLS §8.3: a function-call equation `f(args);` has no residual, but its
/// function must still be evaluated, with any assertions in it. It is kept as
/// an assertion whose condition is the call itself, marked as an evaluated
/// call, so it is evaluated wherever an assert equation is; flatten later
/// replaces the call with a generated Boolean function that calls `f` and
/// returns true (`functions::lower_evaluated_calls`).
pub(super) fn flatten_evaluated_call(
    lowering: AssertEquationLowering<'_>,
    comp: &ast::ComponentReference,
    args: &[ast::Expression],
) -> Result<FlattenedEquations, FlattenError> {
    let call = ast::Expression::FunctionCall {
        comp: comp.clone(),
        args: args.to_vec(),
        is_partial_application: false,
        span: lowering.span,
    };
    let call = qualify_expression_imports_with_def_map_ctx(
        &call,
        lowering.prefix,
        &lowering.ctx.current_imports,
        lowering.def_map,
        lowering.ctx,
        None,
    )?;
    let message = rumoca_core::Expression::Literal {
        value: rumoca_core::Literal::String(format!("{comp} called as an equation")),
        span: lowering.span,
    };
    Ok(assert_equation_result(flat::AssertEquation {
        evaluated_call: true,
        ..flat::AssertEquation::new(call, message, None, lowering.span, lowering.origin)
    }))
}

pub(super) fn flatten_assert_function_call(
    lowering: AssertEquationLowering<'_>,
    args: &[ast::Expression],
) -> Result<FlattenedEquations, FlattenError> {
    let decoded = decode_assert_arguments(args, lowering.span)?;
    flatten_assert_equation(lowering, decoded.condition, decoded.message, decoded.level)
}

fn assert_equation_result(assert_eq: flat::AssertEquation) -> FlattenedEquations {
    FlattenedEquations {
        assert_equations: vec![assert_eq],
        ..Default::default()
    }
}

#[derive(Clone, Copy)]
pub(crate) struct AssertArguments<'a> {
    pub(crate) condition: &'a ast::Expression,
    pub(crate) message: &'a ast::Expression,
    pub(crate) level: Option<&'a ast::Expression>,
}

pub(crate) fn decode_assert_arguments<'a>(
    args: &'a [ast::Expression],
    span: rumoca_core::Span,
) -> Result<AssertArguments<'a>, FlattenError> {
    let mut values = [None, None, None];
    let mut positional = 0;
    let mut saw_named = false;
    for argument in args {
        let (index, name, value) = match argument {
            ast::Expression::NamedArgument { name, value, .. } => {
                saw_named = true;
                let index = match name.text.as_ref() {
                    "condition" => 0,
                    "message" => 1,
                    "level" => 2,
                    unknown => {
                        return Err(FlattenError::unsupported_equation(
                            format!("assert() has unknown named argument `{unknown}`"),
                            span,
                        ));
                    }
                };
                (index, name.text.as_ref(), value.as_ref())
            }
            _ if saw_named => {
                return Err(FlattenError::unsupported_equation(
                    "assert() positional arguments must precede named arguments",
                    span,
                ));
            }
            value => {
                let Some(name) = ["condition", "message", "level"].get(positional) else {
                    return Err(FlattenError::unsupported_equation(
                        "assert() requires exactly condition, message, and optional level",
                        span,
                    ));
                };
                let index = positional;
                positional += 1;
                (index, *name, value)
            }
        };
        if values[index].replace(value).is_some() {
            return Err(FlattenError::unsupported_equation(
                format!("assert() argument `{name}` is specified more than once"),
                span,
            ));
        }
    }
    let (Some(condition), Some(message)) = (values[0], values[1]) else {
        return Err(FlattenError::unsupported_equation(
            "assert() requires condition and message arguments",
            span,
        ));
    };
    Ok(AssertArguments {
        condition,
        message,
        level: values[2],
    })
}

pub(crate) fn decode_terminate_arguments(
    args: &[ast::Expression],
    span: rumoca_core::Span,
) -> Result<&ast::Expression, FlattenError> {
    let [argument] = args else {
        return Err(FlattenError::unsupported_equation(
            "terminate() requires exactly one message argument",
            span,
        ));
    };
    match argument {
        ast::Expression::NamedArgument { name, value, .. } if name.text.as_ref() == "message" => {
            Ok(value)
        }
        ast::Expression::NamedArgument { name, .. } => Err(FlattenError::unsupported_equation(
            format!("terminate() has unknown named argument `{}`", name.text),
            span,
        )),
        message => Ok(message),
    }
}

fn qualify_assert_condition(
    ctx: &Context,
    condition: &ast::Expression,
    prefix: &ast::QualifiedName,
    def_map: Option<&crate::ResolveDefMap>,
) -> Result<rumoca_core::Expression, FlattenError> {
    // A condition that holds for every value of its time-varying operands once
    // its `Evaluate = true` and `final` parameters are fixed (`m_flow >
    // -m_flow_small or allowFlowReversal` under `allowFlowReversal = true`) is
    // the literal `true` (MLS 3.7 §18.6): it owns no relation and so no event.
    // An ordinary parameter stays tunable: the fold reads none.
    if try_eval_evaluable_boolean(ctx, condition, prefix) == Some(true) {
        return qualify_expression_imports_with_def_map_ctx(
            &ast_boolean_literal(true, condition.span()),
            prefix,
            &ctx.current_imports,
            def_map,
            ctx,
            None,
        );
    }
    if !contains_structural_assert_intrinsic(condition) {
        return qualify_expression_imports_with_def_map_ctx(
            condition,
            prefix,
            &ctx.current_imports,
            def_map,
            ctx,
            None,
        );
    }
    let rewritten = rewrite_structural_assert_condition(ctx, condition, prefix);
    let condition = match try_eval_structural_boolean(ctx, &rewritten, prefix) {
        Some(value) => ast_boolean_literal(value, condition.span()),
        None => rewritten,
    };
    qualify_expression_imports_with_def_map_ctx(
        &condition,
        prefix,
        &ctx.current_imports,
        def_map,
        ctx,
        None,
    )
}

fn contains_structural_assert_intrinsic(expr: &ast::Expression) -> bool {
    match expr {
        ast::Expression::FunctionCall { comp, args, .. } => {
            is_structural_assert_intrinsic(comp)
                || args.iter().any(contains_structural_assert_intrinsic)
        }
        ast::Expression::Unary { rhs, .. } => contains_structural_assert_intrinsic(rhs),
        ast::Expression::Binary { lhs, rhs, .. } => {
            contains_structural_assert_intrinsic(lhs) || contains_structural_assert_intrinsic(rhs)
        }
        ast::Expression::Parenthesized { inner, .. } => contains_structural_assert_intrinsic(inner),
        ast::Expression::Array { elements, .. } | ast::Expression::Tuple { elements, .. } => {
            elements.iter().any(contains_structural_assert_intrinsic)
        }
        ast::Expression::If {
            branches,
            else_branch,
            ..
        } => {
            branches.iter().any(|(cond, value)| {
                contains_structural_assert_intrinsic(cond)
                    || contains_structural_assert_intrinsic(value)
            }) || contains_structural_assert_intrinsic(else_branch)
        }
        ast::Expression::Range {
            start, step, end, ..
        } => {
            contains_structural_assert_intrinsic(start)
                || step
                    .as_ref()
                    .is_some_and(|step| contains_structural_assert_intrinsic(step))
                || contains_structural_assert_intrinsic(end)
        }
        ast::Expression::NamedArgument { value, .. } => contains_structural_assert_intrinsic(value),
        ast::Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            ..
        } => {
            contains_structural_assert_intrinsic(expr)
                || indices
                    .iter()
                    .any(|index| contains_structural_assert_intrinsic(&index.range))
                || filter
                    .as_ref()
                    .is_some_and(|filter| contains_structural_assert_intrinsic(filter))
        }
        ast::Expression::ArrayIndex {
            base, subscripts, ..
        } => {
            contains_structural_assert_intrinsic(base)
                || subscripts
                    .iter()
                    .any(subscript_contains_structural_assert_intrinsic)
        }
        ast::Expression::FieldAccess { base, .. } => contains_structural_assert_intrinsic(base),
        ast::Expression::ClassModification {
            modifications,
            binding,
            ..
        } => modifications
            .iter()
            .chain(binding.as_deref())
            .any(contains_structural_assert_intrinsic),
        ast::Expression::Modification { value, .. } => contains_structural_assert_intrinsic(value),
        ast::Expression::ComponentReference(_)
        | ast::Expression::Empty { .. }
        | ast::Expression::Terminal { .. } => false,
    }
}

fn is_structural_assert_intrinsic(comp: &ast::ComponentReference) -> bool {
    match comp.parts.as_slice() {
        [name] => name.ident.text.as_ref() == "cardinality",
        [package, name] if package.ident.text.as_ref() == "Connections" => {
            matches!(name.ident.text.as_ref(), "isRoot" | "rooted")
        }
        _ => false,
    }
}

fn subscript_contains_structural_assert_intrinsic(subscript: &ast::Subscript) -> bool {
    match subscript {
        ast::Subscript::Expression(expr) => contains_structural_assert_intrinsic(expr),
        ast::Subscript::Empty | ast::Subscript::Range { .. } => false,
    }
}

fn rewrite_structural_assert_condition(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> ast::Expression {
    if let Some(value) = cardinality_integer_value(ctx, expr, prefix) {
        return ast_integer_literal(value, expr.span());
    }
    match expr {
        ast::Expression::Range { .. } => rewrite_assert_range(ctx, expr, prefix),
        ast::Expression::Unary { op, rhs, span } => ast::Expression::Unary {
            op: op.clone(),
            rhs: Arc::new(rewrite_structural_assert_condition(ctx, rhs, prefix)),
            span: *span,
        },
        ast::Expression::Binary { op, lhs, rhs, span } => ast::Expression::Binary {
            op: op.clone(),
            lhs: Arc::new(rewrite_structural_assert_condition(ctx, lhs, prefix)),
            rhs: Arc::new(rewrite_structural_assert_condition(ctx, rhs, prefix)),
            span: *span,
        },
        ast::Expression::ComponentReference(reference) => ast::Expression::ComponentReference(
            rewrite_assert_component_ref(ctx, reference, prefix),
        ),
        ast::Expression::FunctionCall {
            comp,
            args,
            is_partial_application,
            span,
        } => ast::Expression::FunctionCall {
            comp: rewrite_assert_component_ref(ctx, comp, prefix),
            args: args
                .iter()
                .map(|arg| rewrite_structural_assert_condition(ctx, arg, prefix))
                .collect(),
            is_partial_application: *is_partial_application,
            span: *span,
        },
        ast::Expression::NamedArgument { name, value, span } => ast::Expression::NamedArgument {
            name: name.clone(),
            value: Arc::new(rewrite_structural_assert_condition(ctx, value, prefix)),
            span: *span,
        },
        ast::Expression::Array {
            elements,
            kind,
            span,
        } => ast::Expression::Array {
            elements: rewrite_assert_elements(ctx, elements, prefix),
            kind: *kind,
            span: *span,
        },
        ast::Expression::Tuple { elements, span } => ast::Expression::Tuple {
            elements: rewrite_assert_elements(ctx, elements, prefix),
            span: *span,
        },
        ast::Expression::If { .. } => rewrite_assert_if(ctx, expr, prefix),
        ast::Expression::Parenthesized { inner, span } => ast::Expression::Parenthesized {
            inner: Arc::new(rewrite_structural_assert_condition(ctx, inner, prefix)),
            span: *span,
        },
        ast::Expression::ArrayComprehension { .. } => {
            rewrite_assert_array_comprehension(ctx, expr, prefix)
        }
        ast::Expression::ArrayIndex {
            base,
            subscripts,
            span,
        } => ast::Expression::ArrayIndex {
            base: Arc::new(rewrite_structural_assert_condition(ctx, base, prefix)),
            subscripts: subscripts
                .iter()
                .map(|subscript| rewrite_assert_subscript(ctx, subscript, prefix))
                .collect(),
            span: *span,
        },
        ast::Expression::FieldAccess {
            base,
            field,
            field_def_id,
            span,
        } => ast::Expression::FieldAccess {
            base: Arc::new(rewrite_structural_assert_condition(ctx, base, prefix)),
            field: field.clone(),
            field_def_id: *field_def_id,
            span: *span,
        },
        ast::Expression::ClassModification { .. } => {
            rewrite_assert_class_modification(ctx, expr, prefix)
        }
        ast::Expression::Modification { .. } => rewrite_assert_modification(ctx, expr, prefix),
        ast::Expression::Empty { .. } | ast::Expression::Terminal { .. } => expr.clone(),
    }
}

fn rewrite_assert_range(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> ast::Expression {
    match expr {
        ast::Expression::Range {
            start,
            step,
            end,
            span,
        } => ast::Expression::Range {
            start: Arc::new(rewrite_structural_assert_condition(ctx, start, prefix)),
            step: step
                .as_ref()
                .map(|step| Arc::new(rewrite_structural_assert_condition(ctx, step, prefix))),
            end: Arc::new(rewrite_structural_assert_condition(ctx, end, prefix)),
            span: *span,
        },
        _ => expr.clone(),
    }
}

fn rewrite_assert_elements(
    ctx: &Context,
    elements: &[ast::Expression],
    prefix: &ast::QualifiedName,
) -> Vec<ast::Expression> {
    elements
        .iter()
        .map(|element| rewrite_structural_assert_condition(ctx, element, prefix))
        .collect()
}

fn rewrite_assert_if(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> ast::Expression {
    match expr {
        ast::Expression::If {
            branches,
            else_branch,
            span,
        } => ast::Expression::If {
            branches: branches
                .iter()
                .map(|(cond, value)| {
                    (
                        rewrite_structural_assert_condition(ctx, cond, prefix),
                        rewrite_structural_assert_condition(ctx, value, prefix),
                    )
                })
                .collect(),
            else_branch: Arc::new(rewrite_structural_assert_condition(
                ctx,
                else_branch,
                prefix,
            )),
            span: *span,
        },
        _ => expr.clone(),
    }
}

fn rewrite_assert_array_comprehension(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> ast::Expression {
    match expr {
        ast::Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            span,
        } => ast::Expression::ArrayComprehension {
            expr: Arc::new(rewrite_structural_assert_condition(ctx, expr, prefix)),
            indices: indices.clone(),
            filter: filter
                .as_ref()
                .map(|filter| Arc::new(rewrite_structural_assert_condition(ctx, filter, prefix))),
            span: *span,
        },
        _ => expr.clone(),
    }
}

fn rewrite_assert_class_modification(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> ast::Expression {
    match expr {
        ast::Expression::ClassModification {
            target,
            modifications,
            each_flags,
            final_flags,
            redeclare_flags,
            binding,
            span,
        } => ast::Expression::ClassModification {
            target: rewrite_assert_component_ref(ctx, target, prefix),
            modifications: rewrite_assert_elements(ctx, modifications, prefix),
            each_flags: each_flags.clone(),
            final_flags: final_flags.clone(),
            redeclare_flags: redeclare_flags.clone(),
            binding: binding
                .as_deref()
                .map(|value| Arc::new(rewrite_structural_assert_condition(ctx, value, prefix))),
            span: *span,
        },
        _ => expr.clone(),
    }
}

fn rewrite_assert_modification(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> ast::Expression {
    match expr {
        ast::Expression::Modification {
            target,
            value,
            span,
        } => ast::Expression::Modification {
            target: rewrite_assert_component_ref(ctx, target, prefix),
            value: Arc::new(rewrite_structural_assert_condition(ctx, value, prefix)),
            span: *span,
        },
        _ => expr.clone(),
    }
}

fn cardinality_integer_value(
    ctx: &Context,
    expr: &ast::Expression,
    prefix: &ast::QualifiedName,
) -> Option<i64> {
    match expr {
        ast::Expression::FunctionCall { comp, .. } if comp.to_string() == "cardinality" => {
            try_eval_integer_for_comparison(Some(ctx), expr, prefix)
        }
        _ => None,
    }
}

fn rewrite_assert_component_ref(
    ctx: &Context,
    reference: &ast::ComponentReference,
    prefix: &ast::QualifiedName,
) -> ast::ComponentReference {
    let mut reference = reference.clone();
    for part in &mut reference.parts {
        if let Some(subscripts) = &mut part.subs {
            *subscripts = subscripts
                .iter()
                .map(|subscript| rewrite_assert_subscript(ctx, subscript, prefix))
                .collect();
        }
    }
    reference
}

fn rewrite_assert_subscript(
    ctx: &Context,
    subscript: &ast::Subscript,
    prefix: &ast::QualifiedName,
) -> ast::Subscript {
    match subscript {
        ast::Subscript::Expression(expr) => {
            ast::Subscript::Expression(rewrite_structural_assert_condition(ctx, expr, prefix))
        }
        ast::Subscript::Empty | ast::Subscript::Range { .. } => subscript.clone(),
    }
}

fn ast_integer_literal(value: i64, span: rumoca_core::Span) -> ast::Expression {
    ast::Expression::Terminal {
        terminal_type: ast::TerminalType::UnsignedInteger,
        token: rumoca_core::Token {
            text: Arc::from(value.to_string()),
            ..Default::default()
        },
        span,
    }
}

fn ast_boolean_literal(value: bool, span: rumoca_core::Span) -> ast::Expression {
    ast::Expression::Terminal {
        terminal_type: ast::TerminalType::Bool,
        token: rumoca_core::Token {
            text: Arc::from(value.to_string()),
            ..Default::default()
        },
        span,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn token(text: &str) -> rumoca_core::Token {
        rumoca_core::Token {
            text: Arc::from(text.to_string()),
            ..Default::default()
        }
    }

    fn test_span() -> rumoca_core::Span {
        rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("assert_condition_test.mo"),
            10,
            20,
        )
    }

    fn component_ref(parts: &[&str]) -> ast::ComponentReference {
        ast::ComponentReference {
            local: false,
            parts: parts
                .iter()
                .enumerate()
                .map(|(index, part)| ast::ComponentRefPart {
                    ident: token(part),
                    subs: None,
                    def_id: Some(rumoca_core::DefId::new(u64::from(14_001 + index as u32))),
                })
                .collect(),
            span: test_span(),
            qualified_display_name: None,
        }
    }

    fn var_expr(parts: &[&str]) -> ast::Expression {
        ast::Expression::ComponentReference(component_ref(parts))
    }

    fn cardinality_expr(parts: &[&str]) -> ast::Expression {
        ast::Expression::FunctionCall {
            comp: component_ref(&["cardinality"]),
            args: vec![var_expr(parts)],
            is_partial_application: false,
            span: test_span(),
        }
    }

    fn int_expr(value: i64) -> ast::Expression {
        ast_integer_literal(value, test_span())
    }

    fn binary_expr(
        op: rumoca_core::OpBinary,
        lhs: ast::Expression,
        rhs: ast::Expression,
    ) -> ast::Expression {
        ast::Expression::Binary {
            op,
            lhs: Arc::new(lhs),
            rhs: Arc::new(rhs),
            span: test_span(),
        }
    }

    fn assert_context() -> (Context, ast::QualifiedName) {
        let mut ctx = Context::default();
        ctx.cardinality_counts.insert("sg.inPort".to_string(), 1);
        (ctx, ast::QualifiedName::from_ident("sg"))
    }

    fn contains_cardinality_call(expr: &rumoca_core::Expression) -> bool {
        match expr {
            // Checked for absence: a shared call would have to be followed
            // through the model, which these models do not need.
            rumoca_core::Expression::CallResult { id, .. } => {
                panic!("unexpected shared call {id:?}")
            }

            rumoca_core::Expression::FunctionCall { name, args, .. } => {
                name.as_str() == "cardinality" || args.iter().any(contains_cardinality_call)
            }
            rumoca_core::Expression::Binary { lhs, rhs, .. } => {
                contains_cardinality_call(lhs) || contains_cardinality_call(rhs)
            }
            rumoca_core::Expression::Unary { rhs, .. } => contains_cardinality_call(rhs),
            rumoca_core::Expression::If {
                branches,
                else_branch,
                ..
            } => {
                branches.iter().any(|(cond, value)| {
                    contains_cardinality_call(cond) || contains_cardinality_call(value)
                }) || contains_cardinality_call(else_branch)
            }
            rumoca_core::Expression::Array { elements, .. }
            | rumoca_core::Expression::Tuple { elements, .. } => {
                elements.iter().any(contains_cardinality_call)
            }
            rumoca_core::Expression::Range {
                start, step, end, ..
            } => {
                contains_cardinality_call(start)
                    || step
                        .as_ref()
                        .is_some_and(|step| contains_cardinality_call(step))
                    || contains_cardinality_call(end)
            }
            rumoca_core::Expression::BuiltinCall { args, .. } => {
                args.iter().any(contains_cardinality_call)
            }
            rumoca_core::Expression::StringConversion { value, format, .. } => {
                contains_cardinality_call(value) || format.operands().any(contains_cardinality_call)
            }
            rumoca_core::Expression::ArrayComprehension {
                expr,
                indices,
                filter,
                ..
            } => {
                contains_cardinality_call(expr)
                    || indices
                        .iter()
                        .any(|index| contains_cardinality_call(&index.range))
                    || filter
                        .as_ref()
                        .is_some_and(|filter| contains_cardinality_call(filter))
            }
            rumoca_core::Expression::Index {
                base, subscripts, ..
            } => {
                contains_cardinality_call(base)
                    || subscripts.iter().any(subscript_contains_cardinality_call)
            }
            rumoca_core::Expression::FieldAccess { base, .. } => contains_cardinality_call(base),
            rumoca_core::Expression::VarRef { subscripts, .. } => {
                subscripts.iter().any(subscript_contains_cardinality_call)
            }
            rumoca_core::Expression::Literal { .. } | rumoca_core::Expression::Empty { .. } => {
                false
            }
        }
    }

    fn subscript_contains_cardinality_call(subscript: &rumoca_core::Subscript) -> bool {
        match subscript {
            rumoca_core::Subscript::Expr { expr, .. } => contains_cardinality_call(expr),
            rumoca_core::Subscript::Index { .. } | rumoca_core::Subscript::Colon { .. } => false,
        }
    }

    #[test]
    fn assert_condition_folds_structural_cardinality_check() {
        let (ctx, prefix) = assert_context();
        let condition = binary_expr(
            rumoca_core::OpBinary::Eq,
            cardinality_expr(&["inPort"]),
            int_expr(1),
        );

        let qualified = qualify_assert_condition(&ctx, &condition, &prefix, None)
            .expect("structural assertion condition should qualify");

        assert!(matches!(
            qualified,
            rumoca_core::Expression::Literal {
                value: rumoca_core::Literal::Boolean(true),
                ..
            }
        ));
    }

    #[test]
    fn assert_condition_rewrites_cardinality_inside_runtime_condition() {
        let (ctx, prefix) = assert_context();
        let cardinality_check = binary_expr(
            rumoca_core::OpBinary::Eq,
            cardinality_expr(&["inPort"]),
            int_expr(1),
        );
        let runtime_check = binary_expr(rumoca_core::OpBinary::Gt, var_expr(&["x"]), int_expr(0));
        let condition = binary_expr(rumoca_core::OpBinary::And, cardinality_check, runtime_check);

        let qualified = qualify_assert_condition(&ctx, &condition, &prefix, None)
            .expect("mixed assertion condition should qualify");

        assert!(
            !contains_cardinality_call(&qualified),
            "cardinality() must not survive into Flat assert conditions"
        );
    }

    #[test]
    fn assert_condition_preserves_runtime_parameter_comparison() {
        let mut ctx = Context::default();
        ctx.values.reals_mut().insert("m.k".to_string(), 1.0);
        let prefix = ast::QualifiedName::from_ident("m");
        let condition = binary_expr(rumoca_core::OpBinary::Gt, var_expr(&["k"]), int_expr(0));

        let qualified = qualify_assert_condition(&ctx, &condition, &prefix, None)
            .expect("runtime parameter assertion condition should qualify");

        assert!(matches!(
            qualified,
            rumoca_core::Expression::Binary {
                op: rumoca_core::OpBinary::Gt,
                ..
            }
        ));
    }
}
