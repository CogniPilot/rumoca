//! Actions in if-equation branches (MLS §§8.3.4, 8.3.7–8). A branch holds
//! while its condition holds and every preceding condition is false. Use
//! that predicate both for the termination event and for guarded checks.

use std::sync::Arc;

use rumoca_ir_ast as ast;

use super::assert_equations::{is_assert_function_call, is_evaluated_call_equation};
use super::{FlattenedEquations, expand_if_equation, flatten_equations_list};
use crate::{Context, FlattenError, qualify_expression_imports_with_def_map_ctx};

type ActionSplit = (
    Vec<ast::EquationBlock>,
    Option<Vec<ast::Equation>>,
    Vec<(ast::Expression, Vec<ast::Equation>)>,
);

pub(super) fn split_branch_terminates(
    ctx: &Context,
    cond_blocks: &[ast::EquationBlock],
    else_block: &Option<Vec<ast::Equation>>,
) -> Option<ActionSplit> {
    split_actions(cond_blocks, else_block, |equation| {
        matches!(equation, ast::Equation::FunctionCall { comp, .. }
            if ctx.predefined_intrinsics.is_termination(comp.target_def_id()))
    })
}

fn is_check(ctx: &Context, equation: &ast::Equation) -> bool {
    match equation {
        ast::Equation::Assert { .. } => true,
        ast::Equation::FunctionCall { comp, .. } => {
            is_assert_function_call(ctx, comp) || is_evaluated_call_equation(ctx, comp)
        }
        _ => false,
    }
}

fn not(condition: &ast::Expression) -> ast::Expression {
    ast::Expression::Unary {
        op: rumoca_core::OpUnary::Not,
        rhs: Arc::new(condition.clone()),
        span: condition.span(),
    }
}

fn and(lhs: ast::Expression, rhs: ast::Expression) -> ast::Expression {
    ast::Expression::Binary {
        op: rumoca_core::OpBinary::And,
        span: rhs.span(),
        lhs: Arc::new(lhs),
        rhs: Arc::new(rhs),
    }
}

/// Group direct actions by their branch guard and keep the remaining
/// equations under the original conditions.
fn split_actions(
    cond_blocks: &[ast::EquationBlock],
    else_block: &Option<Vec<ast::Equation>>,
    select: impl Fn(&ast::Equation) -> bool + Copy,
) -> Option<ActionSplit> {
    let has_action = |equations: &[ast::Equation]| equations.iter().any(select);
    if !cond_blocks.iter().any(|block| has_action(&block.eqs))
        && !else_block.as_deref().is_some_and(has_action)
    {
        return None;
    }
    let mut actions = Vec::new();
    // "No branch before this one holds."
    let mut none_before: Option<ast::Expression> = None;
    let mut rest_blocks = Vec::with_capacity(cond_blocks.len());
    for block in cond_blocks {
        let (lifted, rest): (Vec<_>, Vec<_>) = block.eqs.iter().cloned().partition(select);
        let taken = match &none_before {
            None => block.cond.clone(),
            Some(before) => and(before.clone(), block.cond.clone()),
        };
        if !lifted.is_empty() {
            actions.push((taken, lifted));
        }
        none_before = Some(match none_before {
            None => not(&block.cond),
            Some(before) => and(before, not(&block.cond)),
        });
        rest_blocks.push(ast::EquationBlock {
            cond: block.cond.clone(),
            eqs: rest,
        });
    }
    let rest_else = else_block.as_ref().map(|equations| {
        let (lifted, rest): (Vec<_>, Vec<_>) = equations.iter().cloned().partition(select);
        if let Some(taken) = &none_before
            && !lifted.is_empty()
        {
            actions.push((taken.clone(), lifted));
        }
        rest
    });
    Some((rest_blocks, rest_else, actions))
}

/// The if-equation with the checks in its branches lifted out and each of
/// their assertions guarded by its branch's condition, or None when no branch
/// has a check.
pub(super) fn lift_branch_checks(
    ctx: &Context,
    cond_blocks: &[ast::EquationBlock],
    else_block: &Option<Vec<ast::Equation>>,
    prefix: &ast::QualifiedName,
    span: rumoca_core::Span,
    origin: &rumoca_ir_flat::EquationOrigin,
    def_map: Option<&crate::ResolveDefMap>,
) -> Result<Option<FlattenedEquations>, FlattenError> {
    let Some((rest_blocks, rest_else, checks)) =
        split_actions(cond_blocks, else_block, |eq| is_check(ctx, eq))
    else {
        return Ok(None);
    };
    let mut flattened =
        expand_if_equation(ctx, &rest_blocks, &rest_else, prefix, span, origin, def_map)?;
    for (taken, equations) in checks {
        let mut lowered = flatten_equations_list(ctx, &equations, prefix, span, origin, def_map)?;
        let guard = qualify_expression_imports_with_def_map_ctx(
            &taken,
            prefix,
            &ctx.current_imports,
            def_map,
            ctx,
            None,
        )?;
        lowered.assert_equations = std::mem::take(&mut lowered.assert_equations)
            .into_iter()
            .map(|assertion| assertion.guarded_by(guard.clone()))
            .collect();
        flattened.append(lowered);
    }
    Ok(Some(flattened))
}
