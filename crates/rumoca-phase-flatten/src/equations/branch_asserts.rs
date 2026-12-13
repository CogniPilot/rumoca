//! Checks standing directly in a branch of an if-equation whose condition is
//! not known at translation (MLS §8.3.4): an `assert(..)` (§8.3.7) and a
//! function called as an equation for its effect (§8.3, evaluated so the
//! assertions in it run). A branch's equations become conditional
//! residuals, which a check is none of, so both were left out without a word
//! and the run went on past a failed check. They are lifted out of the
//! branch, and each assertion they lower to holds only while its branch is
//! taken: `not taken or condition`, where `taken` is the branch's own
//! condition and none before it.

use std::sync::Arc;

use rumoca_ir_ast as ast;

use super::assert_equations::{is_assert_function_call, is_evaluated_call_equation};
use super::{FlattenedEquations, expand_if_equation, flatten_equations_list};
use crate::{Context, FlattenError, qualify_expression_imports_with_def_map_ctx};

/// The checks of each branch, with the condition the branch is taken under.
pub(super) type BranchChecks = Vec<(ast::Expression, Vec<ast::Equation>)>;

type CheckSplit = (
    Vec<ast::EquationBlock>,
    Option<Vec<ast::Equation>>,
    BranchChecks,
);

fn is_check(equation: &ast::Equation) -> bool {
    match equation {
        ast::Equation::Assert { .. } => true,
        ast::Equation::FunctionCall { comp, .. } => {
            is_assert_function_call(comp) || is_evaluated_call_equation(comp)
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

/// The checks that stand directly in an if-equation's branches, grouped by
/// the condition their branch is taken under, and the if-equation without
/// them. None: no branch has one.
pub(super) fn split_branch_checks(
    cond_blocks: &[ast::EquationBlock],
    else_block: &Option<Vec<ast::Equation>>,
) -> Option<CheckSplit> {
    let has_check = |equations: &[ast::Equation]| equations.iter().any(is_check);
    if !cond_blocks.iter().any(|block| has_check(&block.eqs))
        && !else_block.as_deref().is_some_and(has_check)
    {
        return None;
    }
    let mut checks = Vec::new();
    // "No branch before this one holds."
    let mut none_before: Option<ast::Expression> = None;
    let mut rest_blocks = Vec::with_capacity(cond_blocks.len());
    for block in cond_blocks {
        let (lifted, rest): (Vec<_>, Vec<_>) = block.eqs.iter().cloned().partition(is_check);
        let taken = match &none_before {
            None => block.cond.clone(),
            Some(before) => and(before.clone(), block.cond.clone()),
        };
        if !lifted.is_empty() {
            checks.push((taken, lifted));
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
        let (lifted, rest): (Vec<_>, Vec<_>) = equations.iter().cloned().partition(is_check);
        if let Some(taken) = &none_before
            && !lifted.is_empty()
        {
            checks.push((taken.clone(), lifted));
        }
        rest
    });
    Some((rest_blocks, rest_else, checks))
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
    let Some((rest_blocks, rest_else, checks)) = split_branch_checks(cond_blocks, else_block)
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
