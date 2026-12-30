//! Rewriting every expression a Flat model holds, through one list of the
//! places an expression can be, so no pass forgets one.

use rumoca_core::{FallibleExpressionRewriter, FallibleStatementRewriter};

pub fn rewrite_model_expressions<R: FallibleStatementRewriter>(
    flat: &mut crate::Model,
    rewriter: &mut R,
) -> Result<(), R::Error> {
    // Each shared call is rewritten once here; the field reads of it in the
    // bindings below keep pointing at it (MLS §7.2.3).
    for entry in flat.call_results.iter_mut() {
        entry.call = rewriter.rewrite_expression(&entry.call)?;
    }
    for variable in flat.variables.values_mut() {
        for expression in [
            &mut variable.binding,
            &mut variable.start,
            &mut variable.min,
            &mut variable.max,
            &mut variable.nominal,
        ]
        .into_iter()
        .flatten()
        {
            *expression = rewriter.rewrite_expression(expression)?;
        }
    }
    for equation in flat
        .equations
        .iter_mut()
        .chain(flat.initial_equations.iter_mut())
    {
        equation.residual = rewriter.rewrite_expression(&equation.residual)?;
    }
    rewrite_structured_templates(flat, rewriter)?;
    rewrite_assertions(&mut flat.assert_equations, rewriter)?;
    rewrite_assertions(&mut flat.initial_assert_equations, rewriter)?;
    for algorithm in flat
        .algorithms
        .iter_mut()
        .chain(flat.initial_algorithms.iter_mut())
    {
        algorithm.statements = rewriter.rewrite_statements(&algorithm.statements)?;
    }
    for chain in &mut flat.when_chains {
        for branch in chain.branches_mut() {
            branch.condition = rewriter.rewrite_expression(&branch.condition)?;
            rewrite_when_equations(&mut branch.equations, rewriter)?;
        }
    }
    rewrite_function_expressions(flat, rewriter)
}

fn rewrite_structured_templates<R: FallibleStatementRewriter>(
    flat: &mut crate::Model,
    rewriter: &mut R,
) -> Result<(), R::Error> {
    for family in flat
        .structured_equations
        .iter_mut()
        .chain(flat.initial_structured_equations.iter_mut())
    {
        let Some(template) = family.template.as_mut() else {
            continue;
        };
        template.body = rewriter.rewrite_expressions(&template.body)?;
    }
    Ok(())
}

fn rewrite_assertions<R: FallibleStatementRewriter>(
    assertions: &mut [crate::AssertEquation],
    rewriter: &mut R,
) -> Result<(), R::Error> {
    for assertion in assertions {
        assertion.condition = rewriter.rewrite_expression(&assertion.condition)?;
        assertion.message = rewriter.rewrite_expression(&assertion.message)?;
        if let Some(level) = assertion.level.as_mut() {
            *level = rewriter.rewrite_expression(level)?;
        }
    }
    Ok(())
}

fn rewrite_when_equations<R: FallibleStatementRewriter>(
    equations: &mut [crate::WhenEquation],
    rewriter: &mut R,
) -> Result<(), R::Error> {
    for equation in equations {
        match equation {
            crate::WhenEquation::Assign { value, .. }
            | crate::WhenEquation::AssignElement { value, .. }
            | crate::WhenEquation::Reinit { value, .. } => {
                *value = rewriter.rewrite_expression(value)?;
            }
            crate::WhenEquation::Assert {
                condition,
                message,
                level,
                ..
            } => {
                *condition = rewriter.rewrite_expression(condition)?;
                *message = rewriter.rewrite_expression(message)?;
                if let Some(level) = level.as_deref_mut() {
                    *level = rewriter.rewrite_expression(level)?;
                }
            }
            crate::WhenEquation::Terminate { message, .. } => {
                *message = rewriter.rewrite_expression(message)?;
            }
            crate::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => {
                for (condition, branch_equations) in branches {
                    *condition = rewriter.rewrite_expression(condition)?;
                    rewrite_when_equations(branch_equations, rewriter)?;
                }
                if let Some(else_branch) = else_branch {
                    rewrite_when_equations(else_branch, rewriter)?;
                }
            }
            crate::WhenEquation::Invoke { function, .. }
            | crate::WhenEquation::FunctionCallOutputs { function, .. } => {
                *function = rewriter.rewrite_expression(function)?;
            }
        }
    }
    Ok(())
}

fn rewrite_function_expressions<R: FallibleStatementRewriter>(
    flat: &mut crate::Model,
    rewriter: &mut R,
) -> Result<(), R::Error> {
    for function in flat.functions.values_mut() {
        for parameter in function
            .inputs
            .iter_mut()
            .chain(function.outputs.iter_mut())
            .chain(function.locals.iter_mut())
        {
            for expression in [
                &mut parameter.default,
                &mut parameter.min,
                &mut parameter.max,
            ]
            .into_iter()
            .flatten()
            {
                *expression = rewriter.rewrite_expression(expression)?;
            }
            for expression in parameter
                .shape_expr
                .iter_mut()
                .filter_map(subscript_expression_mut)
            {
                **expression = rewriter.rewrite_expression(expression)?;
            }
        }
        function.body = rewriter.rewrite_statements(&function.body)?;
    }
    Ok(())
}

fn subscript_expression_mut(
    subscript: &mut rumoca_core::Subscript,
) -> Option<&mut Box<rumoca_core::Expression>> {
    match subscript {
        rumoca_core::Subscript::Expr { expr, .. } => Some(expr),
        rumoca_core::Subscript::Index { .. } | rumoca_core::Subscript::Colon { .. } => None,
    }
}

/// `flat` with every read of a shared call replaced by the call itself and
/// no entries left: the spelling Flat had before shared calls (MLS §7.2.3).
pub fn inline_call_results(flat: &mut crate::Model) {
    if flat.call_results.is_empty() {
        return;
    }
    let calls = std::mem::take(&mut flat.call_results);
    match rewrite_model_expressions(flat, &mut Inline { calls: &calls }) {
        Ok(()) => {}
        Err(never) => match never {},
    }
}

struct Inline<'a> {
    calls: &'a crate::CallResults,
}

impl FallibleExpressionRewriter for Inline<'_> {
    type Error = std::convert::Infallible;

    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> Result<rumoca_core::Expression, Self::Error> {
        match self.calls.get(id) {
            Some(entry) => self.rewrite_expression(&entry.call),
            None => Ok(rumoca_core::Expression::CallResult { id, span }),
        }
    }
}

impl FallibleStatementRewriter for Inline<'_> {}
