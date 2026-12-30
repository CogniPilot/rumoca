//! Assertion-presence inspection over the existing checked function body.
use super::*;

pub(super) fn unsupported_procedure(span: Span) -> GalecTargetError {
    unsupported(
        "function-procedure",
        "GALEC cannot project an ordered procedure into a value function".to_owned(),
        span,
    )
}

/// Guards and assignments cannot hoist a call across its assertion or procedure.
pub(super) fn expression_calls_function_with_actions<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> bool {
    let mut found = false;
    dae::for_each_expression(view, expression, |_, node| {
        let dae::ExpressionOperation::Call { function, .. } = node.operation() else {
            return;
        };
        found |= view
            .function(function)
            .is_some_and(|body| !matches!(first_function_assertion(body.statements()), Ok(None)));
    });
    found
}

pub(super) fn first_function_assertion(
    statements: dae::FunctionStatements<'_>,
) -> Result<Option<Span>, GalecTargetError> {
    let mut first = None;
    for statement in statements {
        match statement {
            dae::FunctionStatementView::Procedure { provenance, .. } => {
                return Err(unsupported_procedure(provenance.span()));
            }
            // MLS §8.3.7 warning-level assertions have no GALEC representation.
            dae::FunctionStatementView::Assertion {
                level: dae::AssertionLevel::Warning,
                ..
            } => {}
            dae::FunctionStatementView::Assertion { provenance, .. }
            | dae::FunctionStatementView::RequireAssigned { provenance, .. }
            | dae::FunctionStatementView::CarryAssigned { provenance, .. } => {
                first.get_or_insert(provenance.span());
            }
            dae::FunctionStatementView::For { statements, .. } => {
                first = first.or(first_function_assertion(statements)?);
            }
            dae::FunctionStatementView::Conditional { conditional } => {
                for branch in conditional
                    .branches()
                    .chain(std::iter::once(conditional.fallback()))
                {
                    first = first.or(first_function_assertion(branch.statements())?);
                }
            }
            dae::FunctionStatementView::Assignment { .. }
            | dae::FunctionStatementView::AssignmentGroup { .. } => {}
        }
    }
    Ok(first)
}
