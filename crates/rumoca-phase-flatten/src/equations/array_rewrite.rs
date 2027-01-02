//! Rebuild the value operands common to equation array passes. Each pass
//! owns binding forms. Reference targets and subscript domains stay intact.

use rumoca_core::Span;
use rumoca_ir_ast::Expression;
use std::sync::Arc;

/// Rebuild one value layer. Callers handle reductions before descending and
/// decide which span owns a conditional synthesized during expansion.
pub(super) fn map_values<E>(
    expr: &Expression,
    span: Span,
    rewrite: impl Fn(&Expression) -> Result<Expression, E>,
) -> Result<Expression, E> {
    use Expression::*;
    let child = |value: &Arc<Expression>| rewrite(value).map(Arc::new);
    let list = |values: &[Expression]| values.iter().map(&rewrite).collect::<Result<Vec<_>, E>>();
    Ok(match expr {
        Binary { op, lhs, rhs, .. } => Binary {
            op: op.clone(),
            lhs: child(lhs)?,
            rhs: child(rhs)?,
            span,
        },
        Unary { op, rhs, .. } => Unary {
            op: op.clone(),
            rhs: child(rhs)?,
            span,
        },
        Parenthesized { inner, .. } => Parenthesized {
            inner: child(inner)?,
            span,
        },
        Range {
            start, step, end, ..
        } => Range {
            start: child(start)?,
            step: step.as_ref().map(child).transpose()?,
            end: child(end)?,
            span,
        },
        FunctionCall {
            comp,
            args,
            is_partial_application,
            ..
        } => FunctionCall {
            comp: comp.clone(),
            args: list(args)?,
            is_partial_application: *is_partial_application,
            span,
        },
        If {
            branches,
            else_branch,
            ..
        } => If {
            branches: branches
                .iter()
                .map(|(cond, value)| Ok((rewrite(cond)?, rewrite(value)?)))
                .collect::<Result<_, E>>()?,
            else_branch: child(else_branch)?,
            span,
        },
        Array { elements, kind, .. } => Array {
            elements: list(elements)?,
            kind: *kind,
            span,
        },
        Tuple { elements, .. } => Tuple {
            elements: list(elements)?,
            span,
        },
        ArrayIndex {
            base, subscripts, ..
        } => ArrayIndex {
            base: child(base)?,
            subscripts: subscripts.clone(),
            span,
        },
        FieldAccess {
            base,
            field,
            field_def_id,
            ..
        } => FieldAccess {
            base: child(base)?,
            field: field.clone(),
            field_def_id: *field_def_id,
            span,
        },
        ArrayComprehension { .. }
        | NamedArgument { .. }
        | Modification { .. }
        | ClassModification { .. }
        | ComponentReference(_)
        | Terminal { .. }
        | Empty { .. } => expr.clone(),
    })
}
