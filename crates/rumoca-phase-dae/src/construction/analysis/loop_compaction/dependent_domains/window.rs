//! Preserve a bounded moving window as an offset domain during DAE lowering.

use super::*;
use crate::construction::function_shapes::exact_range_distance;
use rumoca_core::{DefId, ForIndex, IndexBinderProvenance, Statement};

pub(super) struct Window {
    pub axis: rumoca_core::ForIndex,
    pub select: Expression,
    coordinate: Expression,
    original: DefId,
}

impl Window {
    pub(super) fn of(
        index: &ForIndex,
        envelope: &DependentEnvelope,
        shapes: &ShapeEnvironment,
        span: Span,
        proven_end: Option<&Expression>,
    ) -> Option<Self> {
        let IndexBinderProvenance::Source(original) = index.binder else {
            return None;
        };
        let Expression::Range { start, end, .. } = &index.range else {
            return None;
        };
        if envelope.step != 1 {
            return None;
        }
        let (min_start, max_start) = total_bounds(start, shapes)?;
        let (_, max_end) = total_bounds(end, shapes)?;
        let last = maximum_offset(start, proven_end.unwrap_or(end), shapes)?;
        if min_start < envelope.lower
            || max_end > envelope.upper
            || last < 0
            || last >= max_end.checked_sub(min_start)?
        {
            return None;
        }

        // Keep even the unselected coordinates inside the original domain.
        // A clipped window can move left and skip its leading coordinates
        // while visiting the same active points in the same order.
        let latest_base = max_end.checked_sub(last)?;
        let shifted = max_start > latest_base;
        let base = if shifted {
            Expression::BuiltinCall {
                function: BuiltinFunction::Min,
                args: vec![
                    (**start).clone(),
                    Expression::Literal {
                        value: Literal::Integer(latest_base),
                        span,
                    },
                ],
                span,
            }
        } else {
            (**start).clone()
        };
        let name = format!("__rumoca_range_offset_{}", span.start.0);
        let offset = Expression::VarRef {
            name: Reference::generated(&name),
            subscripts: Vec::new(),
            span,
        };
        let coordinate = binary(OpBinary::Add, base, offset, span);
        let upper = binary(OpBinary::Le, coordinate.clone(), (**end).clone(), span);
        let select = if shifted {
            let lower = binary(OpBinary::Ge, coordinate.clone(), (**start).clone(), span);
            binary(OpBinary::And, lower, upper, span)
        } else {
            upper
        };
        Some(Self {
            axis: rumoca_core::ForIndex {
                binder: IndexBinderProvenance::Generated,
                ident: name,
                range: integer_range(0, last, span),
            },
            select,
            coordinate,
            original,
        })
    }

    pub(super) fn rewrite(
        &mut self,
        equations: &[rumoca_core::Statement],
    ) -> Vec<rumoca_core::Statement> {
        self.rewrite_statements(equations)
    }
}

fn total_bounds(expression: &Expression, shapes: &ShapeEnvironment) -> Option<(i64, i64)> {
    match expression {
        Expression::Literal {
            value: Literal::Integer(_),
            ..
        } => {}
        Expression::VarRef {
            name, subscripts, ..
        } if subscripts.is_empty()
            && name.component_ref().is_none_or(|reference| {
                reference.parts().iter().all(|part| part.subs.is_empty())
            }) => {}
        Expression::Binary {
            op: OpBinary::Add | OpBinary::Sub | OpBinary::Mul,
            lhs,
            rhs,
            ..
        } => {
            total_bounds(lhs, shapes)?;
            total_bounds(rhs, shapes)?;
        }
        Expression::BuiltinCall {
            function: BuiltinFunction::Min,
            args,
            ..
        } => {
            let [left, right] = args.as_slice() else {
                return None;
            };
            total_bounds(left, shapes)?;
            total_bounds(right, shapes)?;
        }
        _ => return None,
    }
    let (lower, upper) = shapes.proven_integer_interval(expression).bounds()?;
    i32::try_from(lower).ok()?;
    i32::try_from(upper).ok()?;
    Some((lower, upper))
}

pub(super) fn masked<'a>(
    index: &ForIndex,
    statements: &'a [Statement],
    previous: Option<&Statement>,
    envelope: &DependentEnvelope,
    shapes: &ShapeEnvironment,
    span: Span,
) -> Option<(Window, &'a [Statement])> {
    let [
        Statement::If {
            cond_blocks,
            else_block: None,
            ..
        },
    ] = statements
    else {
        return None;
    };
    let [branch] = cond_blocks.as_slice() else {
        return None;
    };
    let Expression::Binary {
        op: OpBinary::And,
        lhs,
        rhs,
        ..
    } = &branch.cond
    else {
        return None;
    };
    let start = selector_bound(index, OpBinary::Ge, lhs)?;
    let end = selector_bound(index, OpBinary::Le, rhs)?;
    let binder = VarName::new(&index.ident);
    if [start, end]
        .iter()
        .any(|bound| super::super::loop_local_substitution::expression_reads_name(bound, &binder))
    {
        return None;
    }
    let range = Expression::Range {
        start: Box::new(start.clone()),
        end: Box::new(end.clone()),
        step: None,
        span,
    };
    require_entry_invariant_range(&range, &branch.stmts, span).ok()?;
    let range = ForIndex {
        range,
        ..index.clone()
    };
    let proven_end = preceding_definition(end, previous);
    let window = Window::of(&range, envelope, shapes, span, proven_end)?;
    Some((window, &branch.stmts))
}

fn selector_bound<'a>(
    index: &ForIndex,
    comparison: OpBinary,
    expression: &'a Expression,
) -> Option<&'a Expression> {
    let IndexBinderProvenance::Source(id) = index.binder else {
        return None;
    };
    let Expression::Binary { op, lhs, rhs, .. } = expression else {
        return None;
    };
    let Expression::VarRef {
        name, subscripts, ..
    } = lhs.as_ref()
    else {
        return None;
    };
    (op == &comparison && subscripts.is_empty() && name.target_def_id() == Some(id))
        .then_some(rhs.as_ref())
}

fn preceding_definition<'a>(
    end: &Expression,
    previous: Option<&'a Statement>,
) -> Option<&'a Expression> {
    let Expression::VarRef {
        name, subscripts, ..
    } = end
    else {
        return None;
    };
    let Statement::Assignment { comp, value, .. } = previous? else {
        return None;
    };
    let [part] = comp.parts() else {
        return None;
    };
    (subscripts.is_empty()
        && part.subs.is_empty()
        && name.target_def_id() == Some(part.def_id)
        && !super::super::loop_local_substitution::expression_reads_name(value, name.var_name()))
    .then_some(value)
}

fn maximum_offset(start: &Expression, end: &Expression, shapes: &ShapeEnvironment) -> Option<i64> {
    match end {
        Expression::BuiltinCall {
            function: BuiltinFunction::Min,
            args,
            ..
        } if args.len() == 2 => args
            .iter()
            .filter_map(|arg| exact_range_distance(start, arg, shapes))
            .min(),
        _ => exact_range_distance(start, end, shapes),
    }
}

fn binary(op: OpBinary, lhs: Expression, rhs: Expression, span: Span) -> Expression {
    Expression::Binary {
        op,
        lhs: Box::new(lhs),
        rhs: Box::new(rhs),
        span,
    }
}

impl ExpressionRewriter for Window {
    fn rewrite_var_ref_expression(
        &mut self,
        name: &Reference,
        subscripts: &[Subscript],
        span: Span,
    ) -> Expression {
        if subscripts.is_empty() && name.target_def_id() == Some(self.original) {
            return self.coordinate.clone();
        }
        Expression::VarRef {
            name: self.rewrite_reference(name),
            subscripts: self.rewrite_subscripts(subscripts),
            span,
        }
    }
}

impl StatementRewriter for Window {}
