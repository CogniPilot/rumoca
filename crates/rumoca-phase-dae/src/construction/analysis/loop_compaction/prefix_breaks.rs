//! Exact finite prefixes selected by a leading, settled binder-only break,
//! and run-time prefixes selected by a leading break on an Integer input.

#[cfg(test)]
mod tests;

use super::super::function_ranges::static_integer_expression;
use super::super::function_returns::{contains_return, statements_break};
use super::*;
use rumoca_core::{Literal, OpBinary, Progression, Statement};

pub(super) fn truncate_prefix_breaks(
    statements: &[Statement],
    bounds: &RuntimeBounds,
) -> Vec<Statement> {
    PrefixBreaks { bounds }.rewrite_statements(statements)
}

/// The scalar Integer inputs of a function that no loop of its body binds.
///
/// A function never assigns its inputs, so each is one value for the whole
/// body: unchanged between the passes of any loop, read without a call, and
/// never NaN. A leading `if i > n then break` on such an `n` therefore keeps
/// breaking on every pass after the first that breaks.
pub(super) struct RuntimeBounds(HashSet<String>);

impl RuntimeBounds {
    pub(super) fn of(
        function: &rumoca_core::Function,
        flat: &flat::Model,
        statements: &[Statement],
    ) -> Self {
        let mut binders = HashSet::new();
        loop_binders(statements, &mut binders);
        Self(
            function
                .inputs
                .iter()
                .filter(|input| {
                    input.effective_type.dimensions().is_empty()
                        && effective_function_scalar_type(flat, input)
                            == Some(dae::ScalarType::Integer)
                        && !binders.contains(input.name.as_str())
                })
                .map(|input| input.name.clone())
                .collect(),
        )
    }

    #[cfg(test)]
    pub(super) fn of_names(names: &[&str]) -> Self {
        Self(names.iter().map(|name| (*name).to_owned()).collect())
    }

    fn admits(&self, expression: &Expression) -> bool {
        matches!(expression, Expression::VarRef { name, subscripts, .. }
            if subscripts.is_empty() && self.0.contains(name.as_str()))
    }
}

fn loop_binders(statements: &[Statement], binders: &mut HashSet<String>) {
    for statement in statements {
        match statement {
            Statement::For {
                indices, equations, ..
            } => {
                binders.extend(indices.iter().map(|index| index.ident.to_string()));
                loop_binders(equations, binders);
            }
            Statement::While { block, .. } => loop_binders(&block.stmts, binders),
            Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                for block in cond_blocks {
                    loop_binders(&block.stmts, binders);
                }
                loop_binders(else_block.as_deref().unwrap_or_default(), binders);
            }
            _ => {}
        }
    }
}

struct PrefixBreaks<'b> {
    bounds: &'b RuntimeBounds,
}

impl ExpressionRewriter for PrefixBreaks<'_> {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
}

impl StatementRewriter for PrefixBreaks<'_> {
    fn rewrite_statements(&mut self, statements: &[Statement]) -> Vec<Statement> {
        statements
            .iter()
            .filter_map(|statement| truncate_loop(self.walk_statement(statement), self.bounds))
            .collect()
    }
}

/// A proof of the exact source-domain prefix before its first break.
///
/// Only the loop's own binder and settled numeric literals are inspected. The
/// break must be the first action, so truncation omits no executed prefix and
/// evaluates no suffix on the breaking iteration. Unsupported conditions keep
/// their source and reach the ordinary typed statement refusal.
struct Prefix {
    last: Option<i64>,
}

fn truncate_loop(mut statement: Statement, bounds: &RuntimeBounds) -> Option<Statement> {
    let Statement::For {
        indices, equations, ..
    } = &mut statement
    else {
        return Some(statement);
    };
    let [index] = indices.as_mut_slice() else {
        return Some(statement);
    };
    let Some(condition) = equations.first().and_then(break_condition) else {
        return Some(statement);
    };
    let Some(prefix) = prove_prefix(index, condition) else {
        if let Some((selection, span)) = runtime_selection(index, condition, bounds) {
            select_runtime_prefix(equations, selection, span);
        }
        return Some(statement);
    };
    let last = prefix.last?;
    let Expression::Range { end, span, .. } = &mut index.range else {
        unreachable!("prefix proof requires an Integer range")
    };
    **end = Expression::Literal {
        value: Literal::Integer(last),
        span: *span,
    };
    equations.remove(0);
    Some(statement)
}

/// `i <= n` for a leading `if i > n then break` (or `n < i`) on an ascending
/// loop, `n` an Integer input [`RuntimeBounds`] admits.
///
/// The break is the loop's first action, so a pass that breaks executes
/// nothing, and `i` ascends while `n` stays one Integer, so every later pass
/// would break as well. Selecting the rest of the body by `i <= n` runs the
/// same passes with the same effects, and `loop_exit` ends the fold at the
/// first unselected pass. For an Integer `n`, `i <= n` is exactly
/// `not (i > n)`; reading `n` cannot fault.
fn runtime_selection(
    index: &rumoca_core::ForIndex,
    condition: &Expression,
    bounds: &RuntimeBounds,
) -> Option<(Expression, Span)> {
    let Expression::Range { step, .. } = &index.range else {
        return None;
    };
    if step
        .as_deref()
        .is_some_and(|step| literal_integer(step).is_none_or(|step| step <= 0))
    {
        return None;
    }
    let Expression::Binary { op, lhs, rhs, span } = condition else {
        return None;
    };
    let own_binder = |expression: &Expression| {
        matches!(expression, Expression::VarRef { name, subscripts, .. }
            if name.as_str() == index.ident.as_str() && subscripts.is_empty())
    };
    let (binder, bound) = match op {
        OpBinary::Gt => (lhs, rhs),
        OpBinary::Lt => (rhs, lhs),
        _ => return None,
    };
    (own_binder(binder) && bounds.admits(bound)).then(|| {
        let selection = Expression::Binary {
            op: OpBinary::Le,
            lhs: binder.clone(),
            rhs: bound.clone(),
            span: *span,
        };
        (selection, *span)
    })
}

/// Replace the leading break by a selection of the rest of the body, when the
/// rest cannot leave this loop: no `break` at this loop's level (a `break` in
/// a nested loop leaves only that loop) and no `return` at any depth.
fn select_runtime_prefix(equations: &mut Vec<Statement>, selection: Expression, span: Span) {
    let rest = &equations[1..];
    if statements_break(rest) || contains_return(rest) {
        return;
    }
    let rest = equations.split_off(1);
    *equations = vec![Statement::If {
        cond_blocks: vec![rumoca_core::StatementBlock {
            cond: selection,
            stmts: rest,
        }],
        else_block: None,
        span,
    }];
}

fn break_condition(statement: &Statement) -> Option<&Expression> {
    let Statement::If {
        cond_blocks,
        else_block: None,
        ..
    } = statement
    else {
        return None;
    };
    let [block] = cond_blocks.as_slice() else {
        return None;
    };
    matches!(block.stmts.as_slice(), [Statement::Break { .. }]).then_some(&block.cond)
}

fn literal_integer(expression: &Expression) -> Option<i64> {
    static_integer_expression(expression, &HashMap::new())
}

fn prove_prefix(index: &rumoca_core::ForIndex, condition: &Expression) -> Option<Prefix> {
    let Expression::Range {
        start, step, end, ..
    } = &index.range
    else {
        return None;
    };
    let first = literal_integer(start)?;
    let stride = match step.as_deref() {
        Some(step) => literal_integer(step)?,
        None => 1,
    };
    let (operator, threshold) = binder_comparison(condition, &index.ident)?;
    let domain = checked_progression(first, stride, literal_integer(end)?)?;
    if domain.is_empty() {
        return Some(Prefix { last: None });
    }
    let stop = first_break(domain, first, stride, operator, threshold)?;
    let last = match stop {
        Some(value) if value == first => None,
        Some(value) => Some(value.checked_sub(stride)?),
        None if stride > 0 => domain.last(),
        None => domain.first(),
    };
    Some(Prefix { last })
}

fn binder_comparison(condition: &Expression, binder: &str) -> Option<(OpBinary, i64)> {
    let Expression::Binary { op, lhs, rhs, .. } = condition else {
        return None;
    };
    if !op.is_relational() {
        return None;
    }
    let own_binder = |expression: &Expression| {
        matches!(expression,
        Expression::VarRef { name, subscripts, .. }
            if name.as_str() == binder && subscripts.is_empty())
    };
    if own_binder(lhs) {
        return Some((op.clone(), literal_integer(rhs)?));
    }
    if !own_binder(rhs) {
        return None;
    }
    let reversed = match op {
        OpBinary::Eq => OpBinary::Eq,
        OpBinary::Neq => OpBinary::Neq,
        OpBinary::Lt => OpBinary::Gt,
        OpBinary::Le => OpBinary::Ge,
        OpBinary::Gt => OpBinary::Lt,
        OpBinary::Ge => OpBinary::Le,
        _ => return None,
    };
    Some((reversed, literal_integer(lhs)?))
}

/// Locate the first satisfying point using compact set intersection, retaining
/// the source's execution direction rather than the set's ascending order.
fn first_break(
    domain: Progression,
    first: i64,
    stride: i64,
    operator: OpBinary,
    threshold: i64,
) -> Option<Option<i64>> {
    let (lower, upper) = (domain.first()?, domain.last()?);
    let interval = match operator {
        OpBinary::Eq => Progression::single(threshold),
        OpBinary::Neq if first != threshold => return Some(Some(first)),
        OpBinary::Neq if domain.len() == 1 => return Some(None),
        OpBinary::Neq => return Some(Some(first.checked_add(stride)?)),
        OpBinary::Lt => match threshold.checked_sub(1) {
            Some(limit) => checked_progression(lower, 1, upper.min(limit))?,
            None => return Some(None),
        },
        OpBinary::Le => checked_progression(lower, 1, upper.min(threshold))?,
        OpBinary::Gt => match threshold.checked_add(1) {
            Some(limit) => checked_progression(lower.max(limit), 1, upper)?,
            None => return Some(None),
        },
        OpBinary::Ge => checked_progression(lower.max(threshold), 1, upper)?,
        _ => return None,
    };
    let broken = domain.intersect(interval)?;
    Some(if stride > 0 {
        broken.first()
    } else {
        broken.last()
    })
}

fn checked_progression(lower: i64, step: i64, upper: i64) -> Option<Progression> {
    let domain = StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: String::new(),
            lower,
            upper,
            step,
        }],
    };
    i64::try_from(domain.scalar_count().ok()?).ok()?;
    Progression::range(lower, step, upper)
}
