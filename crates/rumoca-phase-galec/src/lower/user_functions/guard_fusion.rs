//! Fuse equivalent guards only when the intervening values and signal order permit it.

use super::value_dependencies::{collect_defined_names, expression_has_call, statement_depends_on};
use crate::lower::expression_helpers::any_expression;
use crate::lower::{Span, gast};

pub(in crate::lower) fn fuse_guarded_tensor_loop(
    before: Vec<gast::Spanned<gast::Statement>>,
    body: Vec<gast::Spanned<gast::Statement>>,
    iterators: &[gast::Name],
    extents: &[u32],
    span: Span,
) -> Option<Vec<gast::Spanned<gast::Statement>>> {
    let [before] = before.as_slice() else {
        return None;
    };
    let (body_guard, tail) = body.split_first()?;
    let before = flatten_total_guard(before)?;
    let body = flatten_total_guard(body_guard)?;
    if before.branches.len() != body.branches.len()
        || before
            .branches
            .iter()
            .zip(&body.branches)
            .any(|(lhs, rhs)| lhs.condition != rhs.condition)
    {
        return None;
    }
    let branches = before
        .branches
        .into_iter()
        .zip(body.branches)
        .map(|(before, body)| gast::IfBranch {
            condition: before.condition,
            body: guarded_tensor_branch(before.body, body.body, tail, iterators, extents, span),
            span: before.span,
        })
        .collect();
    let else_body = guarded_tensor_branch(
        before.fallback,
        body.fallback,
        tail,
        iterators,
        extents,
        span,
    );
    Some(vec![gast::Spanned::new(
        gast::Statement::If(gast::IfStatement::new(branches, Some(else_body))),
        span,
    )])
}

struct TotalGuard {
    branches: Vec<gast::IfBranch>,
    fallback: Vec<gast::Spanned<gast::Statement>>,
}

fn flatten_total_guard(statement: &gast::Spanned<gast::Statement>) -> Option<TotalGuard> {
    let gast::Statement::If(value) = &statement.node else {
        return None;
    };
    let mut branches = value.branches.clone();
    let fallback = value.else_body.clone()?;
    if let Some((nested, suffix)) = fallback.split_first()
        && matches!(nested.node, gast::Statement::If(_))
    {
        let mut nested = flatten_total_guard(nested)?;
        for branch in &mut nested.branches {
            branch.body.extend_from_slice(suffix);
        }
        nested.fallback.extend_from_slice(suffix);
        branches.extend(nested.branches);
        return Some(TotalGuard {
            branches,
            fallback: nested.fallback,
        });
    }
    Some(TotalGuard { branches, fallback })
}

/// Merge `statement` into the newest earlier guard it can legally join.
///
/// A merge is legal only when the guards are equivalent and `statement` may
/// cross every statement between them, so the move cannot change order of
/// effects. Returns whether `statement` was consumed.
fn merge_into_equivalent_guard(
    merged: &mut [gast::Spanned<gast::Statement>],
    statement: &gast::Spanned<gast::Statement>,
) -> bool {
    for destination in (0..merged.len()).rev() {
        if !equivalent_total_guards(&merged[destination], statement)
            || !merged[destination + 1..]
                .iter()
                .all(|middle| guard_crosses(statement, middle))
        {
            continue;
        }
        merge_total_guard(&mut merged[destination], statement);
        return true;
    }
    false
}

/// Whether the reorderable guard `guard` may move to a position before
/// `middle`.
///
/// Two statements that commute may be exchanged, which is the general answer
/// and the one [`statements_commute`] gives. It requires both statements to be
/// reorderable, and a call is not: a call cannot be moved, because moving it
/// past another call would reorder two callees' error signals.
///
/// But "may this call move" is not the question a merge asks. The question is
/// whether a *guard* may move across the call, and for that the call's own
/// mobility is irrelevant. What matters is what the two can observe of each
/// other. A reorderable guard reads and writes named locals only: it carries no
/// call, no `limit`, no `signal`, and no signal-check condition, so the block's
/// error signal status is neither read nor written by it, provided it raises
/// no signal of its own, which is [`raises_signal`]'s clause. Such a guard is
/// invisible to a callee, so crossing one call leaves only the value flow, and
/// the value flow is what the dependence test below decides.
///
/// The crossing is admitted for a multi-assignment and nothing else. That is
/// the one call form whose written and read names are both complete in the
/// statement: its targets are the names it writes and its arguments are the
/// names it reads. `Call`, `limit` and `signal` state their effects elsewhere,
/// so a dependence test over them would be reading a name set that is not the
/// whole story, and they keep the conservative answer.
///
/// # Why this matters
///
/// One checked DAE conditional reaches GALEC once per value read out of it, so
/// a conditional whose arms define two values that are consumed at two points
/// is projected as two guards repeating one test. When a call stands between
/// them and an arm of the first guard materialized a value the matching arm of
/// the second reads, the two are still total and the read is still guarded by
/// the condition that produced it, but no single emitted statement says so,
/// and a C compiler reading the result reports a local that may be used
/// uninitialized. Under the assurance preflight, which is `-Werror`, that is a
/// build failure. Merging the two guards puts the definition and the use in one
/// arm of one conditional, where definite assignment is visible.
fn guard_crosses(
    guard: &gast::Spanned<gast::Statement>,
    middle: &gast::Spanned<gast::Statement>,
) -> bool {
    if statements_commute(guard, middle) {
        return true;
    }
    let gast::Statement::MultiAssignment { targets, .. } = &middle.node else {
        return false;
    };
    // Stated here rather than inherited from the caller: the argument above is
    // about what a *reorderable* guard can observe, and a function that assumed
    // the premise instead of checking it would answer the wrong question if it
    // ever gained a second caller.
    reorderable_guard(guard)
        && targets
            .iter()
            .all(|target| matches!(target, gast::Reference::Local(_)))
        && !raises_signal(guard)
        && independent(guard, middle)
}

/// Whether neither statement reads or writes a local the other writes.
fn independent(lhs: &gast::Spanned<gast::Statement>, rhs: &gast::Spanned<gast::Statement>) -> bool {
    let mut lhs_definitions = Vec::new();
    let mut rhs_definitions = Vec::new();
    collect_defined_names(lhs, &mut lhs_definitions);
    collect_defined_names(rhs, &mut rhs_definitions);
    !statement_depends_on(lhs, &rhs_definitions) && !statement_depends_on(rhs, &lhs_definitions)
}

/// Whether executing `statement` can raise an error signal.
///
/// Deliberately coarse in one direction: every comparison counts, though only a
/// comparison with a Real operand signals in the emitted C, because a GALEC
/// statement carries no scalar type and this projection would have to guess
/// one. A refusal here costs a guard merge; a wrong answer would move a signal
/// raise across a callee that can read the status, so the guess is refused.
///
/// The other signalling forms (`limit`, `signal`, and the `integer` builtin)
/// need no clause of their own: [`reorderable_statement`] already refuses the
/// first two outright and refuses any expression carrying a call, which is what
/// `integer` is. This function is only ever asked about a statement that test
/// has already accepted.
fn raises_signal(statement: &gast::Spanned<gast::Statement>) -> bool {
    match &statement.node {
        gast::Statement::Assignment { value, .. } => expression_compares(value),
        gast::Statement::If(value) => {
            value.branches.iter().any(|branch| {
                matches!(&branch.condition, gast::Condition::Expression(condition)
                    if expression_compares(condition))
                    || branch.body.iter().any(raises_signal)
            }) || value
                .else_body
                .as_ref()
                .is_some_and(|body| body.iter().any(raises_signal))
        }
        gast::Statement::For(value) => {
            expression_compares(&value.start)
                || value.step.as_ref().is_some_and(expression_compares)
                || expression_compares(&value.stop)
                || value.body.iter().any(raises_signal)
        }
        gast::Statement::MultiAssignment { .. }
        | gast::Statement::Call(_)
        | gast::Statement::Limit(_)
        | gast::Statement::Signal(_) => true,
    }
}

/// Whether the expression applies a comparison operator anywhere.
fn expression_compares(expression: &gast::Expression) -> bool {
    any_expression(expression, &mut |node| {
        matches!(
            node,
            gast::Expression::Binary {
                op: gast::BinaryOp::Lt
                    | gast::BinaryOp::Gt
                    | gast::BinaryOp::Le
                    | gast::BinaryOp::Ge
                    | gast::BinaryOp::Eq
                    | gast::BinaryOp::Ne,
                ..
            }
        )
        .then_some(true)
    })
}

fn guarded_tensor_branch(
    mut before: Vec<gast::Spanned<gast::Statement>>,
    mut body: Vec<gast::Spanned<gast::Statement>>,
    tail: &[gast::Spanned<gast::Statement>],
    iterators: &[gast::Name],
    extents: &[u32],
    span: Span,
) -> Vec<gast::Spanned<gast::Statement>> {
    body.extend_from_slice(tail);
    for (iterator, &extent) in iterators.iter().zip(extents).rev() {
        body = vec![gast::Spanned::new(
            gast::Statement::for_loop(gast::ForLoop::new(
                Some(iterator.clone()),
                gast::Expression::Integer(1),
                None,
                gast::Expression::Integer(i64::from(extent)),
                body,
            )),
            span,
        )];
    }
    before.extend(body);
    before
}

pub(in crate::lower) fn merge_guarded_tensor_loops(
    statements: Vec<gast::Spanned<gast::Statement>>,
) -> Vec<gast::Spanned<gast::Statement>> {
    let mut merged: Vec<gast::Spanned<gast::Statement>> = Vec::new();
    for statement in statements {
        let mut consumed = false;
        for candidate in merged.iter_mut().rev() {
            if matches!(candidate.node, gast::Statement::If(_))
                && merge_guarded_tensor_loop(candidate, &statement)
            {
                consumed = true;
                break;
            }
        }
        if !consumed {
            merged.push(statement);
        }
    }
    merged
}

/// Fuse repeated projections of one checked conditional activation.
///
/// Nested function conditionals are value DAGs inside their enclosing atomic
/// assignment group. Different target projections can therefore arrive here
/// as separate, structurally identical guards even though a branch-local call
/// produced values consumed by all of them. A later guard may move beside the
/// first only across statements that provably commute with it; calls, signals,
/// limits, and expression calls are barriers. The resulting branch owns both
/// the lazy producer and its consumers, so generated C has lexical
/// definite-assignment evidence as well as the DAE activation proof.
pub(in crate::lower) fn coalesce_correlated_guards(
    statements: Vec<gast::Spanned<gast::Statement>>,
) -> Vec<gast::Spanned<gast::Statement>> {
    let statements = statements
        .into_iter()
        .map(coalesce_nested_correlated_guards)
        .collect::<Vec<_>>();
    let mut merged: Vec<gast::Spanned<gast::Statement>> = Vec::new();
    for statement in statements {
        let consumed =
            reorderable_guard(&statement) && merge_into_equivalent_guard(&mut merged, &statement);
        if !consumed {
            merged.push(statement);
        }
    }
    merged
}

fn coalesce_nested_correlated_guards(
    mut statement: gast::Spanned<gast::Statement>,
) -> gast::Spanned<gast::Statement> {
    match &mut statement.node {
        // A bounded store's branches are its checked expansion.
        gast::Statement::If(value) if value.bounded_store_correlation().is_some() => {}
        gast::Statement::If(value) => {
            for branch in &mut value.branches {
                branch.body = coalesce_correlated_guards(std::mem::take(&mut branch.body));
            }
            if let Some(body) = &mut value.else_body {
                *body = coalesce_correlated_guards(std::mem::take(body));
            }
        }
        gast::Statement::For(value) => {
            value.body = coalesce_correlated_guards(std::mem::take(&mut value.body));
        }
        gast::Statement::Assignment { .. }
        | gast::Statement::MultiAssignment { .. }
        | gast::Statement::Call(_)
        | gast::Statement::Limit(_)
        | gast::Statement::Signal(_) => {}
    }
    statement
}

fn equivalent_total_guards(
    lhs: &gast::Spanned<gast::Statement>,
    rhs: &gast::Spanned<gast::Statement>,
) -> bool {
    let (Some(lhs), Some(rhs)) = (flatten_total_guard(lhs), flatten_total_guard(rhs)) else {
        return false;
    };
    lhs.branches.len() == rhs.branches.len()
        && lhs
            .branches
            .iter()
            .zip(rhs.branches)
            .all(|(lhs, rhs)| lhs.condition == rhs.condition)
}

fn merge_total_guard(
    destination: &mut gast::Spanned<gast::Statement>,
    source: &gast::Spanned<gast::Statement>,
) {
    let mut destination_guard =
        flatten_total_guard(destination).expect("equivalent destination is a total guard");
    let source_guard = flatten_total_guard(source).expect("equivalent source is a total guard");
    for (destination, source) in destination_guard
        .branches
        .iter_mut()
        .zip(source_guard.branches)
    {
        destination.body.extend(source.body);
    }
    destination_guard.fallback.extend(source_guard.fallback);
    destination.node = gast::Statement::If(gast::IfStatement::new(
        destination_guard.branches,
        Some(destination_guard.fallback),
    ));
}

fn statements_commute(
    lhs: &gast::Spanned<gast::Statement>,
    rhs: &gast::Spanned<gast::Statement>,
) -> bool {
    if !reorderable_statement(lhs) || !reorderable_statement(rhs) {
        return false;
    }
    independent(lhs, rhs)
}

fn reorderable_guard(statement: &gast::Spanned<gast::Statement>) -> bool {
    matches!(&statement.node, gast::Statement::If(_)) && reorderable_statement(statement)
}

fn reorderable_statement(statement: &gast::Spanned<gast::Statement>) -> bool {
    match &statement.node {
        gast::Statement::Assignment { target, value } => {
            matches!(target, gast::Reference::Local(_)) && !expression_has_call(value)
        }
        gast::Statement::If(value) => {
            value.branches.iter().all(|branch| {
                matches!(branch.condition, gast::Condition::Expression(ref condition)
                    if !expression_has_call(condition))
                    && branch.body.iter().all(reorderable_statement)
            }) && value
                .else_body
                .as_ref()
                .is_some_and(|body| body.iter().all(reorderable_statement))
        }
        gast::Statement::For(value) => {
            !expression_has_call(&value.start)
                && value
                    .step
                    .as_ref()
                    .is_none_or(|step| !expression_has_call(step))
                && !expression_has_call(&value.stop)
                && value.body.iter().all(reorderable_statement)
        }
        gast::Statement::MultiAssignment { .. }
        | gast::Statement::Call(_)
        | gast::Statement::Limit(_)
        | gast::Statement::Signal(_) => false,
    }
}

#[derive(Clone)]
struct TensorLoopShell {
    loop_statement: gast::ForLoop,
    span: Span,
}

fn merge_guarded_tensor_loop(
    destination: &mut gast::Spanned<gast::Statement>,
    nested: &gast::Spanned<gast::Statement>,
) -> bool {
    let Some((shells, loop_body)) = tensor_loop_shells(nested) else {
        return false;
    };
    let Some((body_guard, tail)) = loop_body.split_first() else {
        return false;
    };
    let Some(mut destination_guard) = flatten_total_guard(destination) else {
        return false;
    };
    let Some(body_guard) = flatten_total_guard(body_guard) else {
        return false;
    };
    if destination_guard.branches.len() != body_guard.branches.len()
        || destination_guard
            .branches
            .iter()
            .zip(&body_guard.branches)
            .any(|(lhs, rhs)| lhs.condition != rhs.condition)
    {
        return false;
    }
    for (destination, source) in destination_guard
        .branches
        .iter_mut()
        .zip(body_guard.branches)
    {
        let mut body = source.body;
        body.extend_from_slice(tail);
        destination.body.push(wrap_tensor_loop(&shells, body));
    }
    let mut fallback = body_guard.fallback;
    fallback.extend_from_slice(tail);
    destination_guard
        .fallback
        .push(wrap_tensor_loop(&shells, fallback));
    destination.node = gast::Statement::If(gast::IfStatement::new(
        destination_guard.branches,
        Some(destination_guard.fallback),
    ));
    true
}

fn tensor_loop_shells(
    statement: &gast::Spanned<gast::Statement>,
) -> Option<(Vec<TensorLoopShell>, Vec<gast::Spanned<gast::Statement>>)> {
    let mut shells = Vec::new();
    let mut current = statement;
    loop {
        let gast::Statement::For(loop_statement) = &current.node else {
            return None;
        };
        shells.push(TensorLoopShell {
            loop_statement: (**loop_statement).clone(),
            span: current.span,
        });
        let [nested] = loop_statement.body.as_slice() else {
            return Some((shells, loop_statement.body.clone()));
        };
        if !matches!(nested.node, gast::Statement::For(_)) {
            return Some((shells, loop_statement.body.clone()));
        }
        current = nested;
    }
}

fn wrap_tensor_loop(
    shells: &[TensorLoopShell],
    mut body: Vec<gast::Spanned<gast::Statement>>,
) -> gast::Spanned<gast::Statement> {
    for shell in shells.iter().rev() {
        let mut loop_statement = shell.loop_statement.clone();
        loop_statement.body = body;
        body = vec![gast::Spanned::new(
            gast::Statement::for_loop(loop_statement),
            shell.span,
        )];
    }
    body.pop().expect("tensor loop owns one outer shell")
}
