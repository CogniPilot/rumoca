//! Read and write sets shared by loop partitioning and guard fusion.

use crate::lower::expression_helpers::{any_expression, reference_parts};
use crate::lower::gast;

pub(in crate::lower) fn statement_depends_on(
    statement: &gast::Spanned<gast::Statement>,
    names: &[gast::Name],
) -> bool {
    match &statement.node {
        gast::Statement::Assignment { target, value } => {
            reference_depends_on(target, names) || expression_depends_on(value, names)
        }
        gast::Statement::MultiAssignment { targets, call } => {
            targets
                .iter()
                .any(|target| reference_depends_on(target, names))
                || call_depends_on(call, names)
        }
        gast::Statement::Call(call) => call_depends_on(call, names),
        gast::Statement::If(value) => {
            value.branches.iter().any(|branch| {
                condition_depends_on(&branch.condition, names)
                    || branch
                        .body
                        .iter()
                        .any(|statement| statement_depends_on(statement, names))
            }) || value.else_body.as_ref().is_some_and(|body| {
                body.iter()
                    .any(|statement| statement_depends_on(statement, names))
            })
        }
        gast::Statement::For(value) => {
            expression_depends_on(&value.start, names)
                || value
                    .step
                    .as_ref()
                    .is_some_and(|step| expression_depends_on(step, names))
                || expression_depends_on(&value.stop, names)
                || value
                    .body
                    .iter()
                    .any(|statement| statement_depends_on(statement, names))
        }
        gast::Statement::Limit(targets) => targets.iter().any(|target| match target {
            gast::LimitTarget::SelfState => false,
            gast::LimitTarget::Reference(reference) => reference_depends_on(reference, names),
        }),
        gast::Statement::Signal(_) => false,
    }
}

pub(super) fn condition_depends_on(condition: &gast::Condition, names: &[gast::Name]) -> bool {
    match condition {
        gast::Condition::Expression(expression) => expression_depends_on(expression, names),
        gast::Condition::SignalCheck(check) => check
            .fallback
            .as_ref()
            .is_some_and(|fallback| expression_depends_on(fallback, names)),
    }
}

fn call_depends_on(call: &gast::FunctionCall, names: &[gast::Name]) -> bool {
    call.arguments
        .iter()
        .any(|argument| expression_depends_on(argument, names))
}

/// Whether the expression reads any of `names`.
///
/// The reference-bearing nodes are answered here rather than left to the walk,
/// because the name a reference carries is not an expression the walk can hand
/// to a predicate; everything below such a node is reached through
/// [`reference_depends_on`].
pub(in crate::lower) fn expression_depends_on(
    expression: &gast::Expression,
    names: &[gast::Name],
) -> bool {
    any_expression(expression, &mut |node| match node {
        gast::Expression::Ref(reference) | gast::Expression::Neg(reference) => {
            Some(reference_depends_on(reference, names))
        }
        gast::Expression::Size { array, dimension } => {
            Some(reference_depends_on(array, names) || expression_depends_on(dimension, names))
        }
        _ => None,
    })
}

fn reference_depends_on(reference: &gast::Reference, names: &[gast::Name]) -> bool {
    reference_parts(reference).iter().any(|part| {
        names.contains(&part.name)
            || part
                .subscripts
                .iter()
                .any(|subscript| expression_depends_on(subscript, names))
    })
}

pub(super) fn expression_has_call(expression: &gast::Expression) -> bool {
    any_expression(expression, &mut |node| {
        matches!(node, gast::Expression::Call(_)).then_some(true)
    })
}

pub(in crate::lower) fn collect_defined_names(
    statement: &gast::Spanned<gast::Statement>,
    names: &mut Vec<gast::Name>,
) {
    match &statement.node {
        gast::Statement::Assignment { target, .. } => collect_defined_reference(target, names),
        gast::Statement::MultiAssignment { targets, .. } => {
            for target in targets {
                collect_defined_reference(target, names);
            }
        }
        gast::Statement::If(value) => {
            for branch in &value.branches {
                for statement in &branch.body {
                    collect_defined_names(statement, names);
                }
            }
            if let Some(body) = &value.else_body {
                for statement in body {
                    collect_defined_names(statement, names);
                }
            }
        }
        gast::Statement::For(value) => {
            for statement in &value.body {
                collect_defined_names(statement, names);
            }
        }
        gast::Statement::Call(_) | gast::Statement::Limit(_) | gast::Statement::Signal(_) => {}
    }
}

fn collect_defined_reference(reference: &gast::Reference, names: &mut Vec<gast::Name>) {
    let gast::Reference::Local(part) = reference else {
        return;
    };
    if !names.contains(&part.name) {
        names.push(part.name.clone());
    }
}
