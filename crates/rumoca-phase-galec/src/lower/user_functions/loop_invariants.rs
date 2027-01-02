//! Separate invariant prefixes from the statements that must travel with a tensor axis.

use super::value_dependencies::{
    collect_defined_names, condition_depends_on, expression_depends_on, expression_has_call,
    statement_depends_on,
};
use crate::lower::gast;

pub(in crate::lower) fn partition_tensor_prefixes(
    statements: Vec<gast::Spanned<gast::Statement>>,
    outer_indices: &[gast::Name],
) -> (
    Vec<gast::Spanned<gast::Statement>>,
    Vec<gast::Spanned<gast::Statement>>,
) {
    let statements = split_loop_invariant_guards(statements, outer_indices);
    partition_by_dependence(statements, outer_indices)
}

/// Split `statements` into those whose values cannot change with
/// `outer_indices` and those that can, leaving every statement intact.
///
/// A statement joins the dependent side as soon as it reads or writes a
/// dependent name, and its own targets become dependent in turn, so an
/// accumulator reset whose value is a literal still travels with the loop that
/// updates the accumulator.
///
/// It also joins when hoisting it would move its write across a dependent
/// access: a dependent statement placed ahead of it reads or writes a name it
/// defines (`selected := held; held := 7.0` would read 7.0 on the first
/// iteration), or any dependent statement writes one (each later iteration
/// would see that overwrite instead of its value). A dependent statement after
/// it that only reads its value keeps the same value hoisted, so a producer
/// still leaves the loop its consumer stays in.
pub(in crate::lower) fn partition_by_dependence(
    statements: Vec<gast::Spanned<gast::Statement>>,
    outer_indices: &[gast::Name],
) -> (
    Vec<gast::Spanned<gast::Statement>>,
    Vec<gast::Spanned<gast::Statement>>,
) {
    let mut dependent_names = outer_indices.to_vec();
    let mut dependent = vec![false; statements.len()];
    loop {
        let mut changed = false;
        for (index, statement) in statements.iter().enumerate() {
            if dependent[index]
                || !(statement_depends_on(statement, &dependent_names)
                    || hoisting_crosses_a_dependent_access(index, &statements, &dependent))
            {
                continue;
            }
            dependent[index] = true;
            collect_defined_names(statement, &mut dependent_names);
            changed = true;
        }
        if !changed {
            break;
        }
    }
    let mut before = Vec::new();
    let mut body = Vec::new();
    for (statement, is_dependent) in statements.into_iter().zip(dependent) {
        if is_dependent {
            body.push(statement);
        } else {
            before.push(statement);
        }
    }
    (before, body)
}

/// Whether hoisting `statements[index]` out of the loop would move its write
/// across an access on the dependent side: a dependent statement before it
/// that reads or writes a name it defines, or any dependent statement that
/// writes one.
fn hoisting_crosses_a_dependent_access(
    index: usize,
    statements: &[gast::Spanned<gast::Statement>],
    dependent: &[bool],
) -> bool {
    let mut defined = Vec::new();
    collect_defined_names(&statements[index], &mut defined);
    if defined.is_empty() {
        return false;
    }
    statements
        .iter()
        .zip(dependent)
        .enumerate()
        .any(|(position, (other, &is_dependent))| {
            if !is_dependent {
                return false;
            }
            if position < index {
                return statement_depends_on(other, &defined);
            }
            let mut written = Vec::new();
            collect_defined_names(other, &mut written);
            written.iter().any(|name| defined.contains(name))
        })
}

fn split_loop_invariant_guards(
    statements: Vec<gast::Spanned<gast::Statement>>,
    outer_indices: &[gast::Name],
) -> Vec<gast::Spanned<gast::Statement>> {
    let mut split = Vec::new();
    for statement in statements {
        let Some(partition) = split_loop_invariant_guard(&statement, outer_indices) else {
            split.push(statement);
            continue;
        };
        split.extend(partition.before);
        split.extend(partition.body);
    }
    split
}

struct GuardPartition {
    before: Option<gast::Spanned<gast::Statement>>,
    body: Option<gast::Spanned<gast::Statement>>,
}

fn split_loop_invariant_guard(
    statement: &gast::Spanned<gast::Statement>,
    outer_indices: &[gast::Name],
) -> Option<GuardPartition> {
    let gast::Statement::If(value) = &statement.node else {
        return None;
    };
    if value
        .branches
        .iter()
        .any(|branch| !repeatable_loop_invariant_condition(&branch.condition, outer_indices))
    {
        return None;
    }
    let mut defined = Vec::new();
    for branch in &value.branches {
        for nested in &branch.body {
            collect_defined_names(nested, &mut defined);
        }
    }
    if let Some(else_body) = &value.else_body {
        for nested in else_body {
            collect_defined_names(nested, &mut defined);
        }
    }
    if value
        .branches
        .iter()
        .any(|branch| condition_depends_on(&branch.condition, &defined))
    {
        return None;
    }

    let mut has_before = false;
    let mut has_body = false;
    let mut before_branches = Vec::with_capacity(value.branches.len());
    let mut body_branches = Vec::with_capacity(value.branches.len());
    for branch in &value.branches {
        let (before, body) = partition_tensor_prefixes(branch.body.clone(), outer_indices);
        has_before |= !before.is_empty();
        has_body |= !body.is_empty();
        before_branches.push(gast::IfBranch {
            condition: branch.condition.clone(),
            body: before,
            span: branch.span,
        });
        body_branches.push(gast::IfBranch {
            condition: branch.condition.clone(),
            body,
            span: branch.span,
        });
    }
    let (before_else, body_else) = value
        .else_body
        .as_ref()
        .map(|else_body| partition_tensor_prefixes(else_body.clone(), outer_indices))
        .map_or((None, None), |(before, body)| {
            has_before |= !before.is_empty();
            has_body |= !body.is_empty();
            (Some(before), Some(body))
        });
    if !has_before || !has_body {
        return None;
    }
    if splits_a_target(
        &before_branches,
        before_else.as_deref(),
        &body_branches,
        body_else.as_deref(),
    ) {
        return None;
    }
    let before = gast::Spanned::new(
        gast::Statement::If(gast::IfStatement::new(before_branches, before_else)),
        statement.span,
    );
    let body = gast::Spanned::new(
        gast::Statement::If(gast::IfStatement::new(body_branches, body_else)),
        statement.span,
    );
    Some(GuardPartition {
        before: Some(before),
        body: Some(body),
    })
}

/// Whether splitting this guard would distribute one variable's assignments
/// over the two halves.
///
/// The split copies the guard's conditions into two conditionals and sends each
/// branch's loop-invariant statements to the first and the rest to the second.
/// When one branch assigns a target with a loop-invariant value and another
/// assigns the same target with a loop-dependent one, the two assignments land
/// in different conditionals: the target is then still assigned on every path,
/// but no single conditional shows it, because the proof now needs the two
/// guards to agree and nothing in the emitted C says they must.
///
/// That is a real cost even though the values are unchanged. A C compiler
/// reading the result sees a variable that some path may leave unset -- the
/// generated code sits between the two guards, so it cannot assume the second
/// test repeats the first -- and reports it. Under the assurance preflight,
/// which is `-Werror`, the report is a build failure rather than a note, so a
/// hoist that saves nothing here costs the whole translation unit.
///
/// Refusing the split keeps the original conditional, where every branch
/// assigns the target in the branch that produces it and definite assignment is
/// visible in one statement. Nothing else about the guard changes, and a guard
/// whose halves assign disjoint targets still splits.
fn splits_a_target(
    before_branches: &[gast::IfBranch],
    before_else: Option<&[gast::Spanned<gast::Statement>]>,
    body_branches: &[gast::IfBranch],
    body_else: Option<&[gast::Spanned<gast::Statement>]>,
) -> bool {
    let before = assigned_targets(before_branches, before_else);
    let body = assigned_targets(body_branches, body_else);
    before.iter().any(|name| body.contains(name))
}

/// Every local a half of a split guard assigns, over all of its branches.
fn assigned_targets(
    branches: &[gast::IfBranch],
    else_body: Option<&[gast::Spanned<gast::Statement>]>,
) -> Vec<gast::Name> {
    let mut names = Vec::new();
    for statement in branches
        .iter()
        .flat_map(|branch| &branch.body)
        .chain(else_body.into_iter().flatten())
    {
        collect_defined_names(statement, &mut names);
    }
    names
}

fn repeatable_loop_invariant_condition(
    condition: &gast::Condition,
    outer_indices: &[gast::Name],
) -> bool {
    match condition {
        gast::Condition::Expression(expression) => {
            !expression_depends_on(expression, outer_indices) && !expression_has_call(expression)
        }
        gast::Condition::SignalCheck(_) => false,
    }
}
