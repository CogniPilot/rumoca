//! Multi-output calls in run-time if-equations (MLS 3.7 §8.3.4, §8.4,
//! §12.4.3; #1017).
//!
//! A branch may define several variables with one call, `(a, b) = f(x)`,
//! where another branch defines them one equation each. That call is one
//! equation per output, so the branches balance, but it cannot be paired row
//! by row with scalar equations. So the rows that define a call's receivers
//! are taken out of every branch and become one multi-output row: each branch
//! is `(a, b) - value`, where `value` is that branch's call, or the tuple of
//! its right-hand sides in receiver order. The DAE phase lowers that row with
//! one call per branch, read only while its branch is selected.
//!
//! Receivers match by declaration identity (unsubscripted component
//! references). A branch that does not define exactly those receivers leaves
//! the if-equation on the row-by-row path, unchanged.

use rumoca_ir_ast as ast;

use super::SimpleEquation;
use super::if_equation_alignment::target_identity;

type Identity = Vec<rumoca_core::DefId>;

/// The receivers of `(r1, r2, ...) = f(...)`, by identity, when every element
/// is an unsubscripted component reference and the right side is a call.
fn call_receivers(equation: &SimpleEquation) -> Option<Vec<Identity>> {
    let ast::Expression::Tuple { elements, .. } = &equation.lhs else {
        return None;
    };
    if !matches!(equation.rhs, ast::Expression::FunctionCall { .. }) {
        return None;
    }
    elements.iter().map(target_identity).collect()
}

/// The positions of the rows of one branch that define exactly `receivers`,
/// and the branch value: its call, or the tuple of its right-hand sides in
/// receiver order. `None` when the branch defines them any other way.
fn branch_value(
    equations: &[SimpleEquation],
    receivers: &[Identity],
    receiver_tuple: &ast::Expression,
) -> Option<(Vec<usize>, ast::Expression)> {
    if let Some(row) = equations
        .iter()
        .position(|equation| call_receivers(equation).as_deref() == Some(receivers))
    {
        return Some((vec![row], equations[row].rhs.clone()));
    }
    let rows = receivers
        .iter()
        .map(|receiver| {
            let mut matching = equations
                .iter()
                .enumerate()
                .filter(|(_, equation)| target_identity(&equation.lhs).as_ref() == Some(receiver));
            let (row, _) = matching.next()?;
            matching.next().is_none().then_some(row)
        })
        .collect::<Option<Vec<_>>>()?;
    let ast::Expression::Tuple { span, .. } = receiver_tuple else {
        return None;
    };
    let elements = rows.iter().map(|&row| equations[row].rhs.clone()).collect();
    Some((
        rows,
        ast::Expression::Tuple {
            elements,
            span: *span,
        },
    ))
}

/// One multi-output row of an if-equation, as single-row branches for the
/// conditional-row builder: each `(receivers) = value`.
pub(super) struct MultiOutputRow {
    pub(super) branches: Vec<(ast::Expression, Vec<SimpleEquation>)>,
    pub(super) else_branch: Vec<SimpleEquation>,
}

/// Take every multi-output row out of the branches (see the module docs).
/// The rows left behind keep the row-by-row path.
pub(super) fn take_multi_output_rows(
    branches: &mut [(ast::Expression, Vec<SimpleEquation>)],
    else_branch: &mut Vec<SimpleEquation>,
) -> Vec<MultiOutputRow> {
    let mut rows = Vec::new();
    while let Some(row) = take_one(branches, else_branch) {
        rows.push(row);
    }
    rows
}

fn take_one(
    branches: &mut [(ast::Expression, Vec<SimpleEquation>)],
    else_branch: &mut Vec<SimpleEquation>,
) -> Option<MultiOutputRow> {
    let (receivers, receiver_tuple) = branches
        .iter()
        .flat_map(|(_, equations)| equations.iter())
        .chain(else_branch.iter())
        .find_map(|equation| Some((call_receivers(equation)?, equation.lhs.clone())))?;
    let values = branches
        .iter()
        .map(|(_, equations)| branch_value(equations, &receivers, &receiver_tuple))
        .chain(std::iter::once(branch_value(
            else_branch,
            &receivers,
            &receiver_tuple,
        )))
        .collect::<Option<Vec<_>>>()?;
    let row = |value: ast::Expression| {
        vec![SimpleEquation {
            lhs: receiver_tuple.clone(),
            rhs: value,
        }]
    };
    let mut values = values.into_iter();
    let mut taken = Vec::with_capacity(branches.len());
    for ((condition, equations), (positions, value)) in branches.iter_mut().zip(values.by_ref()) {
        remove_rows(equations, &positions);
        taken.push((condition.clone(), row(value)));
    }
    let (positions, value) = values.next()?;
    remove_rows(else_branch, &positions);
    Some(MultiOutputRow {
        branches: taken,
        else_branch: row(value),
    })
}

fn remove_rows(equations: &mut Vec<SimpleEquation>, positions: &[usize]) {
    let mut index = 0;
    equations.retain(|_| {
        let keep = !positions.contains(&index);
        index += 1;
        keep
    });
}

/// The flat rows of the taken multi-output rows, one conditional row each.
pub(super) fn lower_multi_output_rows(
    rows: &[MultiOutputRow],
    context: &super::conditional_and_eval::ConditionalEquationContext<'_>,
) -> Result<super::FlattenedEquations, crate::errors::FlattenError> {
    let mut result = super::FlattenedEquations::default();
    for row in rows {
        let width = super::conditional_and_eval::conditional_row_width(
            &row.branches,
            &row.else_branch,
            0,
            context,
        )
        .ok_or_else(|| {
            crate::errors::FlattenError::unsupported_equation(
                "conditional calls disagree on receiver shape",
                context.span,
            )
        })?;
        result.append(
            super::conditional_and_eval::create_conditional_equation_from_simple(
                &row.branches,
                &row.else_branch,
                0,
                width,
                context,
            )?,
        );
    }
    Ok(result)
}
