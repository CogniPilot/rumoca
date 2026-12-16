//! Refine an in-memory row witness only while its GALEC legalization agrees.

use super::{BinaryOp, Expression, ForLoop, MethodScope, RefPart, Reference, Statement, VarId};
use rumoca_ir_galec::ast::Name;
use rumoca_ir_solve::{SolveStorageClass, TypedProgramBuilder};

pub(super) struct RowOperands {
    target: VarId,
    left: VarId,
    left_row: VarId,
    right: VarId,
    columns: u32,
    terms: u32,
}

impl RowOperands {
    pub(super) fn retain(
        &self,
        builder: &mut TypedProgramBuilder<'_>,
        carried: &[VarId],
        captures: &[VarId],
    ) {
        let captured = |id| captures.iter().position(|&capture| capture == id);
        if let (Some(carried), [Some(left), Some(left_row), Some(right)]) = (
            carried.iter().position(|&id| id == self.target),
            [self.left, self.left_row, self.right].map(captured),
        ) {
            builder.retain_row_contraction(
                carried,
                [left, left_row, right],
                self.columns,
                self.terms,
            );
        }
    }
}

fn iterator(loop_: &ForLoop, extent: u32) -> Option<&Name> {
    (extent > 0
        && matches!(loop_.start, Expression::Integer(1))
        && matches!(loop_.step, None | Some(Expression::Integer(1)))
        && loop_.stop == Expression::Integer(i64::from(extent)))
    .then_some(loop_.iterator.as_ref())
    .flatten()
}

fn is_index(expr: &Expression, binder: &Name) -> bool {
    matches!(expr, Expression::Ref(Reference::Local(part))
        if part.name.lexeme() == binder.lexeme() && part.subscripts.is_empty())
}

fn matching_target(reference: &Reference, name: &Name, column: &Name) -> bool {
    matches!(reference, Reference::Local(part)
        if part.name.lexeme() == name.lexeme()
            && matches!(part.subscripts.as_slice(), [index] if is_index(index, column)))
}

fn checked_update<'a>(
    reduction: &'a ForLoop,
    target: &Name,
    column: &Name,
) -> Option<(&'a Expression, &'a RefPart)> {
    let [statement] = reduction.body.as_slice() else {
        return None;
    };
    let Statement::Assignment {
        target: destination,
        value:
            Expression::Binary {
                op: BinaryOp::Add,
                lhs,
                rhs,
            },
    } = &statement.node
    else {
        return None;
    };
    let Expression::Ref(previous) = lhs.as_ref() else {
        return None;
    };
    let Expression::Binary {
        op: BinaryOp::Mul,
        lhs: coefficient,
        rhs: source,
    } = rhs.as_ref()
    else {
        return None;
    };
    let Expression::Ref(Reference::Local(source)) = source.as_ref() else {
        return None;
    };
    (matching_target(destination, target, column) && matching_target(previous, target, column))
        .then_some((coefficient, source))
}

/// Admit bounded matrix reads of the form `A[i,k] * B[k,j]`. The generic
/// fold still owns seed writes, bounds checks and the order of every operation.
pub(super) fn operands(scope: &MethodScope<'_>, loop_: &ForLoop) -> Option<RowOperands> {
    let witness = loop_.row_contraction()?;
    let column = iterator(loop_, witness.count())?;
    let [seed, reduction] = loop_.body.as_slice() else {
        return None;
    };
    let Statement::Assignment {
        target,
        value: Expression::Real(seed),
    } = &seed.node
    else {
        return None;
    };
    let Statement::For(reduction) = &reduction.node else {
        return None;
    };
    let term = iterator(reduction, witness.extent())?;
    if seed.to_bits() != 0
        || column.lexeme() == term.lexeme()
        || !matching_target(target, witness.target(), column)
    {
        return None;
    }
    let (coefficient, right) = checked_update(reduction, witness.target(), column)?;
    let Expression::Ref(Reference::Local(left)) = coefficient else {
        return None;
    };
    let [Expression::Ref(left_row), left_term] = left.subscripts.as_slice() else {
        return None;
    };
    let [right_term, right_column] = right.subscripts.as_slice() else {
        return None;
    };
    if coefficient != witness.coefficient()
        || right != witness.source()
        || !is_index(left_term, term)
        || !is_index(right_term, term)
        || !is_index(right_column, column)
        || [witness.target(), &left.name, &right.name]
            .into_iter()
            .any(|name| [column.lexeme(), term.lexeme()].contains(&name.lexeme()))
        || matches!(left_row, Reference::Local(part)
            if [column.lexeme(), term.lexeme()].contains(&part.name.lexeme()))
    {
        return None;
    }
    let (target, _) = scope.resolve_place(target).ok()?;
    let left_row = scope.resolve(left_row).ok()?;
    if !matches!(target, VarId::Local(_))
        || scope.variable(target).storage != SolveStorageClass::MethodLocal
        || !matches!(left_row, VarId::Loop(_))
    {
        return None;
    }
    let left = scope.resolve(&Reference::local(left.name.clone())).ok()?;
    let right = scope.resolve(&Reference::local(right.name.clone())).ok()?;
    (target != left && target != right).then_some(RowOperands {
        target,
        left,
        left_row,
        right,
        columns: witness.count(),
        terms: witness.extent(),
    })
}
