//! A conservative static Integer proof shared by validation and refinement.
//! Evaluation is checked, in source order, and never claims an unresolved
//! expression has a value. Target-specific Integer widths remain separate.

use crate::ast::{BinaryOp, Expression, Reference};

/// Exact literal integer arithmetic and caller-resolved array extents.
pub fn evaluate(
    expression: &Expression,
    size: &impl Fn(&Reference, usize) -> Option<i64>,
) -> Option<i64> {
    match expression {
        Expression::Integer(value) => Some(*value),
        Expression::Paren(inner) => evaluate(inner, size),
        Expression::Size { array, dimension } => {
            let axis = usize::try_from(evaluate(dimension, size)?.checked_sub(1)?).ok()?;
            size(array, axis)
        }
        Expression::Binary { op, lhs, rhs } => {
            let (lhs, rhs) = (evaluate(lhs, size)?, evaluate(rhs, size)?);
            match op {
                BinaryOp::Add => lhs.checked_add(rhs),
                BinaryOp::Sub => lhs.checked_sub(rhs),
                BinaryOp::Mul => lhs.checked_mul(rhs),
                _ => None,
            }
        }
        _ => None,
    }
}
