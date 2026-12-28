//! Isolate one occurrence of a coordinate using scalar arithmetic.

use super::*;

#[derive(Clone, Copy)]
pub(super) enum Scale {
    Constant,
    /// A slope constraint may divide by a time-varying gain. Retain the
    /// division at this tick, including its failure if the gain vanishes.
    AtTick,
}

impl Scale {
    fn admits(self, factor: &Expression, constants: &EvalContext) -> bool {
        match eval_expr(factor, constants) {
            Ok(value) => value.to_real().is_some_and(|v| v.is_finite() && v != 0.0),
            Err(_) => matches!(self, Self::AtTick),
        }
    }
}

pub(super) fn isolate(
    flat: &flat::Model,
    constants: &EvalContext,
    target: Key,
    output: &Expression,
    value: Expression,
    scale: Scale,
) -> Option<Expression> {
    let selected =
        |expr: &Expression| Coordinate::select(flat, expr).is_some_and(|c| c.key() == target);
    if selected(output) {
        return Some(value);
    }
    if let Expression::Unary {
        op: OpUnary::Minus,
        rhs,
        span,
    } = output
    {
        return isolate(flat, constants, target, rhs, negative(value, *span), scale);
    }
    let Expression::Binary { op, lhs, rhs, span } = output else {
        return None;
    };
    let reads = |expr: &Expression| expr.contains_subexpression(flat, selected);
    let (inner, other, left) = match (reads(lhs), reads(rhs)) {
        (true, false) => (lhs, rhs, true),
        (false, true) => (rhs, lhs, false),
        _ => return None,
    };
    let other = other.as_ref().clone();
    let inverse = match op {
        OpBinary::Add => binary(OpBinary::Sub, value, other, *span),
        OpBinary::Sub if left => binary(OpBinary::Add, value, other, *span),
        OpBinary::Sub => binary(OpBinary::Sub, other, value, *span),
        OpBinary::Mul if scale.admits(&other, constants) => {
            binary(OpBinary::Div, value, other, *span)
        }
        // Eliminating a division would also remove its domain check.
        OpBinary::Div if left && Scale::Constant.admits(&other, constants) => {
            binary(OpBinary::Mul, value, other, *span)
        }
        _ => return None,
    };
    isolate(flat, constants, target, inner, inverse, scale)
}

pub(super) fn negative(value: Expression, span: Span) -> Expression {
    Expression::Unary {
        op: OpUnary::Minus,
        rhs: Box::new(value),
        span,
    }
}
