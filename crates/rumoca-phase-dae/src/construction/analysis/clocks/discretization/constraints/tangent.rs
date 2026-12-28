//! Differentiate a clocked slope equality before discretization. A rate
//! definition ends the search. Only smooth, single-use value definitions
//! may be expanded, so cycles and branching definition graphs fail closed.

use super::*;

enum Slope {
    Zero,
    Varying(Expression),
}

impl Slope {
    fn map(self, f: impl FnOnce(Expression) -> Expression) -> Self {
        match self {
            Self::Zero => Self::Zero,
            Self::Varying(value) => Self::Varying(f(value)),
        }
    }

    fn sum(self, op: OpBinary, other: Self, span: Span) -> Self {
        match (self, other) {
            (a, Self::Zero) => a,
            (Self::Zero, b) if op == OpBinary::Sub => b.map(|v| inverse::negative(v, span)),
            (Self::Zero, b) => b,
            (Self::Varying(a), Self::Varying(b)) => Self::Varying(binary(op, a, b, span)),
        }
    }
}

impl System<'_> {
    pub(super) fn tangent(&self, expr: &Expression) -> Option<Expression> {
        Some(match self.slope(expr, &mut HashSet::new())? {
            Slope::Varying(v) => v,
            Slope::Zero => Expression::Literal {
                value: Literal::Real(0.0),
                span: expr.span()?,
            },
        })
    }

    fn slope(&self, expr: &Expression, expanded: &mut HashSet<Key>) -> Option<Slope> {
        match expr {
            Expression::Literal { .. } => Some(Slope::Zero),
            Expression::VarRef { .. } => {
                let c = Coordinate::select(self.partition.flat, expr)?;
                if matches!(
                    c.variable.variability,
                    Variability::Parameter(_) | Variability::Constant(_)
                ) {
                    return Some(Slope::Zero);
                }
                let key = self.root(c.key());
                match self.sources.get(&key) {
                    Some(Source::State(ode)) => Some(Slope::Varying(ode.rate.clone())),
                    Some(Source::Definition(value)) if expanded.insert(key) => {
                        self.slope(value, expanded)
                    }
                    None => Some(Slope::Varying(self.free.get(&key)?.rate.clone())),
                    _ => None,
                }
            }
            Expression::Unary {
                op: OpUnary::Minus,
                rhs,
                span,
            } => Some(
                self.slope(rhs, expanded)?
                    .map(|v| inverse::negative(v, *span)),
            ),
            Expression::Unary {
                op: OpUnary::Plus,
                rhs,
                ..
            } => self.slope(rhs, expanded),
            Expression::Binary { op, lhs, rhs, span } => {
                let left = self.slope(lhs, expanded)?;
                let right = self.slope(rhs, expanded)?;
                arithmetic(op, lhs, rhs, left, right, *span)
            }
            Expression::BuiltinCall {
                function: BuiltinFunction::Exp,
                args,
                span,
            } => {
                let [inner] = args.as_slice() else {
                    return None;
                };
                Some(
                    self.slope(inner, expanded)?
                        .map(|v| binary(OpBinary::Mul, expr.clone(), v, *span)),
                )
            }
            _ => None,
        }
    }
}

fn arithmetic(
    op: &OpBinary,
    lhs: &Expression,
    rhs: &Expression,
    left: Slope,
    right: Slope,
    span: Span,
) -> Option<Slope> {
    use OpBinary::{Add, Div, Mul, Sub};
    match op {
        Add | Sub => Some(left.sum(op.clone(), right, span)),
        Mul => {
            let first = left.map(|v| binary(Mul, v, rhs.clone(), span));
            let second = right.map(|v| binary(Mul, lhs.clone(), v, span));
            Some(first.sum(Add, second, span))
        }
        Div => {
            let first = left.map(|v| binary(Div, v, rhs.clone(), span));
            let second = right.map(|v| {
                let quotient = binary(Div, lhs.clone(), rhs.clone(), span);
                let factor = binary(Div, quotient, rhs.clone(), span);
                binary(Mul, factor, v, span)
            });
            Some(first.sum(Sub, second, span))
        }
        _ => None,
    }
}
