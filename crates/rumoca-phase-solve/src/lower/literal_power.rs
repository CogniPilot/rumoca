use super::{dae, solve};

/// A literal Integer exponent `n` of a Real power, lowered for every `n` as the
/// operation sequence of `rumoca_core::modelica_integer_power`: the base is
/// inverted first when `n` is negative, then multiplied in square-and-multiply
/// order over the magnitude of `n`. The sequence is `O(log |n|)` long, so no
/// exponent needs a different algorithm, and every lowering of `x ^ n` (scalar
/// rows, typed bodies, synthesized family owners) rounds alike. An elementwise
/// power `.^` of an aggregate base applies the same plan to each element.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct LiteralPower {
    pub(crate) reciprocal: bool,
    pub(crate) magnitude: u64,
}

impl LiteralPower {
    pub(crate) fn new(exponent: i64) -> Self {
        Self {
            reciprocal: exponent < 0,
            magnitude: exponent.unsigned_abs(),
        }
    }

    /// The signed source exponent this plan was read from.
    pub(crate) fn exponent(self) -> i64 {
        if self.reciprocal {
            // `magnitude` is at most `2^63`, whose negation is `i64::MIN`.
            0i64.wrapping_sub_unsigned(self.magnitude)
        } else {
            self.magnitude as i64
        }
    }

    /// The multiplications of the product, in the order of the canonical rule
    /// (`IntegerPower::products`). Value 0 is the (possibly inverted) base
    /// and step `k` defines value `k + 1` as the product of the two named
    /// earlier values; the last step is the result, or the base itself when
    /// there is no step. A magnitude below 2 has no steps; a zero magnitude's
    /// result is the constant 1.
    pub(crate) fn steps(self) -> Vec<(usize, usize)> {
        solve::IntegerPower::new(self.exponent())
            .map_or_else(Vec::new, solve::IntegerPower::products)
    }
}

/// The constructor-backed source proof shared by scalar owner routing and
/// typed expression lowering for the literal-exponent product plan.
pub(crate) fn literal_power_plan<'dae>(
    view: dae::DaeView<'dae>,
    operator: dae::BinaryOperator,
    base: dae::ExprId<'dae>,
    exponent: dae::ExprId<'dae>,
) -> Option<LiteralPower> {
    if !matches!(
        operator,
        dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower
    ) {
        return None;
    }
    let base = view.expression(base)?.value_type();
    // `.^` applies the scalar rule to each element of an aggregate base; a
    // plain power of an aggregate is matrix power (MLS §10.6.8).
    let pointwise = base.is_scalar() || operator == dae::BinaryOperator::ElementwisePower;
    if !pointwise || base.scalar_type() != dae::ScalarType::Real {
        return None;
    }
    match view.expression(exponent)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(exponent)) => {
            Some(LiteralPower::new(*exponent))
        }
        // A negated Integer literal is the same source constant.
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Negate,
            operand,
        } => match view.expression(operand)?.operation() {
            dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(exponent)) => {
                Some(LiteralPower::new(exponent.checked_neg()?))
            }
            _ => None,
        },
        _ => None,
    }
}
