//! The source evaluator's scalar operators: literals, unary and binary
//! operators and Integer quotients, on the typed source payload.

use rumoca_core::Span;
use rumoca_ir_dae as dae;

use super::{NumericEvaluationError, NumericEvaluationErrorKind, Scalar, failure};

pub(super) fn apply_quotient(
    builtin: dae::PureBuiltin,
    values: &mut [Scalar],
    rhs: Vec<Scalar>,
    span: Span,
) -> Result<(), NumericEvaluationError> {
    let function = match builtin {
        dae::PureBuiltin::Div => rumoca_core::BuiltinFunction::Div,
        dae::PureBuiltin::Mod => rumoca_core::BuiltinFunction::Mod,
        dae::PureBuiltin::Rem => rumoca_core::BuiltinFunction::Rem,
        _ => unreachable!("caller restricts quotient builtins"),
    };
    for (lhs, rhs) in values.iter_mut().zip(rhs) {
        let value = match (lhs.integer(), rhs.integer()) {
            (Some(lhs), Some(rhs)) => match builtin {
                dae::PureBuiltin::Div => rumoca_core::eval_integer_div_builtin(lhs, rhs),
                dae::PureBuiltin::Mod => rumoca_core::eval_integer_mod_builtin(lhs, rhs),
                dae::PureBuiltin::Rem => rumoca_core::eval_integer_rem_builtin(lhs, rhs),
                _ => unreachable!("checked quotient builtin"),
            }
            .map(Scalar::Integer),
            _ => rumoca_core::apply_scalar_binary_math(function, lhs.real(), rhs.real())
                .map(Scalar::Real),
        };
        *lhs = value.ok_or_else(|| {
            failure(
                NumericEvaluationErrorKind::InvalidValue,
                "quotient divisor must be nonzero",
                span,
            )
        })?;
    }
    Ok(())
}

pub(super) fn unary_value(operator: dae::UnaryOperator, value: Scalar) -> Scalar {
    match operator {
        dae::UnaryOperator::Plus => value,
        dae::UnaryOperator::Negate => -value,
        dae::UnaryOperator::Not => bool_value(value == 0.0),
    }
}

pub(super) fn literal_value(
    literal: &dae::DaeLiteral,
    span: Span,
) -> Result<Scalar, NumericEvaluationError> {
    match literal {
        dae::DaeLiteral::Real(value) => Ok(Scalar::Real(*value)),
        dae::DaeLiteral::Integer(value) => Ok(Scalar::Integer(*value)),
        dae::DaeLiteral::Enumeration(value) => Ok(Scalar::Enumeration(*value)),
        dae::DaeLiteral::Boolean(value) => Ok(bool_value(*value)),
        dae::DaeLiteral::String(_) => Err(failure(
            NumericEvaluationErrorKind::UnsupportedOperation,
            "String cannot be evaluated as a numeric value",
            span,
        )),
    }
}

pub(crate) fn binary(operator: dae::BinaryOperator, lhs: f64, rhs: f64) -> f64 {
    source_binary(operator, Scalar::Real(lhs), Scalar::Real(rhs)).real()
}

pub(super) fn source_binary(operator: dae::BinaryOperator, lhs: Scalar, rhs: Scalar) -> Scalar {
    match operator {
        dae::BinaryOperator::Add | dae::BinaryOperator::ElementwiseAdd => lhs + rhs,
        dae::BinaryOperator::Subtract | dae::BinaryOperator::ElementwiseSubtract => lhs - rhs,
        dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply => lhs * rhs,
        dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide => lhs / rhs,
        dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower => lhs.powf(rhs),
        dae::BinaryOperator::Equal => bool_value(lhs == rhs),
        dae::BinaryOperator::NotEqual => bool_value(lhs != rhs),
        dae::BinaryOperator::Less => bool_value(lhs < rhs),
        dae::BinaryOperator::LessEqual => bool_value(lhs <= rhs),
        dae::BinaryOperator::Greater => bool_value(lhs > rhs),
        dae::BinaryOperator::GreaterEqual => bool_value(lhs >= rhs),
        dae::BinaryOperator::And => bool_value(lhs != 0.0 && rhs != 0.0),
        dae::BinaryOperator::Or => bool_value(lhs != 0.0 || rhs != 0.0),
    }
}

const fn bool_value(value: bool) -> Scalar {
    Scalar::Boolean(value)
}
