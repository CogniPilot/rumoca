//! Translation-time Integer extents of function-local shapes.
//!
//! A declared dimension, a `size` call or a dependent extent settles to one
//! exact Integer here or is refused with a spanned `function shape proof`
//! error (MLS §4.4.2, §12.2): structural rules first, then the phase's
//! translation-time evaluator over proven shape axes, with checked arithmetic.

use super::*;

pub(in crate::construction) fn evaluate_shape_integer(
    expression: &Expression,
    values: &ShapeEnvironment,
) -> Result<i64, ToDaeError> {
    let span = expression_span(expression)?;
    match expression {
        Expression::Literal {
            value: Literal::Integer(value),
            ..
        } => Ok(*value),
        Expression::BuiltinCall {
            function: BuiltinFunction::Size,
            args,
            ..
        } => {
            let [array, dimension] = args.as_slice() else {
                return Err(ToDaeError::unsupported_flat(
                    "function shape proof",
                    "a dependent extent requires size(value, literal_axis)",
                    span,
                ));
            };
            let axis = evaluate_shape_integer(dimension, values)?;
            let axis = usize::try_from(axis)
                .ok()
                .and_then(|axis| axis.checked_sub(1))
                .ok_or_else(|| {
                    ToDaeError::unsupported_flat(
                        "function shape proof",
                        "size axis must be a positive integer",
                        span,
                    )
                })?;
            if let Some(axes) = values.runtime_operand_axes(array) {
                return runtime_record_fields::fixed_size(axes, axis, span);
            }
            let shape = expression_shape(array, values, &mut reject_shape_call)?;
            shape.get(axis).copied().map(i64::from).ok_or_else(|| {
                ToDaeError::unsupported_flat(
                    "function shape proof",
                    format!("size axis {} exceeds rank {}", axis + 1, shape.len()),
                    span,
                )
            })
        }
        Expression::Unary {
            op: OpUnary::Plus,
            rhs,
            ..
        } => evaluate_shape_integer(rhs, values),
        Expression::Unary {
            op: OpUnary::Minus,
            rhs,
            ..
        } => evaluate_shape_integer(rhs, values)?
            .checked_neg()
            .ok_or_else(|| {
                ToDaeError::unsupported_flat(
                    "function shape proof",
                    "dependent extent arithmetic overflowed",
                    span,
                )
            }),
        Expression::Binary { op, lhs, rhs, .. } => {
            let (Ok(lhs), Ok(rhs)) = (
                evaluate_shape_integer(lhs, values),
                evaluate_shape_integer(rhs, values),
            ) else {
                // One operand is not itself an extent — `m/2` under
                // `integer(m/2)` is Real by MLS §10.6.6 — so the whole
                // expression is folded by the translation-time evaluator.
                return proven_extent(expression, values, span);
            };
            // The structural rules cover the operators an extent is usually
            // written with; `n^2` and the rest are still MLS §4.4.2 evaluable
            // expressions, so the whole node goes to the evaluator rather than
            // being reported as if it had no value.
            checked_shape_arithmetic(op.clone(), lhs, rhs, span)
                .or_else(|error| proven_extent(expression, values, span).map_err(|_| error))
        }
        // A scalar coordinate this environment proves the *shape* of carries an
        // extent only when its value is also proven. MLS §12.2 accepts the
        // dimension either way; what differs is whether the call site settled
        // the value. Naming that cause keeps the rejection honest: the missing
        // owner is a value-proven specialization, not a malformed extent.
        Expression::VarRef {
            name, subscripts, ..
        } if subscripts.is_empty() && values.get(name.var_name()).is_some_and(Vec::is_empty) => {
            values
                .settled_value(expression)
                .and_then(ProvenValue::extent)
                .ok_or_else(|| {
                    ToDaeError::unsupported_flat(
                        "function shape proof",
                        format!(
                            "extent depends on the value of scalar `{}`, which requires a \
                             value-proven function specialization; a call argument that is \
                             a run-time value or reads a tunable parameter proves none (a \
                             local dimension is sized when the function runs), so declare \
                             the parameter final or Evaluate = true",
                            name.as_str()
                        ),
                        span,
                    )
                })
        }
        _ => proven_extent(expression, values, span),
    }
}

/// Fold an extent the structural rules above do not decompose.
///
/// MLS §4.4.2 requires an array dimension to be an *evaluable* expression, so
/// the honest last resort is the same translation-time evaluator the phase
/// already uses for parameter bindings — `integer(m/2)`, `mod(m, 2)`,
/// `if n > 0 then n else 1` are extents exactly when it settles them.
fn proven_extent(
    expression: &Expression,
    values: &ShapeEnvironment,
    span: Span,
) -> Result<i64, ToDaeError> {
    values
        .settled_value(expression)
        .and_then(ProvenValue::extent)
        .ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "function shape proof",
                "dependent extent is not an exact Integer expression over proven shape axes",
                span,
            )
        })
}

fn checked_shape_arithmetic(
    operator: OpBinary,
    lhs: i64,
    rhs: i64,
    span: Span,
) -> Result<i64, ToDaeError> {
    let result = match operator {
        OpBinary::Add | OpBinary::AddElem => lhs.checked_add(rhs),
        OpBinary::Sub | OpBinary::SubElem => lhs.checked_sub(rhs),
        OpBinary::Mul | OpBinary::MulElem => lhs.checked_mul(rhs),
        OpBinary::Div | OpBinary::DivElem if rhs != 0 && lhs % rhs == 0 => lhs.checked_div(rhs),
        _ => None,
    };
    result.ok_or_else(|| {
        ToDaeError::unsupported_flat(
            "function shape proof",
            "dependent extent arithmetic is non-integral, unsupported, or overflowing",
            span,
        )
    })
}
