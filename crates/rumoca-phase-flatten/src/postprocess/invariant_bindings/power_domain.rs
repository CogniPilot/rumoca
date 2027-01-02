//! Surface errors only for power expressions on a proven active path.
//! Literal arithmetic, typed operands and array rules belong to eval-flat.
use super::{BindingEvaluator, Expression, FallibleExpressionRewriter, Value, flat};
use crate::FlattenError;
use rumoca_core::OpBinary;
use rumoca_eval_flat::constant::EvalError;

pub(super) fn validate(evaluator: &mut BindingEvaluator<'_>) -> Result<(), FlattenError> {
    let model = evaluator.flat;
    for variable in model.variables.values() {
        if let Some(binding) = &variable.binding {
            check(binding, evaluator)?;
        }
    }
    for equation in model.equations.iter().chain(&model.initial_equations) {
        if let flat::source_view::SourceEquationSides::Equality { left, right } =
            equation.source_presentation().sides()
        {
            check(left, evaluator)?;
            check(right, evaluator)?;
        }
    }
    Ok(())
}

fn check(expr: &Expression, evaluator: &mut BindingEvaluator<'_>) -> Result<(), FlattenError> {
    match expr {
        Expression::Binary {
            op: OpBinary::Exp | OpBinary::ExpElem,
            ..
        } => {
            if let Ok(closed) = evaluator.rewrite_expression(expr)
                && let Err(EvalError::InvalidPower { reason, span }) =
                    evaluator.functions.eval_pure(&closed)
            {
                return Err(FlattenError::InvalidPower { reason, span });
            }
        }
        // A logical right operand can be inactive. Defer that choice to
        // the interpreter instead of visiting both operands unconditionally.
        Expression::Binary {
            op: OpBinary::And | OpBinary::Or,
            lhs,
            ..
        } => check(lhs, evaluator)?,
        Expression::Binary { lhs, rhs, .. } => {
            check(lhs, evaluator)?;
            check(rhs, evaluator)?;
        }
        Expression::Unary { rhs, .. } => check(rhs, evaluator)?,
        Expression::If {
            branches,
            else_branch,
            ..
        } => {
            for (condition, branch) in branches {
                check(condition, evaluator)?;
                let Ok(closed) = evaluator.rewrite_expression(condition) else {
                    return Ok(());
                };
                match evaluator.functions.pure_value(&closed) {
                    Some(Value::Bool(false)) => continue,
                    Some(Value::Bool(true)) => return check(branch, evaluator),
                    _ => return Ok(()),
                }
            }
            check(else_branch, evaluator)?;
        }
        Expression::Array { elements, .. } => {
            for element in elements {
                check(element, evaluator)?;
            }
        }
        _ => {}
    }
    Ok(())
}
