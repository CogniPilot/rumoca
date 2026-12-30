//! Text operands of event and assertion messages.

use crate::{CallLoweringError, LowerError};
use rumoca_ir_dae as dae;

/// A foreign call inside a message has the same capability boundary and
/// source location as a call in a numeric operand.
pub(super) fn unsupported<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExpressionView<'dae>,
    reason: &'static str,
) -> LowerError {
    let span = expression.provenance().span();
    if let dae::ExpressionOperation::Call { function, .. } = expression.operation()
        && let Some(callee) = view.function(function)
        && let Some(external) = callee.external()
        && external.native_body().is_none()
    {
        return CallLoweringError::unsupported_external(callee.name(), external, span)
            .into_lower_error(span);
    }
    LowerError::unsupported(reason, span)
}

pub(super) fn declared<'dae>(
    view: dae::DaeView<'dae>,
    parameter: dae::ParameterId<'dae>,
) -> Option<dae::ExprId<'dae>> {
    let variable = view.variable(parameter.into())?;
    variable.start().or_else(|| variable.binding())
}

/// A String input occupies no numeric call slot. Resolve its literal text
/// at the invocation (MLS §§8.3.7, 12.4), without evaluating message calls.
pub(super) fn resolve<'dae>(
    view: dae::DaeView<'dae>,
    message: dae::ExprId<'dae>,
    frames: &[dae::ExprId<'dae>],
) -> Option<String> {
    let mut text = String::new();
    append(view, message, frames, &mut Vec::new(), &mut text)?;
    Some(text)
}

fn append<'dae>(
    view: dae::DaeView<'dae>,
    message: dae::ExprId<'dae>,
    frames: &[dae::ExprId<'dae>],
    active: &mut Vec<dae::ParameterId<'dae>>,
    text: &mut String,
) -> Option<()> {
    match view.expression(message)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::String(value)) => text.push_str(value),
        dae::ExpressionOperation::Binary {
            operator: dae::BinaryOperator::Add,
            lhs,
            rhs,
        } => {
            append(view, lhs, frames, active, text)?;
            append(view, rhs, frames, active, text)?;
        }
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
            if active.contains(&parameter) {
                return None;
            }
            active.push(parameter);
            append(view, declared(view, parameter)?, &[], active, text)?;
            active.pop();
        }
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(input)) => {
            let (&call, callers) = frames.split_first()?;
            let argument = bound_argument(view, call, input)?;
            append(view, argument, callers, active, text)?;
        }
        _ => return None,
    }
    Some(())
}

pub(super) fn bound_argument<'dae>(
    view: dae::DaeView<'dae>,
    call: dae::ExprId<'dae>,
    input: dae::FunctionParameterId<'dae>,
) -> Option<dae::ExprId<'dae>> {
    let dae::ExpressionOperation::Call {
        function,
        arguments,
        ..
    } = view.expression(call)?.operation()
    else {
        return None;
    };
    if input.function() != function {
        return None;
    }
    arguments.get(input.ordinal() as usize)
}
