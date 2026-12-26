//! Static parts of assertion messages, resolved through exact call frames.

use rumoca_ir_dae as dae;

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
            let argument = arguments.get(input.ordinal() as usize)?;
            append(view, argument, callers, active, text)?;
        }
        _ => return None,
    }
    Some(())
}
