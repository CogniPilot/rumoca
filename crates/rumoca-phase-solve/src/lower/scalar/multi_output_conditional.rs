//! The multi-output conditional of a run-time if-equation (#1017): the one
//! rule both the continuous owner grouping and the packed scalar lowering
//! read, so every receiver projects one occurrence lowered once.

use super::*;

impl<'layout, 'dae> ScalarCompiler<'layout, 'dae> {
    // An aggregate consumer needs every lane. Select the active array
    // once so a call supplying N lanes also runs once.
    pub(super) fn select_packed_arm(
        &self,
        expression: dae::ExprId<'dae>,
        operands: dae::ExpressionOperands<'dae>,
    ) -> bool {
        let node = self.node(expression);
        is_multi_output_conditional(self.view, expression)
            || (node.function_scope().is_none()
                && node.value_type().scalar_type() == dae::ScalarType::Real
                && scalar_count(self.view, expression) > 1
                && (self.relation_observation_enabled() || !self.conditional_is_total(operands)))
    }
}

/// The aggregate occurrence a continuous residual's value projects: a pure
/// call, or a multi-output conditional.
pub(in crate::lower) fn aggregate_projection_root<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> Option<dae::ExprId<'dae>> {
    crate::lower::pure_call_projection_root(view, expression)
        .or_else(|| multi_output_conditional_projection_root(view, expression))
}

/// The multi-output conditional a receiver's value projects (#1017): one
/// model-scope conditional whose arms supply packed values of the receivers'
/// scalars, at least one of them projecting a pure call. A scalar receiver
/// reads one element of it; a vector receiver is the array of its elements'
/// reads. Every receiver projects this one occurrence, so it is lowered once
/// and its selected arm evaluates the call once for all of them.
fn multi_output_conditional_projection_root<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> Option<dae::ExprId<'dae>> {
    match view.expression(expression)?.operation() {
        dae::ExpressionOperation::Index { base, .. } => {
            packed_conditional(view, base).then_some(base)
        }
        dae::ExpressionOperation::Array(elements) => {
            let mut roots = elements.iter().map(|element| {
                let dae::ExpressionOperation::Index { base, .. } =
                    view.expression(element)?.operation()
                else {
                    return None;
                };
                Some(base)
            });
            let root = roots.next()??;
            (roots.all(|base| base == Some(root)) && packed_conditional(view, root)).then_some(root)
        }
        _ => packed_conditional(view, expression).then_some(expression),
    }
}

fn packed_conditional<'dae>(view: dae::DaeView<'dae>, mut expression: dae::ExprId<'dae>) -> bool {
    while let Some(dae::ExpressionOperation::Builtin {
        builtin: dae::PureBuiltin::NoEvent,
        arguments,
    }) = view.expression(expression).map(|node| node.operation())
    {
        let Some(argument) = arguments.get(0) else {
            return false;
        };
        expression = argument;
    }
    is_multi_output_conditional(view, expression)
}

/// See [`multi_output_conditional_projection_root`]: the one rule both the
/// owner grouping and the packed lowering of such a conditional read.
pub(in crate::lower) fn is_multi_output_conditional<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> bool {
    let Some(node) = view.expression(expression) else {
        return false;
    };
    let dae::ExpressionOperation::Conditional(operands) = node.operation() else {
        return false;
    };
    if node.function_scope().is_some() {
        return false;
    }
    let Some(width) = node.value_type().scalar_count() else {
        return false;
    };
    let ids = operands.iter().collect::<Vec<_>>();
    let Some((&fallback, arms)) = ids.split_last() else {
        return false;
    };
    let values = arms
        .as_chunks::<2>()
        .0
        .iter()
        .map(|pair| pair[1])
        .chain(std::iter::once(fallback));
    let mut projects_call = false;
    for value in values {
        match view.expression(value).map(|node| node.operation()) {
            Some(dae::ExpressionOperation::Array(elements)) => {
                projects_call |= elements.iter().any(|element| {
                    crate::lower::pure_call_projection_root(view, element).is_some()
                });
            }
            Some(dae::ExpressionOperation::Coordinate(_)) if width > 1 => {}
            _ if width > 1 && crate::lower::pure_call_projection_root(view, value).is_some() => {
                projects_call = true;
            }
            _ => return false,
        }
    }
    projects_call
}
