//! Exact component identities for scalar results of checked Modelica calls.

use std::cell::OnceCell;

use rumoca_ir_dae as dae;

use super::{LiteralBinding, literal_bindings, scalar_selection};
use crate::FunctionCallContext;

/// A call can be an equality witness when its only assignment selects
/// a known element of its actual argument. Reading one coordinate alone
/// would not suffice, since the function could transform that value.
pub struct ForwardedComponents<'dae> {
    view: dae::DaeView<'dae>,
    arrays: OnceCell<Vec<Option<LiteralBinding<'dae>>>>,
}

impl<'dae> ForwardedComponents<'dae> {
    pub fn new(view: dae::DaeView<'dae>) -> Self {
        Self {
            view,
            arrays: OnceCell::new(),
        }
    }

    /// Return a whole single-scalar Real declaration. This proves the value
    /// at the call, leaving the defining equations and call in place.
    pub fn coordinate(&self, call: dae::ExprId<'dae>) -> Option<dae::VariableId<'dae>> {
        let view = self.view;
        let node = view.expression(call)?;
        if !node.value_type().is_scalar()
            || node.value_type().scalar_type() != dae::ScalarType::Real
            || node.function_scope().is_some()
            || node.binder_domain().is_some()
        {
            return None;
        }
        let (result, context) = FunctionCallContext::default().call_result(view, call)?;
        let dae::ExpressionOperation::Index { base, subscripts } =
            view.expression(result)?.operation()
        else {
            return None;
        };
        let dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(parameter)) =
            view.expression(base)?.operation()
        else {
            return None;
        };
        let actual = context.parameter_argument(parameter)?;
        let scalar = scalar_selection::literal_index_scalar(view, actual, subscripts, &[], 0)?;
        let array = match view.expression(actual)?.operation() {
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(id)) => {
                let bindings = self
                    .arrays
                    .get_or_init(|| literal_bindings::array_bindings(view));
                bindings[id.index() as usize]?.value
            }
            _ => actual,
        };
        self.selected_coordinate(array, scalar)
    }

    fn selected_coordinate(
        &self,
        mut expression: dae::ExprId<'dae>,
        mut scalar: usize,
    ) -> Option<dae::VariableId<'dae>> {
        loop {
            let node = self.view.expression(expression)?;
            (scalar < node.value_type().scalar_count()?).then_some(())?;
            (expression, scalar) = match node.operation() {
                dae::ExpressionOperation::Array(elements) => {
                    scalar_selection::array_scalar(self.view, elements, scalar)
                }
                dae::ExpressionOperation::Builtin {
                    builtin:
                        builtin @ (dae::PureBuiltin::PromotedCat1 | dae::PureBuiltin::PromotedCat2),
                    arguments,
                } => scalar_selection::concatenation_scalar(
                    self.view,
                    arguments,
                    usize::from(builtin == dae::PureBuiltin::PromotedCat2),
                    node.value_type().dimensions(),
                    scalar,
                ),
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::State(id))
                    if node.value_type().scalar_count() == Some(1) =>
                {
                    return Some(id.into());
                }
                dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(id))
                    if node.value_type().scalar_count() == Some(1) =>
                {
                    return Some(id.into());
                }
                _ => return None,
            };
        }
    }
}
