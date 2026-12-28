//! Primitive relations combined by `and` or `or` can cross independently
//! (MLS §8.5). Short-circuiting the value need not hide a crossing.

use super::*;
use crate::lower::dae_faults::FaultMemo;

impl<'dae> ScalarCompiler<'_, 'dae> {
    /// Keep explicit and enclosing branches lazy. For a pair of direct
    /// comparisons, observe the second surface even when the first decides
    /// the Boolean result. The value itself still uses the selected arm.
    pub(super) fn relation_observation_guard(
        &self,
        expression: dae::ExprId<'dae>,
    ) -> Option<dae::ExprId<'dae>> {
        let guard = self.view.model_activation_guard(expression)?;
        let independent = self
            .view
            .enclosing_model_conditional(expression)
            .is_some_and(|owner| {
                owner.parent_arm().is_none()
                    && owner.logical_rhs() == Some(expression)
                    && self.comparison_inputs(owner.condition()).is_some()
                    && self.comparison_inputs(expression).is_some_and(|inputs| {
                        inputs.into_iter().all(|input| self.signal_read(input))
                    })
                    && self.faults().is_total(&mut FaultMemo::new(), expression)
            });
        (!independent).then_some(guard)
    }

    fn comparison_inputs(&self, expression: dae::ExprId<'dae>) -> Option<[dae::ExprId<'dae>; 2]> {
        use dae::BinaryOperator::{Equal, Greater, GreaterEqual, Less, LessEqual, NotEqual};
        match self.node(expression).operation() {
            dae::ExpressionOperation::Binary {
                operator: Equal | NotEqual | Less | LessEqual | Greater | GreaterEqual,
                lhs,
                rhs,
            } => Some([lhs, rhs]),
            _ => None,
        }
    }

    /// IEEE operations can be total while producing NaN. Only expose signals
    /// and non-amplifying constant unit conversions to the root finder.
    fn signal_read(&self, expression: dae::ExprId<'dae>) -> bool {
        use dae::ExpressionOperation::{Binary, Coordinate, Literal};
        match self.node(expression).operation() {
            Coordinate(_) | Literal(_) => true,
            Binary {
                operator: dae::BinaryOperator::Divide,
                lhs,
                rhs,
            } if matches!(self.node(lhs).operation(), Coordinate(_)) => {
                let selector = ScalarSelector::from_points(self.view, &self.domain_points);
                matches!(selector.translation_scalar(rhs), Ok(Some(scale)) if scale.is_finite() && scale.abs() >= 1.0)
            }
            _ => false,
        }
    }
}
