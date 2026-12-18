//! Bounded, exact evaluation of closed discrete expressions.

use super::{
    NumericEvaluationError, NumericEvaluationErrorKind, NumericEvaluator, Span, dae, failure,
};

impl<'dae> NumericEvaluator<'dae> {
    /// Try closed discrete constant evaluations without executing an observable
    /// warning or relying on target-dependent arithmetic. The budget is shared
    /// by all attempts made with this evaluator.
    pub fn for_discrete_constant_folding(view: dae::DaeView<'dae>, budget: usize) -> Self {
        let mut evaluator = Self::new(view);
        evaluator.discrete_folding_budget = Some(budget);
        evaluator
    }
}

impl<'dae, F> NumericEvaluator<'dae, F> {
    pub(super) fn admit_discrete_expression(
        &mut self,
        node: dae::ExpressionView<'dae>,
        span: Span,
    ) -> Result<(), NumericEvaluationError> {
        if self.discrete_folding_budget.is_none() {
            return Ok(());
        }
        let ty = node.value_type();
        if !matches!(
            ty.scalar_type(),
            dae::ScalarType::Integer | dae::ScalarType::Boolean
        ) || matches!(
            node.operation(),
            dae::ExpressionOperation::ClockTransfer { .. }
        ) {
            return Err(discrete_folding_refusal(span));
        }
        let cells = ty
            .scalar_count()
            .ok_or_else(|| discrete_folding_refusal(span))?;
        self.charge_discrete_folding(cells.max(1), span)
    }

    pub(super) fn charge_discrete_folding(
        &mut self,
        cost: usize,
        span: Span,
    ) -> Result<(), NumericEvaluationError> {
        if let Some(remaining) = &mut self.discrete_folding_budget {
            let next = remaining.checked_sub(cost);
            *remaining = next.unwrap_or(0);
            next.ok_or_else(|| discrete_folding_refusal(span))?;
        }
        Ok(())
    }
}

pub(super) fn discrete_folding_refusal(span: Span) -> NumericEvaluationError {
    failure(
        NumericEvaluationErrorKind::UnsupportedOperation,
        "expression is outside bounded exact discrete constant evaluation",
        span,
    )
}
