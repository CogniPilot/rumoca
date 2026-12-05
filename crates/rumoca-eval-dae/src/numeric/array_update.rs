//! Evaluation of an array update: its base with the selected elements written.

use super::*;

impl<'dae, F> NumericEvaluator<'dae, F>
where
    F: FnMut(dae::VariableView<'dae>, usize) -> Option<f64>,
{
    pub(super) fn array_update(
        &mut self,
        base: dae::ExprId<'dae>,
        value: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        span: Span,
    ) -> Result<Vec<Scalar>, NumericEvaluationError> {
        let base_node = self
            .view
            .expression(base)
            .expect("checked array-update base resolves");
        // The written elements take the array's scalar type here, so the
        // result needs no conversion of the whole array afterwards.
        let real = base_node.value_type().scalar_type() == dae::ScalarType::Real;
        let targets = self.selected_scalar_slots(base_node, subscripts, span)?;
        let updated = self.source_expression(value)?;
        if updated.len() != targets.len() {
            return Err(failure(
                NumericEvaluationErrorKind::ShapeMismatch,
                format!(
                    "array update selects {} values but received {}",
                    targets.len(),
                    updated.len()
                ),
                span,
            ));
        }
        let mut result = self.source_expression(base)?;
        for (flat, value) in targets.into_iter().zip(updated) {
            let target = result.get_mut(flat).ok_or_else(|| {
                failure(
                    NumericEvaluationErrorKind::OutOfBounds,
                    "checked array update did not resolve",
                    span,
                )
            })?;
            *target = match value {
                Scalar::Absent => value,
                _ if real => Scalar::Real(value.real()),
                _ => value,
            };
        }
        Ok(result)
    }
}
