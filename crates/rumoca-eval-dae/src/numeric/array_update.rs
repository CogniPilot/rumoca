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
    ) -> Result<SourceValues, NumericEvaluationError> {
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
        // The result keeps the base's count of unassigned cells, so whether it
        // is fully assigned is known without a scan. A write that touches an
        // unassigned cell, overwritten or written, leaves the count unknown
        // instead: the next admission scans, and no count is computed here.
        let mut base_values = self.source_values(base)?;
        let absent = match base_values.known_absent_cells() {
            Some(absent) => absent,
            None => {
                self.work.cells_scanned_for_absence += base_values.len() as u64;
                base_values.count_absent_cells()
            }
        };
        let mut result = base_values.materialize();
        let mut touches_absent = false;
        for (flat, value) in targets.into_iter().zip(updated) {
            let target = result.get_mut(flat).ok_or_else(|| {
                failure(
                    NumericEvaluationErrorKind::OutOfBounds,
                    "checked array update did not resolve",
                    span,
                )
            })?;
            let written = match value {
                Scalar::Absent => value,
                _ if real => Scalar::Real(value.real()),
                _ => value,
            };
            touches_absent |=
                matches!(*target, Scalar::Absent) || matches!(written, Scalar::Absent);
            *target = written;
        }
        if touches_absent {
            return Ok(SourceValues::literal(result));
        }
        debug_assert_eq!(
            absent,
            result
                .iter()
                .filter(|value| matches!(value, Scalar::Absent))
                .count(),
            "the kept count of unassigned cells matches the cells"
        );
        Ok(SourceValues::literal_with_absent_cells(result, absent))
    }
}
