//! Checks on the values numeric evaluation produces or a host supplies.

use rumoca_core::Span;
use rumoca_ir_dae as dae;

use super::{
    NumericEvaluationError, NumericEvaluationErrorKind, NumericEvaluator, NumericInitialRun,
    Scalar, SourceValues, failure,
};

pub(super) fn host_scalar(
    variable: dae::VariableView<'_>,
    value: f64,
) -> Result<Scalar, NumericEvaluationError> {
    let payload = match variable.value_type().scalar_type() {
        dae::ScalarType::Real => Some(Scalar::Real(value)),
        dae::ScalarType::Integer | dae::ScalarType::Enumeration
            if value.is_finite()
                && value.fract() == 0.0
                && value.abs() <= 9_007_199_254_740_992.0 =>
        {
            Some(
                if variable.value_type().scalar_type() == dae::ScalarType::Integer {
                    Scalar::Integer(value as i64)
                } else {
                    Scalar::Enumeration(value as i64)
                },
            )
        }
        dae::ScalarType::Boolean if value == 0.0 || value == 1.0 => {
            Some(Scalar::Boolean(value == 1.0))
        }
        _ => None,
    };
    payload.ok_or_else(|| {
        failure(
            NumericEvaluationErrorKind::InvalidOverride,
            "numerical host override cannot represent the declared exact scalar type",
            variable.declaration().span(),
        )
    })
}

/// Scalar cells a value stores: one per repeated run, one per literal value.
fn stored_cells(values: &SourceValues) -> u64 {
    values
        .runs()
        .map(|run| match run {
            NumericInitialRun::Repeat { .. } => 1,
            NumericInitialRun::Literal(values) => values.len() as u64,
        })
        .sum()
}

pub(super) fn string_projection_error(span: Span) -> NumericEvaluationError {
    failure(
        NumericEvaluationErrorKind::UnsupportedOperation,
        "String cannot be evaluated as a numeric value",
        span,
    )
}

pub(super) fn require_finite(
    values: &SourceValues,
    span: Span,
) -> Result<(), NumericEvaluationError> {
    finite_value_format(values, false, span).map(|_| ())
}

fn finite_value_format(
    values: &SourceValues,
    record: bool,
    span: Span,
) -> Result<bool, NumericEvaluationError> {
    let mut finite = true;
    let mut already_real = true;
    for value in values.stored_values() {
        if matches!(value, Scalar::UnreadString) {
            if record {
                already_real = false;
                continue;
            }
            return Err(string_projection_error(span));
        }
        if matches!(value, Scalar::Invalid) {
            return Err(failure(
                NumericEvaluationErrorKind::Overflow,
                "exact Integer operation has no supported checked result",
                span,
            ));
        }
        finite &= value.is_finite();
        already_real &= matches!(value, Scalar::Real(_));
    }
    if finite {
        Ok(already_real)
    } else {
        Err(failure(
            NumericEvaluationErrorKind::InvalidValue,
            "numeric evaluation produced a non-finite result",
            span,
        ))
    }
}

impl<'dae, F> NumericEvaluator<'dae, F>
where
    F: FnMut(dae::VariableView<'dae>, usize) -> Option<f64>,
{
    /// Every value `source_values` returns has passed its finiteness checks
    /// and its conversion to the expression's scalar type, or was admitted
    /// absent. An operation that only hands on such a value, of its own scalar
    /// type, needs neither again; repeating them would cost the size of an
    /// array each time a loop reads or writes one element of it.
    pub(super) fn hands_on_checked_value(
        &self,
        node: dae::ExpressionView<'dae>,
        operation: dae::ExpressionOperation<'dae>,
    ) -> bool {
        let scalar = node.value_type().scalar_type();
        let same = |id: dae::ExprId<'dae>| {
            self.view
                .expression(id)
                .is_some_and(|source| source.value_type().scalar_type() == scalar)
        };
        match operation {
            // `array_update` converts the elements it writes; the rest is its base.
            dae::ExpressionOperation::ArrayUpdate { base, .. } => same(base),
            dae::ExpressionOperation::FunctionValue { definition, .. } => same(definition.rhs()),
            dae::ExpressionOperation::FunctionFoldParameter { fold, carried, .. }
            | dae::ExpressionOperation::FunctionFoldOutput { fold, carried, .. } => {
                self.view.function_fold(fold).is_some_and(|fold| {
                    let carried = carried as usize;
                    fold.initial_values()
                        .rhs_iter()
                        .nth(carried)
                        .is_some_and(same)
                        && fold
                            .update_values()
                            .rhs_iter()
                            .nth(carried)
                            .is_some_and(same)
                })
            }
            _ => false,
        }
    }

    pub(super) fn check_finite(
        &mut self,
        values: &SourceValues,
        kind: dae::ScalarType,
        span: Span,
    ) -> Result<bool, NumericEvaluationError> {
        self.work.cells_checked += stored_cells(values);
        finite_value_format(values, kind == dae::ScalarType::Record, span)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn text_is_carried_only_inside_records_and_never_masks_numeric_faults() {
        let mut sources = rumoca_core::SourceMap::new();
        let source = sources.add("Record.mo", "x");
        let span = Span::from_offsets(source, 0, 1);
        let record = |number| SourceValues::literal(vec![Scalar::UnreadString, number]);
        let valid = record(Scalar::Real(4.0));
        assert!(!finite_value_format(&valid, true, span).unwrap());
        assert_eq!(
            require_finite(&valid, span).unwrap_err().kind(),
            NumericEvaluationErrorKind::UnsupportedOperation
        );
        for (number, failure) in [
            (Scalar::Invalid, NumericEvaluationErrorKind::Overflow),
            (
                Scalar::Real(f64::NAN),
                NumericEvaluationErrorKind::InvalidValue,
            ),
        ] {
            assert_eq!(
                finite_value_format(&record(number), true, span)
                    .unwrap_err()
                    .kind(),
                failure
            );
        }
    }
}
