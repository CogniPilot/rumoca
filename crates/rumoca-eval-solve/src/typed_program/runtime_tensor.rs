use rumoca_core::{CheckedExtents, Span};
use rumoca_ir_solve::{
    SolveReductionOperator, SolveRuntimeTensorId, SolveRuntimeTensorOperation,
    SolveRuntimeTensorType, SolveScalarType, SolveValueKind,
};

use super::{
    EvalFrame, Payload, TypedProgramEvalError, TypedValue, invalid, invalid_error, payload,
    scalar_element, scalar_integer, tensor::reduce_elements,
};

/// A tensor with concrete function-local extents and a checked payload.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RuntimeTensorValue {
    shape: CheckedExtents,
    element_type: SolveScalarType,
    elements: Payload,
}

impl RuntimeTensorValue {
    pub fn fill(
        tensor_type: &SolveRuntimeTensorType,
        lengths: &[i64],
        element: SolveValueKind,
        provenance: Span,
    ) -> Result<Self, TypedProgramEvalError> {
        let shape = tensor_type
            .bind(lengths)
            .map_err(|error| TypedProgramEvalError::TensorExtents { error, provenance })?;
        let element_type = tensor_type.element_type();
        let elements = payload::fill(element_type, shape.element_count(), element, provenance)?;
        Ok(Self {
            shape,
            element_type,
            elements,
        })
    }

    pub fn constrain(
        &self,
        tensor_type: &SolveRuntimeTensorType,
        provenance: Span,
    ) -> Result<Self, TypedProgramEvalError> {
        if self.element_type != tensor_type.element_type() {
            return invalid("constrain runtime tensor element type", provenance);
        }
        self.shape
            .check_constraints(tensor_type.axes())
            .map_err(|error| TypedProgramEvalError::TensorExtents { error, provenance })?;
        Ok(self.clone())
    }

    pub fn size(&self, axis: i64, provenance: Span) -> Result<i64, TypedProgramEvalError> {
        let dimensions = self.shape.dimensions();
        let extent = axis
            .checked_sub(1)
            .and_then(|ordinal| usize::try_from(ordinal).ok())
            .and_then(|ordinal| dimensions.get(ordinal).copied());
        extent
            .map(i64::from)
            .ok_or(TypedProgramEvalError::TensorAxisOutOfBounds {
                axis,
                rank: dimensions.len(),
                provenance,
            })
    }

    pub fn sum(&self, provenance: Span) -> Result<SolveValueKind, TypedProgramEvalError> {
        if !self.element_type.is_numeric() {
            return invalid("sum non-numeric tensor", provenance);
        }
        reduce_elements(
            SolveReductionOperator::Sum,
            self.element_type,
            &self.elements,
            provenance,
        )
    }
}

impl EvalFrame<'_, '_> {
    pub(super) fn eval_runtime_tensor(
        &mut self,
        operation: &SolveRuntimeTensorOperation,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let (destination, result) = match operation {
            SolveRuntimeTensorOperation::Fill {
                destination,
                tensor_type,
                element,
                lengths,
            } => {
                let element = scalar_element(self.read(*element, provenance)?, provenance)?;
                let lengths = lengths
                    .iter()
                    .map(|length| scalar_integer(self.read(*length, provenance)?, provenance))
                    .collect::<Result<Vec<_>, _>>()?;
                let value = RuntimeTensorValue::fill(tensor_type, &lengths, element, provenance)?;
                return self.write_runtime_tensor(*destination, value, provenance);
            }
            SolveRuntimeTensorOperation::Constrain {
                destination,
                tensor,
                tensor_type,
            } => {
                let value = self
                    .read_runtime_tensor(*tensor, provenance)?
                    .constrain(tensor_type, provenance)?;
                return self.write_runtime_tensor(*destination, value, provenance);
            }
            SolveRuntimeTensorOperation::Size {
                destination,
                tensor,
                axis,
            } => {
                let axis = scalar_integer(self.read(*axis, provenance)?, provenance)?;
                let size = self
                    .read_runtime_tensor(*tensor, provenance)?
                    .size(axis, provenance)?;
                (*destination, SolveValueKind::Integer(size))
            }
            SolveRuntimeTensorOperation::Sum {
                destination,
                tensor,
            } => {
                let value = self
                    .read_runtime_tensor(*tensor, provenance)?
                    .sum(provenance)?;
                (*destination, value)
            }
            SolveRuntimeTensorOperation::Publish { output, tensor } => {
                let value = self.read_runtime_tensor(*tensor, provenance)?.clone();
                let slot = self
                    .storage
                    .runtime_tensor_results
                    .get_mut(*output)
                    .ok_or_else(|| invalid_error("publish runtime tensor result", provenance))?;
                *slot = Some(value);
                return Ok(());
            }
        };
        let value_type = self.destination_type(destination, provenance)?.clone();
        let value = TypedValue::checked(value_type, vec![result], provenance)?;
        self.write(destination, value, provenance)
    }

    pub(super) fn write_runtime_tensor(
        &mut self,
        destination: SolveRuntimeTensorId,
        value: RuntimeTensorValue,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let slot = self
            .storage
            .runtime_tensors
            .get_mut(destination.index())
            .ok_or_else(|| invalid_error("write runtime tensor", provenance))?;
        *slot = Some(value);
        Ok(())
    }

    fn read_runtime_tensor(
        &self,
        tensor: SolveRuntimeTensorId,
        provenance: Span,
    ) -> Result<&RuntimeTensorValue, TypedProgramEvalError> {
        self.storage
            .runtime_tensors
            .get(tensor.index())
            .and_then(Option::as_ref)
            .ok_or_else(|| invalid_error("read runtime tensor", provenance))
    }
}

#[cfg(test)]
mod tests {
    use rumoca_core::{ExtentConstraint, ExtentError, SourceId};
    use rumoca_ir_solve::SolveArithmeticProfile;

    use super::*;

    fn span() -> Span {
        Span::from_offsets(SourceId::from_source_name("runtime_tensor.mo"), 1, 2)
    }

    fn points_type() -> SolveRuntimeTensorType {
        SolveRuntimeTensorType::construct(
            SolveScalarType::real(SolveArithmeticProfile::BINARY64),
            Box::new([ExtentConstraint::Flexible, ExtentConstraint::Fixed(3)]),
        )
        .unwrap()
    }

    #[test]
    fn fresh_runtime_extents_drive_fill_reduce_and_size() {
        let profile = SolveArithmeticProfile::BINARY64;
        let real = |value: f64| SolveValueKind::Real64(value.to_bits());
        let points_type = points_type();
        let offsets_type = SolveRuntimeTensorType::construct(
            SolveScalarType::integer(profile),
            Box::new([ExtentConstraint::Flexible]),
        )
        .unwrap();
        for rows in [0, 2, 3] {
            let points =
                RuntimeTensorValue::fill(&points_type, &[rows, 3], real(2.0), span()).unwrap();
            let offsets = RuntimeTensorValue::fill(
                &offsets_type,
                &[rows + 1],
                SolveValueKind::Integer(1),
                span(),
            )
            .unwrap();
            assert_eq!(points.size(1, span()).unwrap(), rows);
            assert_eq!(points.size(2, span()).unwrap(), 3);
            assert_eq!(points.sum(span()).unwrap(), real((6 * rows) as f64));
            assert_eq!(offsets.size(1, span()).unwrap(), rows + 1);
        }
    }

    #[test]
    fn rejects_invalid_runtime_axes_at_the_owning_operation() {
        let element = SolveValueKind::Real64(2.0_f64.to_bits());
        let provenance = span();
        assert_eq!(
            RuntimeTensorValue::fill(&points_type(), &[2, 4], element, provenance),
            Err(TypedProgramEvalError::TensorExtents {
                error: ExtentError::FixedExtentMismatch {
                    axis: 2,
                    expected: 3,
                    actual: 4
                },
                provenance,
            })
        );
        let value = RuntimeTensorValue::fill(&points_type(), &[2, 3], element, provenance).unwrap();
        for axis in [i64::MIN, 0, 3] {
            assert_eq!(
                value.size(axis, provenance),
                Err(TypedProgramEvalError::TensorAxisOutOfBounds {
                    axis,
                    rank: 2,
                    provenance
                })
            );
        }
    }
}
