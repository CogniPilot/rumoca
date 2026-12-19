use rumoca_core::{CheckedExtents, Span};
use rumoca_ir_solve::{
    SolveReductionOperator, SolveRuntimeTensorId, SolveRuntimeTensorOperation,
    SolveRuntimeTensorType, SolveScalarType, SolveTensorViewAxis, SolveValueKind, SolveValueType,
};

use super::{
    EvalFrame, Payload, TypedProgramEvalError, TypedValue, element_matches_type,
    elements::{
        ResolvedTensorViewAxis, modelica_coordinate, modelica_element_offset, project_tensor_view,
    },
    invalid, invalid_error, payload, scalar_element, scalar_integer,
    tensor::reduce_elements,
};

/// A tensor with concrete function-local extents and a checked payload.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct RuntimeTensorValue {
    shape: CheckedExtents,
    element_type: SolveScalarType,
    elements: Payload,
}

impl RuntimeTensorValue {
    pub const fn element_type(&self) -> SolveScalarType {
        self.element_type
    }

    /// Bind a dense row-major payload for bounds and copy tests.
    #[cfg(test)]
    fn from_elements(
        tensor_type: &SolveRuntimeTensorType,
        lengths: &[i64],
        elements: Vec<SolveValueKind>,
        provenance: Span,
    ) -> Result<Self, TypedProgramEvalError> {
        let shape = tensor_type
            .bind(lengths)
            .map_err(|error| TypedProgramEvalError::TensorExtents { error, provenance })?;
        let element_type = tensor_type.element_type();
        if elements.len() != shape.element_count()
            || elements
                .iter()
                .any(|&element| !element_matches_type(element, element_type))
        {
            return invalid("construct runtime tensor payload", provenance);
        }
        Ok(Self {
            shape,
            element_type,
            elements: Payload::of(elements),
        })
    }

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

    pub fn element(
        &self,
        indices: &[i64],
        provenance: Span,
    ) -> Result<SolveValueKind, TypedProgramEvalError> {
        let offset = modelica_element_offset(
            self.shape.dimensions(),
            indices,
            "project runtime tensor element",
            provenance,
        )?;
        self.elements
            .get(offset)
            .copied()
            .ok_or(invalid_error("project runtime tensor element", provenance))
    }

    pub fn project_view(
        &self,
        axes: &[SolveTensorViewAxis],
        coordinates: &[i64],
        destination: &SolveValueType,
        provenance: Span,
    ) -> Result<Vec<SolveValueKind>, TypedProgramEvalError> {
        let source = self.shape.dimensions();
        let invalid = || invalid_error("project runtime tensor view", provenance);
        if axes.len() != source.len() || destination.element_type() != self.element_type {
            return Err(invalid());
        }
        let mut coordinates = coordinates.iter().copied();
        let mut retained = destination.dimensions().iter().copied();
        let view = axes
            .iter()
            .zip(source.iter().copied())
            .enumerate()
            .map(|(axis, (selection, length))| match *selection {
                SolveTensorViewAxis::Index(_) => {
                    let index = coordinates.next().ok_or_else(invalid)?;
                    modelica_coordinate(axis, length, index, provenance)
                        .map(ResolvedTensorViewAxis::Index)
                }
                SolveTensorViewAxis::Span { origin, extent }
                    if retained.next() == Some(extent)
                        && origin.checked_add(extent).is_some_and(|end| end <= length) =>
                {
                    Ok(ResolvedTensorViewAxis::Span { origin })
                }
                SolveTensorViewAxis::Span { .. } | SolveTensorViewAxis::Window { .. } => {
                    Err(invalid())
                }
            })
            .collect::<Result<Vec<_>, _>>()?;
        if coordinates.next().is_some() || retained.next().is_some() {
            return Err(invalid());
        }
        project_tensor_view(source, &self.elements, &view, destination, provenance)
    }

    /// Update one element while preserving the shape and every shared value.
    pub fn update_element(
        mut self,
        indices: &[i64],
        element: SolveValueKind,
        provenance: Span,
    ) -> Result<Self, TypedProgramEvalError> {
        let offset = modelica_element_offset(
            self.shape.dimensions(),
            indices,
            "update runtime tensor element",
            provenance,
        )?;
        if !element_matches_type(element, self.element_type) {
            return invalid("update runtime tensor element", provenance);
        }
        let destination = self
            .elements
            .make_mut()
            .get_mut(offset)
            .ok_or_else(|| invalid_error("update runtime tensor element", provenance))?;
        *destination = element;
        Ok(self)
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
            SolveRuntimeTensorOperation::Index {
                destination,
                tensor,
                indices,
            } => {
                let indices = self.runtime_subscripts(indices, provenance)?;
                let element = self
                    .read_runtime_tensor(*tensor, provenance)?
                    .element(&indices, provenance)?;
                (*destination, element)
            }
            SolveRuntimeTensorOperation::ProjectView {
                destination,
                tensor,
                axes,
                value_type,
            } => {
                return self.eval_runtime_view(*destination, *tensor, axes, value_type, provenance);
            }
            SolveRuntimeTensorOperation::UpdateElement {
                destination,
                tensor,
                indices,
                element,
            } => {
                let indices = self.runtime_subscripts(indices, provenance)?;
                let element = scalar_element(self.read(*element, provenance)?, provenance)?;
                let value = self
                    .read_runtime_tensor(*tensor, provenance)?
                    .clone()
                    .update_element(&indices, element, provenance)?;
                return self.write_runtime_tensor(*destination, value, provenance);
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

    fn eval_runtime_view(
        &mut self,
        destination: rumoca_ir_solve::SolveRegisterId,
        tensor: SolveRuntimeTensorId,
        axes: &[SolveTensorViewAxis],
        value_type: &SolveValueType,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let coordinates = axes
            .iter()
            .filter_map(|axis| axis.index_register())
            .map(|index| scalar_integer(self.read(index, provenance)?, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let values = self.read_runtime_tensor(tensor, provenance)?.project_view(
            axes,
            &coordinates,
            value_type,
            provenance,
        )?;
        let value = TypedValue::checked(value_type.clone(), values, provenance)?;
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

    pub(super) fn bind_runtime_arguments(
        &mut self,
        arguments: Vec<RuntimeTensorValue>,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let inputs = self.program.runtime_tensor_inputs();
        if inputs.len() != arguments.len() {
            return invalid("bind runtime tensor arguments", provenance);
        }
        for ((argument, expected), slot) in arguments
            .into_iter()
            .zip(inputs)
            .zip(&mut self.storage.runtime_tensors)
        {
            *slot = Some(argument.constrain(expected, provenance)?);
        }
        Ok(())
    }

    pub(super) fn read_runtime_tensor(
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

    fn runtime_subscripts(
        &self,
        indices: &[rumoca_ir_solve::SolveRegisterId],
        provenance: Span,
    ) -> Result<Vec<i64>, TypedProgramEvalError> {
        indices
            .iter()
            .map(|index| scalar_integer(self.read(*index, provenance)?, provenance))
            .collect()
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
    fn dense_runtime_coordinates_use_modelica_indices_and_preserve_shared_values() {
        let real = |value: f64| SolveValueKind::Real64(value.to_bits());
        let values = (1..=6).map(|value| real(f64::from(value))).collect();
        let points =
            RuntimeTensorValue::from_elements(&points_type(), &[2, 3], values, span()).unwrap();
        assert_eq!(points.element(&[2, 2], span()).unwrap(), real(5.0));
        let updated = points
            .clone()
            .update_element(&[2, 2], real(8.0), span())
            .unwrap();
        assert_eq!(updated.element(&[2, 2], span()).unwrap(), real(8.0));
        assert_eq!(points.element(&[2, 2], span()).unwrap(), real(5.0));
        assert!(matches!(
            points.element(&[1, 0], span()),
            Err(TypedProgramEvalError::TensorIndexOutOfBounds {
                axis: 2,
                index: 0,
                extent: 3,
                ..
            })
        ));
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
