use super::*;
use rumoca_core::ExtentConstraint;

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct RuntimeTensorLayout {
    pub(super) register_count: usize,
    pub(super) inputs: Box<[SolveRuntimeTensorType]>,
    pub(super) results: Box<[SolveRuntimeTensorType]>,
}

impl TypedProgram {
    pub fn runtime_tensor_count(&self) -> usize {
        self.runtime_tensors.register_count
    }

    pub fn runtime_tensor_inputs(&self) -> &[SolveRuntimeTensorType] {
        &self.runtime_tensors.inputs
    }

    pub fn runtime_tensor_results(&self) -> &[SolveRuntimeTensorType] {
        &self.runtime_tensors.results
    }
}

impl<'program> TypedProgramBuilder<'program> {
    pub fn runtime_tensor_input(
        &self,
        ordinal: usize,
        provenance: Span,
    ) -> Result<ProgramRuntimeTensor<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        if ordinal >= self.runtime_tensor_inputs.len() {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        let id = SolveRuntimeTensorId(checked_ordinal(ordinal, provenance)?);
        Ok(ProgramRuntimeTensor {
            id,
            marker: PhantomData,
        })
    }

    pub fn runtime_fill(
        &mut self,
        tensor_type: SolveRuntimeTensorType,
        element: ProgramRegister<'program>,
        lengths: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<ProgramRuntimeTensor<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let element_type = self.register_type(element, provenance)?;
        if !element_type.dimensions().is_empty()
            || element_type.element_type() != tensor_type.element_type()
            || lengths.len() != tensor_type.axes().len()
        {
            return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance });
        }
        for &length in lengths {
            self.require_runtime_integer(length, provenance)?;
        }
        let issued = self.issue_runtime_tensor(tensor_type.clone(), provenance)?;
        let tensor = SolveRuntimeTensorOperation::Fill {
            destination: issued.id,
            tensor_type,
            element: element.id,
            lengths: lengths.iter().map(|length| length.id).collect(),
        };
        self.push(SolveOperation::RuntimeTensor { tensor }, provenance);
        Ok(issued)
    }

    /// Transfer a runtime payload to a compatible declaration, checking its
    /// concrete extents before issuing the destination at execution time.
    pub fn runtime_constrain(
        &mut self,
        tensor: ProgramRuntimeTensor<'program>,
        tensor_type: SolveRuntimeTensorType,
        provenance: Span,
    ) -> Result<ProgramRuntimeTensor<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let source = self.runtime_tensor_type(tensor, provenance)?;
        if source.element_type() != tensor_type.element_type()
            || !rumoca_core::compatible_extent_constraints(source.axes(), tensor_type.axes())
        {
            return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance });
        }
        let destination = self.issue_runtime_tensor(tensor_type.clone(), provenance)?;
        let tensor = SolveRuntimeTensorOperation::Constrain {
            destination: destination.id,
            tensor: tensor.id,
            tensor_type,
        };
        self.push(SolveOperation::RuntimeTensor { tensor }, provenance);
        Ok(destination)
    }

    pub fn runtime_size(
        &mut self,
        tensor: ProgramRuntimeTensor<'program>,
        axis: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        self.runtime_tensor_type(tensor, provenance)?;
        self.require_runtime_integer(axis, provenance)?;
        let value_type = SolveValueType::scalar(SolveScalarType::integer(self.arithmetic));
        let destination = self.issue_register(value_type, provenance)?;
        let tensor = SolveRuntimeTensorOperation::Size {
            destination: destination.id,
            tensor: tensor.id,
            axis: axis.id,
        };
        self.push(SolveOperation::RuntimeTensor { tensor }, provenance);
        Ok(destination)
    }

    pub fn runtime_sum(
        &mut self,
        tensor: ProgramRuntimeTensor<'program>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let element = self.runtime_tensor_type(tensor, provenance)?.element_type();
        if !element.is_numeric() {
            return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance });
        }
        let destination = self.issue_register(SolveValueType::scalar(element), provenance)?;
        let tensor = SolveRuntimeTensorOperation::Sum {
            destination: destination.id,
            tensor: tensor.id,
        };
        self.push(SolveOperation::RuntimeTensor { tensor }, provenance);
        Ok(destination)
    }

    pub fn runtime_index(
        &mut self,
        tensor: ProgramRuntimeTensor<'program>,
        indices: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let tensor_type = self.runtime_tensor_type(tensor, provenance)?;
        let element = tensor_type.element_type();
        self.require_runtime_subscripts(tensor_type.axes().len(), indices, provenance)?;
        let destination = self.issue_register(SolveValueType::scalar(element), provenance)?;
        let tensor = SolveRuntimeTensorOperation::Index {
            destination: destination.id,
            tensor: tensor.id,
            indices: indices.iter().map(|index| index.id).collect(),
        };
        self.push(SolveOperation::RuntimeTensor { tensor }, provenance);
        Ok(destination)
    }

    pub fn runtime_update_element(
        &mut self,
        tensor: ProgramRuntimeTensor<'program>,
        indices: &[ProgramRegister<'program>],
        element: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<ProgramRuntimeTensor<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let tensor_type = self.runtime_tensor_type(tensor, provenance)?.clone();
        self.require_runtime_subscripts(tensor_type.axes().len(), indices, provenance)?;
        let element_type = self.register_type(element, provenance)?;
        if !element_type.dimensions().is_empty()
            || element_type.element_type() != tensor_type.element_type()
        {
            return Err(SolveProgramConstructionError::TypeMismatch { provenance });
        }
        let destination = self.issue_runtime_tensor(tensor_type, provenance)?;
        let tensor = SolveRuntimeTensorOperation::UpdateElement {
            destination: destination.id,
            tensor: tensor.id,
            indices: indices.iter().map(|index| index.id).collect(),
            element: element.id,
        };
        self.push(SolveOperation::RuntimeTensor { tensor }, provenance);
        Ok(destination)
    }

    pub fn runtime_project_view(
        &mut self,
        tensor: ProgramRuntimeTensor<'program>,
        axes: &[ProgramTensorViewAxis<'program>],
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let source = self.runtime_tensor_type(tensor, provenance)?;
        let invalid = || SolveProgramConstructionError::InvalidProjection { provenance };
        if axes.len() != source.axes().len() {
            return Err(invalid());
        }
        let mut dimensions = Vec::new();
        for (axis, constraint) in axes.iter().zip(source.axes()) {
            match (*axis, *constraint) {
                (ProgramTensorViewAxis::Index(index), _) => {
                    self.require_scalar_view_index(index, provenance)?;
                }
                (
                    ProgramTensorViewAxis::Span { origin, extent },
                    ExtentConstraint::Fixed(limit),
                ) if origin.checked_add(extent).is_some_and(|end| end <= limit) => {
                    dimensions.push(extent);
                }
                _ => return Err(invalid()),
            }
        }
        if dimensions.is_empty() {
            return Err(invalid());
        }
        let value_type =
            SolveValueType::tensor(source.element_type(), dimensions).map_err(|_| invalid())?;
        let destination = self.issue_register(value_type.clone(), provenance)?;
        let tensor = SolveRuntimeTensorOperation::ProjectView {
            destination: destination.id,
            tensor: tensor.id,
            axes: super::tensor::encode_view_axes(axes),
            value_type,
        };
        self.push(SolveOperation::RuntimeTensor { tensor }, provenance);
        Ok(destination)
    }

    /// Publish the next function-local tensor result in semantic field order.
    pub fn publish_runtime_tensor(
        &mut self,
        value: ProgramRuntimeTensor<'program>,
        provenance: Span,
    ) -> Result<usize, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let value_type = self.runtime_tensor_type(value, provenance)?.clone();
        let output = self.runtime_tensor_results.len();
        self.runtime_tensor_results.push(value_type);
        let tensor = SolveRuntimeTensorOperation::Publish {
            output,
            tensor: value.id,
        };
        self.push(SolveOperation::RuntimeTensor { tensor }, provenance);
        Ok(output)
    }

    pub(super) fn issue_runtime_tensor(
        &mut self,
        value_type: SolveRuntimeTensorType,
        provenance: Span,
    ) -> Result<ProgramRuntimeTensor<'program>, SolveProgramConstructionError> {
        let id = SolveRuntimeTensorId(checked_ordinal(self.runtime_tensors.len(), provenance)?);
        self.runtime_tensors.push(value_type);
        Ok(ProgramRuntimeTensor {
            id,
            marker: PhantomData,
        })
    }

    fn require_runtime_integer(
        &self,
        register: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let value_type = self.register_type(register, provenance)?;
        if value_type != &SolveValueType::scalar(SolveScalarType::integer(self.arithmetic)) {
            return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance });
        }
        Ok(())
    }

    fn require_runtime_subscripts(
        &self,
        rank: usize,
        indices: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        if indices.len() != rank {
            return Err(SolveProgramConstructionError::InvalidProjection { provenance });
        }
        for &index in indices {
            self.require_runtime_integer(index, provenance)?;
        }
        Ok(())
    }

    pub(super) fn runtime_tensor_type(
        &self,
        value: ProgramRuntimeTensor<'program>,
        provenance: Span,
    ) -> Result<&SolveRuntimeTensorType, SolveProgramConstructionError> {
        self.runtime_tensors
            .get(value.id.index())
            .ok_or(SolveProgramConstructionError::UnknownRegister { provenance })
    }
}
