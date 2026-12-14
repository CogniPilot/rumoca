//! The typed function paths for primitive tensors with runtime extents.

use super::*;

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    pub(super) fn check_value_leaf_counts(
        &self,
        value: &LoweredValue<'program, 'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<(), solve::SolveProgramConstructionError> {
        let layout = value_types::lower_value_type_layout(
            self.view,
            value.value_type,
            self.builder.arithmetic(),
            false,
        )?;
        if value.leaves.len() != layout.leaves.len()
            || value.runtime_tensors.len() != layout.runtime_tensors.len()
        {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        Ok(())
    }

    pub(super) fn constrain_runtime_tensor(
        &mut self,
        mut value: LoweredValue<'program, 'dae>,
        target: dae::ValueTypeId<'dae>,
        target_type: &dae::ValueType,
        provenance: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let mismatch = || solve::SolveProgramConstructionError::TypeMismatch { provenance };
        let ([], [tensor]) = (
            value.leaves.as_slice(),
            value.runtime_tensors.as_mut_slice(),
        ) else {
            return Err(mismatch());
        };
        let axes = target_type.runtime_axes().ok_or_else(mismatch)?;
        let tensor_type = value_types::lower_runtime_tensor_type(
            target_type.scalar_type(),
            axes,
            self.builder.arithmetic(),
            provenance,
        )?;
        *tensor = self
            .builder
            .runtime_constrain(*tensor, tensor_type, provenance)?;
        value.value_type = target;
        Ok(value)
    }

    pub(super) fn runtime_tensor_builtin(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<Option<LoweredValue<'program, 'dae>>, solve::SolveProgramConstructionError> {
        let invalid = || solve::SolveProgramConstructionError::InvalidTensorAlgebra { provenance };
        if builtin == dae::PureBuiltin::Fill {
            let result_type = self.view.value_type(value_type).ok_or_else(invalid)?;
            let Some(axes) = result_type.runtime_axes() else {
                return Ok(None);
            };
            let tensor_type = value_types::lower_runtime_tensor_type(
                result_type.scalar_type(),
                axes,
                self.builder.arithmetic(),
                provenance,
            )?;
            let mut operands = arguments.iter();
            let element = self
                .expression(operands.next().ok_or_else(invalid)?)?
                .only_register(provenance)?;
            let extents = operands
                .map(|operand| self.expression(operand)?.only_register(provenance))
                .collect::<Result<Vec<_>, _>>()?;
            let tensor = self
                .builder
                .runtime_fill(tensor_type, element, &extents, provenance)?;
            return Ok(Some(LoweredValue {
                value_type,
                leaves: Vec::new(),
                runtime_tensors: vec![tensor],
            }));
        }
        if !matches!(builtin, dae::PureBuiltin::Size | dae::PureBuiltin::Sum) {
            return Ok(None);
        }
        let operand = arguments.get(0).ok_or_else(invalid)?;
        let operand_type = self
            .view
            .expression(operand)
            .and_then(|expression| self.view.value_type(expression.value_type_id()))
            .ok_or_else(invalid)?;
        let Some(axes) = operand_type.runtime_axes() else {
            return Ok(None);
        };
        let rank = axes.len();
        let value = self.expression(operand)?;
        let ([], [tensor]) = (value.leaves.as_slice(), value.runtime_tensors.as_slice()) else {
            return Err(invalid());
        };
        let result = match builtin {
            dae::PureBuiltin::Sum => self.builder.runtime_sum(*tensor, provenance)?,
            dae::PureBuiltin::Size => match arguments.get(1) {
                Some(axis) => {
                    let axis = self.expression(axis)?.only_register(provenance)?;
                    self.builder.runtime_size(*tensor, axis, provenance)?
                }
                None => self.runtime_tensor_extents(*tensor, rank, provenance)?,
            },
            _ => unreachable!("checked shape or reduction operation"),
        };
        Ok(Some(LoweredValue::scalar(value_type, result)))
    }

    pub(super) fn runtime_projection_indices(
        &mut self,
        subscripts: dae::SubscriptsView<'dae>,
        provenance: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramRegister<'program>>, solve::SolveProgramConstructionError> {
        let indices = super::indexed_values::scalar_index_expressions(subscripts)
            .ok_or(solve::SolveProgramConstructionError::InvalidProjection { provenance })?;
        indices
            .into_iter()
            .map(|index| self.expression(index)?.only_register(provenance))
            .collect()
    }

    fn runtime_tensor_extents(
        &mut self,
        tensor: solve::ProgramRuntimeTensor<'program>,
        rank: usize,
        provenance: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let invalid = || solve::SolveProgramConstructionError::InvalidTensorAlgebra { provenance };
        let rank = u32::try_from(rank).map_err(|_| invalid())?;
        let mut lengths = Vec::with_capacity(rank as usize);
        for axis in 1..=rank {
            let axis = solve::SolveValue::integer(self.builder.arithmetic(), i64::from(axis))
                .map_err(|_| invalid())?;
            let axis = self.builder.constant(axis, provenance)?;
            lengths.push(self.builder.runtime_size(tensor, axis, provenance)?);
        }
        self.builder
            .construct_aggregate(&lengths, vec![rank], provenance)
    }
}
