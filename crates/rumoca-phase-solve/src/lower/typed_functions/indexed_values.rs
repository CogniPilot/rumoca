//! Projection of indexed values: element, slice, and tensor-view subscripts.

use super::*;

pub(super) fn scalar_index_expressions<'dae>(
    subscripts: dae::SubscriptsView<'dae>,
) -> Option<Vec<dae::ExprId<'dae>>> {
    subscripts
        .iter()
        .map(|subscript| match subscript {
            dae::SubscriptView::Index { expression, .. } => Some(expression),
            _ => None,
        })
        .collect()
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    pub(super) fn index(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        base: dae::ExprId<'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let base_type = self
            .view
            .expression(base)
            .and_then(|expression| self.view.value_type(expression.value_type_id()))
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        if base_type.runtime_axes().is_some() {
            let base = self.expression(base)?.only_runtime_tensor(at)?;
            return self.project_runtime_index(value_type, base, subscripts, at);
        }
        if self.needs_indexed_slice(subscripts) {
            return self.indexed_slice(value_type, base, subscripts, at);
        }
        let base = self.expression(base)?;
        let base_types =
            lower_value_type_leaves(self.view, base.value_type, self.builder.arithmetic())?;
        let result_types =
            lower_value_type_leaves(self.view, value_type, self.builder.arithmetic())?;
        if base.leaves.len() != base_types.len() || base.leaves.len() != result_types.len() {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        if self.static_slices(subscripts) {
            let outer_origin = self.contiguous_slice_origin(subscripts, at)?;
            let leaves = base
                .leaves
                .iter()
                .zip(&base_types)
                .zip(&result_types)
                .map(|((&register, base_type), result_type)| {
                    let mut origin = outer_origin.clone();
                    origin.resize(base_type.dimensions().len(), 0);
                    self.builder.project_slice(
                        register,
                        origin,
                        result_type.dimensions().to_vec(),
                        at,
                    )
                })
                .collect::<Result<Vec<_>, _>>()?;
            return Ok(LoweredValue::fixed(value_type, leaves));
        }
        if subscripts.iter().any(|subscript| {
            matches!(
                subscript,
                dae::SubscriptView::Whole { .. } | dae::SubscriptView::Slice { .. }
            )
        }) {
            if base.leaves.len() != 1 {
                return Err(solve::SolveProgramConstructionError::InvalidProjection {
                    provenance: at,
                });
            }
            let axes = self.tensor_view_axes(subscripts, result_types[0].dimensions(), at)?;
            let result = self.builder.project_view(base.leaves[0], &axes, at)?;
            return Ok(LoweredValue::scalar(value_type, result));
        }
        let index_expressions = scalar_index_expressions(subscripts)
            .ok_or(solve::SolveProgramConstructionError::InvalidProjection { provenance: at })?;
        let static_indices = self.literal_indices(&index_expressions);
        // A literal subscript of a leaf with more axes than subscripts (one
        // field column of an array of records) selects a view, whose index axes
        // are registers like any run-time subscript.
        let needs_registers = static_indices.is_none()
            || base_types
                .iter()
                .any(|base_type| base_type.dimensions().len() != index_expressions.len());
        let dynamic_indices = needs_registers.then(|| {
            index_expressions
                .iter()
                .map(|expression| self.expression(*expression)?.only_register(at))
                .collect::<Result<Vec<_>, _>>()
        });
        let dynamic_indices = dynamic_indices.transpose()?;
        let mut leaves = Vec::with_capacity(base.leaves.len());
        for ((&register, base_type), result_type) in
            base.leaves.iter().zip(&base_types).zip(&result_types)
        {
            let result = self.project_indexed_leaf(
                register,
                base_type.dimensions().len(),
                result_type.dimensions(),
                static_indices.as_deref(),
                dynamic_indices.as_deref(),
                at,
            )?;
            leaves.push(result);
        }
        Ok(LoweredValue::fixed(value_type, leaves))
    }

    fn project_runtime_index(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        base: solve::ProgramRuntimeTensor<'program>,
        subscripts: dae::SubscriptsView<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let result = self
            .view
            .value_type(value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        if result.dimensions().is_empty() {
            let indices = self.runtime_projection_indices(subscripts, at)?;
            let register = self.builder.runtime_index(base, &indices, at)?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        let axes = self.tensor_view_axes(subscripts, result.dimensions(), at)?;
        let register = self.builder.runtime_project_view(base, &axes, at)?;
        Ok(LoweredValue::scalar(value_type, register))
    }

    pub(super) fn project_indexed_leaf(
        &mut self,
        register: solve::ProgramRegister<'program>,
        base_rank: usize,
        result_dimensions: &[u32],
        static_indices: Option<&[u32]>,
        dynamic_indices: Option<&[solve::ProgramRegister<'program>]>,
        at: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let index_count = static_indices.map_or_else(
            || dynamic_indices.map_or(0, |indices| indices.len()),
            |indices| indices.len(),
        );
        if base_rank == index_count {
            if let Some(indices) = static_indices {
                return self.builder.project_element(register, indices.to_vec(), at);
            }
            let indices =
                dynamic_indices.ok_or(solve::SolveProgramConstructionError::InvalidProjection {
                    provenance: at,
                })?;
            return self.builder.project_element_dynamic(register, indices, at);
        }
        let indices = dynamic_indices
            .ok_or(solve::SolveProgramConstructionError::InvalidProjection { provenance: at })?;
        let axes = leading_index_axes(indices, result_dimensions);
        self.builder.project_view(register, &axes, at)
    }

    /// A record array has one tensor per numeric field. Each tensor has the
    /// record axes first, then that field's own axes. Apply the same leading
    /// indices to all columns of the already evaluated RHS (MLS §10.5.3).
    pub(super) fn update_record_element(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        base: LoweredValue<'program, 'dae>,
        value: LoweredValue<'program, 'dae>,
        subscripts: dae::SubscriptsView<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let columns =
            lower_value_type_leaves(self.view, base.value_type, self.builder.arithmetic())?;
        if base.leaves.len() != columns.len()
            || value.leaves.len() != columns.len()
            || !base.runtime_tensors.is_empty()
            || !value.runtime_tensors.is_empty()
        {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        let leaves = base
            .leaves
            .into_iter()
            .zip(value.leaves)
            .zip(columns)
            .map(|((base, value), column)| {
                self.update_indexed(base, column.dimensions(), value, subscripts, at)
            })
            .collect::<Result<Vec<_>, _>>()?;
        Ok(LoweredValue::fixed(value_type, leaves))
    }

    /// Write `value` at the index subscripts of `base`. Full-rank Integer
    /// literals proved inside every extent issue the static element update,
    /// which cannot fault; every other index keeps the checked run-time
    /// update, whose fault happens only when the assignment runs.
    pub(super) fn update_indexed(
        &mut self,
        base: solve::ProgramRegister<'program>,
        base_dimensions: &[u32],
        value: solve::ProgramRegister<'program>,
        subscripts: dae::SubscriptsView<'dae>,
        at: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let index_expressions = scalar_index_expressions(subscripts)
            .ok_or(solve::SolveProgramConstructionError::InvalidTensorAlgebra { provenance: at })?;
        if let Some(indices) = self
            .literal_indices(&index_expressions)
            .filter(|indices| self.builder.element_in_bounds(base, indices))
        {
            return self.builder.update_element_static(base, value, indices, at);
        }
        let indices = index_expressions
            .iter()
            .map(|expression| self.expression(*expression)?.only_register(at))
            .collect::<Result<Vec<_>, _>>()?;
        if indices.len() < base_dimensions.len() {
            // MLS 10.5.3: the unsubscripted trailing axes are whole, so the
            // update replaces the sub-array the leading indices select.
            let axes = leading_index_axes(&indices, &base_dimensions[indices.len()..]);
            self.builder.update_view(base, value, &axes, at)
        } else {
            self.builder.update_element(base, value, &indices, at)
        }
    }

    pub(super) fn contiguous_slice_origin(
        &self,
        subscripts: dae::SubscriptsView<'dae>,
        at: rumoca_core::Span,
    ) -> Result<Vec<u32>, solve::SolveProgramConstructionError> {
        subscripts
            .iter()
            .map(|subscript| match subscript {
                dae::SubscriptView::Whole { .. } => Ok(0),
                dae::SubscriptView::Slice { expression, .. } => {
                    match self.slice_subscript(expression) {
                        slice_windows::SliceSubscript::Span { start } => {
                            slice_windows::span_origin(start, at)
                        }
                        _ => Err(solve::SolveProgramConstructionError::InvalidProjection {
                            provenance: at,
                        }),
                    }
                }
                dae::SubscriptView::Index { .. } => {
                    Err(solve::SolveProgramConstructionError::InvalidProjection { provenance: at })
                }
            })
            .collect()
    }

    pub(super) fn tensor_view_axes(
        &mut self,
        subscripts: dae::SubscriptsView<'dae>,
        result_dimensions: &[u32],
        at: rumoca_core::Span,
    ) -> Result<Vec<solve::ProgramTensorViewAxis<'program>>, solve::SolveProgramConstructionError>
    {
        let mut retained = result_dimensions.iter().copied();
        let axes = subscripts
            .iter()
            .map(|subscript| match subscript {
                dae::SubscriptView::Index { expression, .. } => self
                    .expression(expression)?
                    .only_register(at)
                    .map(solve::ProgramTensorViewAxis::Index),
                dae::SubscriptView::Whole { .. } => retained
                    .next()
                    .map(|extent| solve::ProgramTensorViewAxis::Span { origin: 0, extent })
                    .ok_or(solve::SolveProgramConstructionError::InvalidProjection {
                        provenance: at,
                    }),
                dae::SubscriptView::Slice { expression, .. } => {
                    let extent = retained.next().ok_or(
                        solve::SolveProgramConstructionError::InvalidProjection { provenance: at },
                    )?;
                    match self.slice_subscript(expression) {
                        slice_windows::SliceSubscript::Span { start } => {
                            let origin = slice_windows::span_origin(start, at)?;
                            Ok(solve::ProgramTensorViewAxis::Span { origin, extent })
                        }
                        slice_windows::SliceSubscript::Window {
                            start,
                            extent: window,
                        } if window == extent => {
                            let start = self.expression(start)?.only_register(at)?;
                            Ok(solve::ProgramTensorViewAxis::Window { start, extent })
                        }
                        _ => Err(solve::SolveProgramConstructionError::InvalidProjection {
                            provenance: at,
                        }),
                    }
                }
            })
            .collect::<Result<Vec<_>, _>>()?;
        if retained.next().is_some() {
            return Err(solve::SolveProgramConstructionError::InvalidProjection { provenance: at });
        }
        Ok(axes)
    }
}

/// The view axes of a partial index: one index axis per subscript register,
/// then a whole span over each trailing dimension (MLS 3.7 section 10.5.3).
pub(super) fn leading_index_axes<'program>(
    indices: &[solve::ProgramRegister<'program>],
    trailing: &[u32],
) -> Vec<solve::ProgramTensorViewAxis<'program>> {
    indices
        .iter()
        .copied()
        .map(solve::ProgramTensorViewAxis::Index)
        .chain(
            trailing
                .iter()
                .map(|&extent| solve::ProgramTensorViewAxis::Span { origin: 0, extent }),
        )
        .collect()
}

impl<'dae> ExpressionLowerer<'_, '_, 'dae> {
    /// The zero-based values of subscripts that are all integer literals.
    fn literal_indices(&self, expressions: &[dae::ExprId<'dae>]) -> Option<Vec<u32>> {
        expressions
            .iter()
            .map(|expression| {
                let node = self.view.expression(*expression)?;
                let dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(index)) =
                    node.operation()
                else {
                    return None;
                };
                index
                    .checked_sub(1)
                    .and_then(|index| u32::try_from(index).ok())
            })
            .collect()
    }
}
