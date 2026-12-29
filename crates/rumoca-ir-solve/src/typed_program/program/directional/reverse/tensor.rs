//! Reverse rules for selection, broadcasts, the cross product, aggregate
//! construction, views and element updates, and the untaken-zero guard.
//!
//! # Rules
//!
//! - `Select`: `λ_t += select(c, λ, 0)`, `λ_f += select(c, 0, λ)`.
//! - `BroadcastBinary` (`a ∘ s`): the pointwise rule of `a ∘ fill(s)`, so
//!   kinks match the directional form; the scalar's adjoint is the sum of the
//!   filled operand's.
//! - `Cross` (`c = a × b`): `λ_a += b × λ`, `λ_b += λ × a`, since
//!   `λ·(a × b) = a·(b × λ) = b·(λ × a)`.
//! - `Concatenate`: split the output adjoint along the same axis, dropping
//!   the trailing singleton axes added by promotion.
//! - `ConstructAggregate`: each element's adjoint is its element (or row)
//!   of `λ`.
//! - `ProjectView`: `λ` is added to the same view of the aggregate's adjoint.
//! - `UpdateElement` / `UpdateView`: the value's adjoint is that element (or
//!   view) of `λ`; the aggregate's is `λ` with it set to zero.
//!
//! # The untaken-zero guard
//!
//! Both operands of a `Select` are evaluated, and the untaken one receives an
//! exact zero adjoint. Pulled back through a pointwise rule, that zero
//! becomes `0 · ∂`. The kink rules already zero a partial that does not exist
//! (a quotient's at a zero divisor), but a rule that multiplies by a primal
//! value does not: `exp x` scales by `exp x` itself, so beside an overflowed
//! untaken `exp` the product is `0 · ∞ = NaN`. An adjoint that may carry such a zero is
//! marked, and on a marked adjoint a pointwise contribution is zero wherever
//! its cotangent is exactly zero. The pullback is linear in the cotangent, so
//! this changes no finite result; it only replaces `0 · ±∞` and `0 · NaN`
//! with the zero the untaken branch contributes. Unmarked adjoints, which are
//! all of them in a body with no `Select`, pay nothing.

use super::*;

impl<'program> ReverseBuilder<'_, 'program> {
    pub(super) fn pull_back_reduction(
        &mut self,
        operand: SolveRegisterId,
        operator: SolveReductionOperator,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let value_type = self.type_of(operand);
        let comparison = match operator {
            SolveReductionOperator::Sum => {
                let contribution =
                    self.builder
                        .fill(cotangent, value_type.dimensions().to_vec(), provenance)?;
                return self.accumulate(operand, contribution, provenance);
            }
            SolveReductionOperator::Minimum => SolveBinaryOperator::Min,
            SolveReductionOperator::Maximum => SolveBinaryOperator::Max,
            _ => return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance }),
        };
        let source = self.value(operand, provenance)?;
        let indices = reduction::winning_indices(
            self.builder,
            comparison,
            source,
            value_type.dimensions(),
            provenance,
        )?;
        let zero = self.zero(&value_type, provenance)?;
        let contribution = self
            .builder
            .update_element(zero, cotangent, &indices, provenance)?;
        self.accumulate(operand, contribution, provenance)
    }

    /// The forward replay of the operations this module pulls back.
    pub(super) fn replay_tensor(
        &mut self,
        operation: &SolveOperation,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        match operation {
            SolveOperation::Select {
                condition,
                if_true,
                if_false,
                ..
            } => {
                let condition = self.value(*condition, provenance)?;
                let if_true = self.value(*if_true, provenance)?;
                let if_false = self.value(*if_false, provenance)?;
                self.builder
                    .select(condition, if_true, if_false, provenance)
            }
            SolveOperation::BroadcastBinary {
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
                ..
            } => {
                let aggregate = self.value(*aggregate, provenance)?;
                let scalar = self.value(*scalar, provenance)?;
                self.builder.broadcast_binary(
                    *operator,
                    aggregate,
                    scalar,
                    *scalar_on_lhs,
                    provenance,
                )
            }
            SolveOperation::Cross { lhs, rhs, .. } => {
                let (lhs, rhs) = (self.value(*lhs, provenance)?, self.value(*rhs, provenance)?);
                self.builder.cross(lhs, rhs, provenance)
            }
            SolveOperation::Concatenate { axis, operands, .. } => {
                let values = self.values_of(operands, provenance)?;
                self.builder.concatenate(*axis, &values, provenance)
            }
            SolveOperation::ConstructAggregate {
                destination,
                elements,
            } => {
                let dimensions = self.type_of(*destination).dimensions().to_vec();
                let elements = self.values_of(elements, provenance)?;
                self.builder
                    .construct_aggregate(&elements, dimensions, provenance)
            }
            _ => self.replay_view(operation, provenance),
        }
    }

    fn replay_view(
        &mut self,
        operation: &SolveOperation,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        match operation {
            SolveOperation::ProjectSlice {
                destination,
                aggregate,
                origin,
            } => {
                let shape = self.type_of(*destination).dimensions().to_vec();
                let source = self.value(*aggregate, provenance)?;
                self.builder
                    .project_slice(source, origin.to_vec(), shape, provenance)
            }
            SolveOperation::UpdateSlice {
                aggregate,
                value,
                origin,
                ..
            } => {
                let source = self.value(*aggregate, provenance)?;
                let written = self.value(*value, provenance)?;
                self.builder
                    .update_slice(source, written, origin.to_vec(), provenance)
            }
            SolveOperation::ProjectView {
                aggregate, axes, ..
            } => {
                let aggregate = self.value(*aggregate, provenance)?;
                let axes = self.view_axes(axes, provenance)?;
                self.builder.project_view(aggregate, &axes, provenance)
            }
            SolveOperation::UpdateElement {
                aggregate,
                value,
                indices,
                ..
            } => {
                let aggregate = self.value(*aggregate, provenance)?;
                let value = self.value(*value, provenance)?;
                let indices = self.values_of(indices, provenance)?;
                self.builder
                    .update_element(aggregate, value, &indices, provenance)
            }
            SolveOperation::UpdateView {
                aggregate,
                value,
                axes,
                ..
            } => {
                let aggregate = self.value(*aggregate, provenance)?;
                let value = self.value(*value, provenance)?;
                let axes = self.view_axes(axes, provenance)?;
                self.builder
                    .update_view(aggregate, value, &axes, provenance)
            }
            _ => Err(SolveProgramConstructionError::InvalidRegion { provenance }),
        }
    }

    /// The backward rules of the operations this module replays.
    pub(super) fn pull_back_tensor(
        &mut self,
        operation: &SolveOperation,
        destination: SolveRegisterId,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        match operation {
            SolveOperation::Select {
                condition,
                if_true,
                if_false,
                ..
            } => {
                let condition = self.value(*condition, provenance)?;
                let zero = self.zero(&self.type_of(destination), provenance)?;
                let to_true = self
                    .builder
                    .select(condition, cotangent, zero, provenance)?;
                let to_false = self
                    .builder
                    .select(condition, zero, cotangent, provenance)?;
                self.current_guard = true;
                self.accumulate(*if_true, to_true, provenance)?;
                self.accumulate(*if_false, to_false, provenance)
            }
            SolveOperation::BroadcastBinary {
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
                ..
            } => self.pull_back_broadcast(
                *operator,
                (*aggregate, *scalar, *scalar_on_lhs),
                destination,
                cotangent,
                provenance,
            ),
            SolveOperation::Cross { lhs, rhs, .. } => {
                let (a, b) = (self.value(*lhs, provenance)?, self.value(*rhs, provenance)?);
                let to_lhs = self.builder.cross(b, cotangent, provenance)?;
                let to_rhs = self.builder.cross(cotangent, a, provenance)?;
                self.accumulate(*lhs, to_lhs, provenance)?;
                self.accumulate(*rhs, to_rhs, provenance)
            }
            SolveOperation::Concatenate { axis, operands, .. } => self.pull_back_concatenate(
                operands,
                *axis as usize,
                destination,
                cotangent,
                provenance,
            ),
            SolveOperation::ConstructAggregate { elements, .. } => {
                self.pull_back_construct(elements, destination, cotangent, provenance)
            }
            _ => self.pull_back_view(operation, destination, cotangent, provenance),
        }
    }

    fn pull_back_view(
        &mut self,
        operation: &SolveOperation,
        destination: SolveRegisterId,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        match operation {
            SolveOperation::ProjectSlice {
                aggregate, origin, ..
            } => {
                // Contributions can overlap, even if no two forward stores do.
                let current = self.adjoint_or_zero(*aggregate, provenance)?;
                let shape = self.type_of(destination).dimensions().to_vec();
                let part =
                    self.builder
                        .project_slice(current, origin.to_vec(), shape, provenance)?;
                let sum =
                    self.builder
                        .binary(SolveBinaryOperator::Add, part, cotangent, provenance)?;
                let updated =
                    self.builder
                        .update_slice(current, sum, origin.to_vec(), provenance)?;
                self.replace_adjoint(*aggregate, updated);
                Ok(())
            }
            SolveOperation::UpdateSlice {
                aggregate,
                value,
                origin,
                ..
            } => {
                let shape = self.type_of(*value);
                let part = self.builder.project_slice(
                    cotangent,
                    origin.to_vec(),
                    shape.dimensions().to_vec(),
                    provenance,
                )?;
                self.accumulate(*value, part, provenance)?;
                let zero = self.zero(&shape, provenance)?;
                let cleared =
                    self.builder
                        .update_slice(cotangent, zero, origin.to_vec(), provenance)?;
                self.accumulate(*aggregate, cleared, provenance)
            }
            SolveOperation::ProjectView {
                aggregate, axes, ..
            } => {
                let current = self.adjoint_or_zero(*aggregate, provenance)?;
                let axes = self.view_axes(axes, provenance)?;
                let view = self.builder.project_view(current, &axes, provenance)?;
                let sum =
                    self.builder
                        .binary(SolveBinaryOperator::Add, view, cotangent, provenance)?;
                let updated = self.builder.update_view(current, sum, &axes, provenance)?;
                self.replace_adjoint(*aggregate, updated);
                Ok(())
            }
            SolveOperation::UpdateElement {
                aggregate,
                value,
                indices,
                ..
            } => {
                let indices = self.values_of(indices, provenance)?;
                let element = self
                    .builder
                    .project_element_dynamic(cotangent, &indices, provenance)?;
                self.accumulate(*value, element, provenance)?;
                let zero = self.zero(&self.type_of(*value), provenance)?;
                let cleared = self
                    .builder
                    .update_element(cotangent, zero, &indices, provenance)?;
                self.accumulate(*aggregate, cleared, provenance)
            }
            SolveOperation::UpdateView {
                aggregate,
                value,
                axes,
                ..
            } => {
                let axes = self.view_axes(axes, provenance)?;
                let view = self.builder.project_view(cotangent, &axes, provenance)?;
                self.accumulate(*value, view, provenance)?;
                let zero = self.zero(&self.type_of(*value), provenance)?;
                let cleared = self
                    .builder
                    .update_view(cotangent, zero, &axes, provenance)?;
                self.accumulate(*aggregate, cleared, provenance)
            }
            _ => Err(SolveProgramConstructionError::InvalidRegion { provenance }),
        }
    }

    /// `a ∘ s` (or `s ∘ a`) as the pointwise `a ∘ fill(s)`.
    fn pull_back_broadcast(
        &mut self,
        operator: SolveBinaryOperator,
        (aggregate, scalar, scalar_on_lhs): (SolveRegisterId, SolveRegisterId, bool),
        destination: SolveRegisterId,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let value_type = self.type_of(destination);
        let primal = self.value(destination, provenance)?;
        let aggregate_value = self.value(aggregate, provenance)?;
        let scalar_value = self.value(scalar, provenance)?;
        let filled =
            self.builder
                .fill(scalar_value, value_type.dimensions().to_vec(), provenance)?;
        let (values, registers) = if scalar_on_lhs {
            (
                [filled, aggregate_value],
                [(scalar, true), (aggregate, false)],
            )
        } else {
            (
                [aggregate_value, filled],
                [(aggregate, false), (scalar, true)],
            )
        };
        for (side, &(register, is_scalar)) in registers.iter().enumerate() {
            if !is_real(&self.type_of(register)) {
                continue;
            }
            let operand = |index: usize| Directional {
                primal: values[index],
                tangent: (index == side).then_some(cotangent),
            };
            let Some(contribution) = tangent_of_binary_source(
                self.builder,
                operator,
                [operand(0), operand(1)],
                primal,
                &value_type,
                provenance,
                false,
            )?
            else {
                continue;
            };
            let contribution = self.zero_guard(contribution, cotangent, provenance)?;
            let contribution = if is_scalar {
                self.builder
                    .reduce(SolveReductionOperator::Sum, contribution, provenance)?
            } else {
                contribution
            };
            self.accumulate(register, contribution, provenance)?;
        }
        Ok(())
    }

    /// Checked concatenation partitions the output along one axis. Traverse
    /// the original operand list so a repeated register receives every part.
    fn pull_back_concatenate(
        &mut self,
        operands: &[SolveRegisterId],
        axis: usize,
        destination: SolveRegisterId,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let rank = self.type_of(destination).dimensions().len();
        let mut origin = vec![0; rank];
        for &operand in operands {
            let ty = self.type_of(operand);
            let shape = ty.dimensions();
            let part = if shape.is_empty() {
                self.builder
                    .project_element(cotangent, origin.clone(), provenance)?
            } else if shape.len() == rank {
                self.builder
                    .project_slice(cotangent, origin.clone(), shape.to_vec(), provenance)?
            } else {
                self.project_promoted_operand(cotangent, &origin, shape, provenance)?
            };
            self.accumulate(operand, part, provenance)?;
            origin[axis] += shape.get(axis).copied().unwrap_or(1);
        }
        Ok(())
    }

    /// Each trailing unit axis introduced by promotion becomes a one-based
    /// index. Retain every original axis, including any unit extents.
    fn project_promoted_operand(
        &mut self,
        cotangent: ProgramRegister<'program>,
        origin: &[u32],
        shape: &[u32],
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        let mut axes = Vec::with_capacity(origin.len());
        for (&start, &extent) in origin.iter().zip(shape) {
            axes.push(ProgramTensorViewAxis::Span {
                origin: start,
                extent,
            });
        }
        for &start in &origin[shape.len()..] {
            let index = SolveValue::integer(self.builder.arithmetic, i64::from(start) + 1)
                .map_err(|_| SolveProgramConstructionError::ProfileMismatch { provenance })?;
            axes.push(ProgramTensorViewAxis::Index(
                self.builder.constant(index, provenance)?,
            ));
        }
        self.builder.project_view(cotangent, &axes, provenance)
    }

    /// Element `k` of a construction is element `k` (row-major) of `λ`, or
    /// row `k` when the elements are aggregates.
    fn pull_back_construct(
        &mut self,
        elements: &[SolveRegisterId],
        destination: SolveRegisterId,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let dimensions = self.type_of(destination).dimensions().to_vec();
        for (position, &element) in elements.iter().enumerate() {
            let element_type = self.type_of(element);
            if !is_real(&element_type) {
                continue;
            }
            let part = if element_type.dimensions().is_empty() {
                let indices = row_major_indices(position, &dimensions);
                self.builder
                    .project_element(cotangent, indices, provenance)?
            } else {
                let row = i64::try_from(position + 1)
                    .map_err(|_| SolveProgramConstructionError::InvalidAggregate { provenance })?;
                let row = SolveValue::integer(self.builder.arithmetic, row)
                    .map_err(|_| SolveProgramConstructionError::ProfileMismatch { provenance })?;
                let row = self.builder.constant(row, provenance)?;
                let mut axes = vec![ProgramTensorViewAxis::Index(row)];
                axes.extend(
                    element_type
                        .dimensions()
                        .iter()
                        .map(|&extent| ProgramTensorViewAxis::Span { origin: 0, extent }),
                );
                self.builder.project_view(cotangent, &axes, provenance)?
            };
            self.accumulate(element, part, provenance)?;
        }
        Ok(())
    }

    fn view_axes(
        &self,
        axes: &[SolveTensorViewAxis],
        provenance: Span,
    ) -> Result<Vec<ProgramTensorViewAxis<'program>>, SolveProgramConstructionError> {
        axes.iter()
            .map(|axis| {
                Ok(match *axis {
                    SolveTensorViewAxis::Index(index) => {
                        ProgramTensorViewAxis::Index(self.value(index, provenance)?)
                    }
                    SolveTensorViewAxis::Span { origin, extent } => {
                        ProgramTensorViewAxis::Span { origin, extent }
                    }
                    SolveTensorViewAxis::Window { start, extent } => {
                        ProgramTensorViewAxis::Window {
                            start: self.value(start, provenance)?,
                            extent,
                        }
                    }
                })
            })
            .collect()
    }

    fn adjoint_or_zero(
        &mut self,
        register: SolveRegisterId,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        match self.adjoints[register.index()] {
            Some(adjoint) => Ok(adjoint),
            None => self.zero(&self.type_of(register), provenance),
        }
    }

    /// Replace a register's adjoint with an update of it.
    pub(super) fn replace_adjoint(
        &mut self,
        register: SolveRegisterId,
        adjoint: ProgramRegister<'program>,
    ) {
        self.adjoints[register.index()] = Some(adjoint);
        self.guarded[register.index()] |= self.current_guard;
    }

    /// A pointwise `contribution` of `cotangent`, zero wherever the
    /// cotangent is exactly zero, when the operation's adjoint is marked
    /// (see the module documentation). The two have one type.
    pub(super) fn zero_guard(
        &mut self,
        contribution: ProgramRegister<'program>,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        if !self.current_guard {
            return Ok(contribution);
        }
        let value_type = self
            .builder
            .value_type_of(contribution, provenance)?
            .clone();
        if value_type != *self.builder.value_type_of(cotangent, provenance)? {
            return Err(SolveProgramConstructionError::TypeMismatch { provenance });
        }
        if value_type.dimensions().is_empty() {
            return guard_scalar(self.builder, contribution, cotangent, provenance);
        }
        let domain = StructuredIndexDomain {
            binders: value_type
                .dimensions()
                .iter()
                .enumerate()
                .map(|(axis, &extent)| StructuredIndexBinder {
                    provenance: rumoca_core::IndexBinderProvenance::Generated,
                    id: axis,
                    display_name: format!("i{axis}"),
                    lower: 1,
                    upper: i64::from(extent),
                    step: 1,
                })
                .collect(),
        };
        self.builder.map(
            domain,
            &[contribution, cotangent],
            SolveValueType::scalar(value_type.element_type()),
            provenance,
            |builder, captures, binders, output| {
                let contribution = builder.load(captures[0], provenance)?;
                let cotangent = builder.load(captures[1], provenance)?;
                let indices = binders
                    .iter()
                    .map(|binder| builder.load(*binder, provenance))
                    .collect::<Result<Vec<_>, _>>()?;
                let contribution =
                    builder.project_element_dynamic(contribution, &indices, provenance)?;
                let cotangent = builder.project_element_dynamic(cotangent, &indices, provenance)?;
                let guarded = guard_scalar(builder, contribution, cotangent, provenance)?;
                builder.store(output, guarded, provenance)
            },
        )
    }
}

/// `cotangent == 0 ? 0 : contribution`.
fn guard_scalar<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    contribution: ProgramRegister<'program>,
    cotangent: ProgramRegister<'program>,
    provenance: Span,
) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
    let zero = SolveValue::real(builder.arithmetic, 0.0);
    let zero = builder.constant(zero, provenance)?;
    let is_zero = builder.compare(SolveCompareOperator::Equal, cotangent, zero, provenance)?;
    builder.select(is_zero, zero, contribution, provenance)
}

/// Whether a `Select` can leave an untaken zero in an adjoint of `program`.
pub(super) fn contains_select(program: &TypedProgram, callees: &[SolvePureCallOwner]) -> bool {
    program
        .operations()
        .iter()
        .any(|operation| match operation.operation() {
            SolveOperation::Select { .. } => true,
            SolveOperation::Map { body, .. } => contains_select(body.body(), callees),
            SolveOperation::Conditional {
                if_true,
                else_ifs,
                otherwise,
                ..
            } => conditional_regions(if_true, else_ifs, otherwise)
                .any(|region| contains_select(region.body(), callees)),
            SolveOperation::Fold {
                transition,
                continuation,
                ..
            } => {
                contains_select(transition.body(), callees)
                    || continuation
                        .as_ref()
                        .is_some_and(|predicate| contains_select(predicate.body(), callees))
            }
            SolveOperation::Call { owner, .. } => callees
                .get(owner.index() as usize)
                .is_some_and(|callee| contains_select(callee.body(), callees)),
            _ => false,
        })
}

/// The row-major coordinates of the `position`-th element of `dimensions`.
fn row_major_indices(mut position: usize, dimensions: &[u32]) -> Vec<u32> {
    let mut indices = vec![0; dimensions.len()];
    for (index, &extent) in indices.iter_mut().zip(dimensions).rev() {
        let extent = extent as usize;
        *index = (position % extent) as u32;
        position /= extent;
    }
    indices
}
