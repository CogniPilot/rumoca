//! Checked forward directional transformation for compact typed programs.
//!
//! The transform duplicates differentiable aggregate values, never their
//! coordinates. Structured regions and tensor operations remain structured;
//! an unsupported vocabulary item rejects the directional owner as a whole.
//!
//! Where an operation is not differentiable, the tangent follows the kink rules
//! stated once in `rumoca_eval_solve::reverse` (a partial that does not exist
//! contributes zero, never a non-finite value), so these owners agree with the
//! forward dual lowering and reverse rows; `rumoca_phase_solve`'s
//! `kink_rule_tests` pins the three together.

mod arithmetic;
mod assigned_state;
mod linear_solve;
mod mapped;
mod paired;
mod pointwise;
mod reduction;
mod relation;
mod reverse;
pub use relation::{
    SolveAggregateBinaryDirectionalSource, SolveAggregateDirectionalColumns,
    SolveAggregateUnaryDirectionalSource, SolveBinaryDirectionalSource,
    SolveUnaryDirectionalSource,
};
pub use reverse::SolvePureCallReverseOwner;

use arithmetic::DirectionalArithmetic;
use pointwise::{
    pointwise_binary_operator, pointwise_broadcast_operator, pointwise_unary_operator,
};

use super::*;
use crate::typed_program::call::{
    SolvePureCallDirectionalOwner, SolvePureCallOutput, SolvePureCallTableView,
    directional_output_locations,
};

#[derive(Clone, Copy)]
struct DirectionalContext<'owner> {
    outputs: &'owner [SolvePureCallOutput],
    locations: &'owner [usize],
    paired: bool,
}

#[derive(Clone, Copy)]
struct Directional<T> {
    primal: T,
    // None denotes a discrete payload or a construction-known zero tangent.
    tangent: Option<T>,
}

impl TypedProgram {
    pub(in crate::typed_program) fn derive_directional_owner(
        &self,
        inputs: &[SolveValueType],
        outputs: &[SolvePureCallOutput],
        available: SolvePureCallTableView<'_>,
        provenance: Span,
    ) -> Result<Option<SolvePureCallDirectionalOwner>, SolveProgramConstructionError> {
        if !self.runtime_tensor_inputs().is_empty()
            || !program_supports_directional(self, available, true)
        {
            return Ok(None);
        }
        let directional_inputs = expand_types(inputs);
        let directional_outputs = expand_outputs(outputs);
        let locations: Vec<_> = directional_output_locations(outputs).collect();
        let context = DirectionalContext {
            outputs: &directional_outputs,
            locations: &locations,
            paired: false,
        };
        let body = derive_program(self, inputs.len(), outputs.len(), available, context, None)?;
        if body.slots().len() < directional_inputs.len() + directional_outputs.len() {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        let dependencies = crate::typed_program::call::dependency::derive_with_execution(
            &body,
            directional_inputs.len(),
            directional_outputs.len(),
            available,
        )?;
        let projections = crate::typed_program::call::dependency::value_projection::derive(
            &body,
            directional_inputs.len(),
            &directional_outputs,
            available,
        );
        let affinity = crate::typed_program::call::dependency::affinity::derive(
            &body,
            directional_inputs.len(),
            directional_outputs.len(),
            available,
        );
        Ok(Some(SolvePureCallDirectionalOwner::new(
            directional_inputs,
            directional_outputs,
            body,
            dependencies,
            projections,
            affinity,
            provenance,
        )?))
    }
}

fn is_real(value_type: &SolveValueType) -> bool {
    matches!(value_type.element_type(), SolveScalarType::Real { .. })
}

/// Whether a pointwise-lifted result of `value_type` is admitted: a scalar or
/// non-Real result needs no map, and an aggregate Real result needs a map
/// domain the arithmetic profile checks.
fn pointwise_admitted(
    program: &TypedProgram,
    value_type: &SolveValueType,
    provenance: Span,
) -> bool {
    value_type.dimensions().is_empty()
        || !is_real(value_type)
        || pointwise::domain_admitted(program.arithmetic(), value_type, provenance)
}

fn expand_types(types: &[SolveValueType]) -> Vec<SolveValueType> {
    types
        .iter()
        .flat_map(|value_type| {
            std::iter::once(value_type.clone())
                .chain(is_real(value_type).then(|| value_type.clone()))
        })
        .collect()
}

/// Each primal output followed by its tangent when it carries one; a tangent
/// keeps its primal's kind, so assertion outputs stay effect outputs.
fn expand_outputs(outputs: &[SolvePureCallOutput]) -> Vec<SolvePureCallOutput> {
    let mut expanded = Vec::new();
    let locations: Vec<_> = directional_output_locations(outputs).collect();
    for (index, output) in outputs.iter().enumerate() {
        for _ in 0..1 + usize::from(output.carries_tangent()) {
            let value = output.message_predicate_output(index).map_or_else(
                || output.clone(),
                |predicate| {
                    SolvePureCallOutput::assertion_message_value(
                        output.value_type().clone(),
                        expanded.len() - locations[predicate],
                    )
                },
            );
            expanded.push(value);
        }
    }
    expanded
}

// The arms are a differentiability dispatch table; splitting them hides the total.
// SPEC_0021: Exception - exhaustive match over SolveOperation variants.
#[allow(clippy::too_many_lines)]
fn program_supports_directional(
    program: &TypedProgram,
    available: SolvePureCallTableView<'_>,
    checks_allowed: bool,
) -> bool {
    program
        .operations()
        .iter()
        .all(|operation| match operation.operation() {
            SolveOperation::CheckFinite { .. } => checks_allowed,
            SolveOperation::AssignedState { .. } => true,
            SolveOperation::AssignedConditional { program } => {
                program_supports_directional(program.if_true().body(), available, checks_allowed)
                    && program_supports_directional(
                        program.if_false().body(),
                        available,
                        checks_allowed,
                    )
            }
            SolveOperation::CheckAssertion { message, .. } => {
                checks_allowed
                    && match message {
                        SolveAssertionMessage::NoCaptures => true,
                        SolveAssertionMessage::Captures { program } => {
                            program_supports_directional(program.body(), available, checks_allowed)
                        }
                    }
            }
            SolveOperation::Map { body, .. } => {
                program_supports_directional(body.body(), available, false)
            }
            SolveOperation::BroadcastBinary {
                destination,
                operator,
                ..
            } if pointwise_broadcast_operator(*operator) => program
                .register_types()
                .get(destination.index())
                .is_some_and(|value_type| {
                    pointwise_admitted(program, value_type, operation.provenance())
                }),
            SolveOperation::Binary {
                destination,
                operator,
                ..
            } if pointwise_binary_operator(*operator) => program
                .register_types()
                .get(destination.index())
                .is_some_and(|value_type| {
                    pointwise_admitted(program, value_type, operation.provenance())
                }),
            SolveOperation::Reduce {
                operand,
                operator: SolveReductionOperator::Minimum | SolveReductionOperator::Maximum,
                ..
            } => program
                .register_types()
                .get(operand.index())
                .is_some_and(|value_type| {
                    !is_real(value_type)
                        || pointwise::domain_admitted(
                            program.arithmetic(),
                            value_type,
                            operation.provenance(),
                        )
                }),
            SolveOperation::Reduce {
                operator: SolveReductionOperator::Product,
                ..
            }
            | SolveOperation::RuntimeTensor { .. } => false,
            SolveOperation::Call {
                owner,
                runtime_arguments,
                runtime_destinations,
                ..
            } => {
                runtime_arguments.is_empty()
                    && runtime_destinations.is_empty()
                    && available.get(owner.index() as usize).is_some_and(|callee| {
                        checks_allowed
                            || callee
                                .outputs
                                .iter()
                                .all(|output| output.assertion_level().is_none())
                    })
            }
            SolveOperation::Native { body, .. } => !matches!(body, NativeBody::Ptx(_)),
            SolveOperation::Conditional {
                if_true,
                else_ifs,
                otherwise,
                ..
            } => crate::conditional_regions(if_true, else_ifs, otherwise).all(|region| {
                program_supports_directional(region.body(), available, checks_allowed)
            }),
            SolveOperation::Fold {
                transition,
                continuation,
                ..
            } => {
                program_supports_directional(transition.body(), available, checks_allowed)
                    && continuation.as_ref().is_none_or(|predicate| {
                        program_supports_directional(predicate.body(), available, checks_allowed)
                    })
            }
            SolveOperation::Unary {
                destination,
                operator,
                ..
            } if pointwise_unary_operator(*operator) => program
                .register_types()
                .get(destination.index())
                .is_some_and(|value_type| {
                    value_type.dimensions().is_empty()
                        || (is_real(value_type)
                            && pointwise::domain_admitted(
                                program.arithmetic(),
                                value_type,
                                operation.provenance(),
                            ))
                }),
            SolveOperation::Constant { .. }
            | SolveOperation::Load { .. }
            | SolveOperation::Store { .. }
            | SolveOperation::Compare { .. }
            | SolveOperation::Convert { .. }
            | SolveOperation::Select { .. }
            | SolveOperation::Scale { .. }
            | SolveOperation::Transpose { .. }
            | SolveOperation::MatrixMultiply { .. }
            | SolveOperation::LinearSolve { .. }
            | SolveOperation::Cross { .. }
            | SolveOperation::Identity { .. }
            | SolveOperation::Diagonal { .. }
            | SolveOperation::Concatenate { .. }
            | SolveOperation::Fill { .. }
            | SolveOperation::ConstructAggregate { .. }
            | SolveOperation::ProjectElement { .. }
            | SolveOperation::ProjectElementDynamic { .. }
            | SolveOperation::ProjectSlice { .. }
            | SolveOperation::ProjectView { .. }
            | SolveOperation::SelectElement { .. }
            | SolveOperation::UpdateElement { .. }
            | SolveOperation::UpdateSlice { .. }
            | SolveOperation::UpdateView { .. }
            | SolveOperation::Unary {
                operator:
                    SolveUnaryOperator::Negate
                    | SolveUnaryOperator::Not
                    | SolveUnaryOperator::Sign
                    | SolveUnaryOperator::Floor
                    | SolveUnaryOperator::Ceiling
                    | SolveUnaryOperator::Truncate
                    | SolveUnaryOperator::Abs
                    | SolveUnaryOperator::Sin
                    | SolveUnaryOperator::Cos
                    | SolveUnaryOperator::Tan
                    | SolveUnaryOperator::Atan
                    | SolveUnaryOperator::Sinh
                    | SolveUnaryOperator::Cosh
                    | SolveUnaryOperator::Tanh
                    | SolveUnaryOperator::Exp
                    | SolveUnaryOperator::Sqrt
                    | SolveUnaryOperator::Asin
                    | SolveUnaryOperator::Acos
                    | SolveUnaryOperator::Log
                    | SolveUnaryOperator::Log10,
                ..
            }
            | SolveOperation::Binary {
                operator:
                    SolveBinaryOperator::Add
                    | SolveBinaryOperator::Subtract
                    | SolveBinaryOperator::Multiply
                    | SolveBinaryOperator::Divide
                    | SolveBinaryOperator::Power
                    | SolveBinaryOperator::Min
                    | SolveBinaryOperator::Max
                    | SolveBinaryOperator::Atan2
                    | SolveBinaryOperator::IntegerQuotient
                    | SolveBinaryOperator::And
                    | SolveBinaryOperator::Or
                    | SolveBinaryOperator::IntegerModulo
                    | SolveBinaryOperator::IntegerRemainder,
                ..
            }
            | SolveOperation::BroadcastBinary {
                operator:
                    SolveBinaryOperator::Add
                    | SolveBinaryOperator::Subtract
                    | SolveBinaryOperator::Multiply
                    | SolveBinaryOperator::Divide
                    | SolveBinaryOperator::Power
                    | SolveBinaryOperator::Min
                    | SolveBinaryOperator::Max
                    | SolveBinaryOperator::Atan2
                    | SolveBinaryOperator::IntegerQuotient
                    | SolveBinaryOperator::And
                    | SolveBinaryOperator::Or
                    | SolveBinaryOperator::IntegerModulo
                    | SolveBinaryOperator::IntegerRemainder,
                ..
            }
            | SolveOperation::Reduce {
                operator: SolveReductionOperator::Sum | SolveReductionOperator::All,
                ..
            } => true,
        })
}

fn derive_program(
    primal: &TypedProgram,
    input_count: usize,
    output_count: usize,
    available: SolvePureCallTableView<'_>,
    context: DirectionalContext<'_>,
    region_provenance: Option<Span>,
) -> Result<TypedProgram, SolveProgramConstructionError> {
    TypedProgram::construct_with_assigned_interface(
        primal.arithmetic(),
        available,
        context.outputs,
        expand_types(primal.assigned_state_inputs()),
        expand_types(primal.assigned_state_outputs()),
        region_provenance,
        |builder| {
            let mut slots = Vec::with_capacity(primal.slots().len());
            for slot in primal.slots() {
                let primal_slot = builder.declare_slot(
                    slot.value_type().clone(),
                    slot.storage(),
                    slot.access(),
                    slot.provenance(),
                )?;
                let tangent = (is_real(slot.value_type())
                    && slot.storage() != SolveStorageClass::Constant)
                    .then(|| {
                        builder.declare_slot(
                            slot.value_type().clone(),
                            slot.storage(),
                            slot.access(),
                            slot.provenance(),
                        )
                    })
                    .transpose()?;
                slots.push(Directional {
                    primal: primal_slot,
                    tangent,
                });
            }
            let expected_interface = expand_types(
                &primal.slots()[..input_count]
                    .iter()
                    .map(|slot| slot.value_type().clone())
                    .collect::<Vec<_>>(),
            )
            .len()
                + expand_types(
                    &primal.slots()[input_count..input_count + output_count]
                        .iter()
                        .map(|slot| slot.value_type().clone())
                        .collect::<Vec<_>>(),
                )
                .len();
            debug_assert_eq!(
                slots
                    .iter()
                    .take(input_count + output_count)
                    .map(|slot| 1 + usize::from(slot.tangent.is_some()))
                    .sum::<usize>(),
                expected_interface,
            );
            let mut directional = DirectionalBuilder {
                primal,
                builder,
                slots,
                registers: vec![None; primal.register_types().len()],
                assigned_states: vec![None; primal.assigned_state_types().len()],
                state_inputs: assigned_state::interface_offsets(primal.assigned_state_inputs()),
                state_outputs: assigned_state::interface_offsets(primal.assigned_state_outputs()),
                available,
                context,
            };
            directional.derive_all()
        },
    )
}

struct DirectionalBuilder<'primal, 'program> {
    primal: &'primal TypedProgram,
    builder: &'primal mut TypedProgramBuilder<'program>,
    slots: Vec<Directional<ProgramSlot<'program>>>,
    registers: Vec<Option<Directional<ProgramRegister<'program>>>>,
    assigned_states: Vec<Option<Directional<ProgramAssignedState<'program>>>>,
    state_inputs: Vec<usize>,
    state_outputs: Vec<usize>,
    available: SolvePureCallTableView<'primal>,
    context: DirectionalContext<'primal>,
}

impl<'primal, 'program> DirectionalBuilder<'primal, 'program> {
    fn derive_all(&mut self) -> Result<(), SolveProgramConstructionError> {
        for operation in self.primal.operations() {
            self.derive(operation.operation(), operation.provenance())?;
        }
        Ok(())
    }

    fn bind(
        &mut self,
        destination: SolveRegisterId,
        value: Directional<ProgramRegister<'program>>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let slot = self
            .registers
            .get_mut(destination.index())
            .ok_or(SolveProgramConstructionError::InvalidRegion { provenance })?;
        if slot.replace(value).is_some() {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        Ok(())
    }

    fn get(
        &self,
        register: SolveRegisterId,
        provenance: Span,
    ) -> Result<Directional<ProgramRegister<'program>>, SolveProgramConstructionError> {
        self.registers
            .get(register.index())
            .copied()
            .flatten()
            .ok_or(SolveProgramConstructionError::InvalidRegion { provenance })
    }

    fn zero(
        &mut self,
        value_type: &SolveValueType,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        DirectionalArithmetic::dense(self.builder).zero(value_type, provenance)
    }

    fn tangent_or_zero(
        &mut self,
        value: Directional<ProgramRegister<'program>>,
        value_type: &SolveValueType,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        DirectionalArithmetic::dense(self.builder).tangent_or_zero(value, value_type, provenance)
    }

    fn bind_nonreal(
        &mut self,
        destination: SolveRegisterId,
        primal: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        self.bind(
            destination,
            Directional {
                primal,
                tangent: None,
            },
            provenance,
        )
    }

    // SPEC_0021: Exception - cohesive exhaustive flow stays contiguous so ordering remains auditable.
    #[allow(clippy::too_many_lines)]
    fn derive(
        &mut self,
        operation: &SolveOperation,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        match operation {
            SolveOperation::AssignedState { operation } => {
                self.derive_assigned_state(operation, provenance)
            }
            SolveOperation::AssignedConditional { program } => {
                self.derive_assigned_conditional(program, provenance)
            }
            SolveOperation::Constant { destination, value } => {
                let primal = self.builder.constant(value.clone(), provenance)?;
                self.bind(
                    *destination,
                    Directional {
                        primal,
                        tangent: None,
                    },
                    provenance,
                )
            }
            SolveOperation::Load { destination, slot } => {
                let source = self.slots[slot.index()];
                let primal = self.builder.load(source.primal, provenance)?;
                let tangent = match source.tangent {
                    Some(tangent) => Some(self.builder.load(tangent, provenance)?),
                    None => None,
                };
                self.bind(*destination, Directional { primal, tangent }, provenance)
            }
            SolveOperation::Store { slot, source } => {
                let destination = self.slots[slot.index()];
                let source = self.get(*source, provenance)?;
                self.builder
                    .store(destination.primal, source.primal, provenance)?;
                if let Some(destination) = destination.tangent {
                    let value_type = self.primal.slots()[slot.index()].value_type().clone();
                    let tangent = self.tangent_or_zero(source, &value_type, provenance)?;
                    self.builder.store(destination, tangent, provenance)?;
                }
                Ok(())
            }
            SolveOperation::Unary {
                destination,
                operator,
                operand,
            } => {
                let operand = self.get(*operand, provenance)?;
                let value_type = self.primal.register_types()[destination.index()].clone();
                let result = self.derive_unary(*operator, operand, &value_type, provenance)?;
                self.bind(*destination, result, provenance)
            }
            SolveOperation::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let lhs = self.get(*lhs, provenance)?;
                let rhs = self.get(*rhs, provenance)?;
                let value_type = self.primal.register_types()[destination.index()].clone();
                let result = self.derive_binary(*operator, lhs, rhs, &value_type, provenance)?;
                self.bind(*destination, result, provenance)
            }
            SolveOperation::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let lhs = self.get(*lhs, provenance)?.primal;
                let rhs = self.get(*rhs, provenance)?.primal;
                let primal = self.builder.compare(*operator, lhs, rhs, provenance)?;
                self.bind_nonreal(*destination, primal, provenance)
            }
            SolveOperation::Convert {
                destination,
                operator,
                operand,
            } => {
                let operand = self.get(*operand, provenance)?;
                let primal = self
                    .builder
                    .convert(*operator, operand.primal, provenance)?;
                let tangent = is_real(&self.primal.register_types()[destination.index()])
                    .then(|| {
                        self.zero(
                            &self.primal.register_types()[destination.index()],
                            provenance,
                        )
                    })
                    .transpose()?;
                self.bind(*destination, Directional { primal, tangent }, provenance)
            }
            SolveOperation::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => {
                let condition = self.get(*condition, provenance)?.primal;
                let if_true = self.get(*if_true, provenance)?;
                let if_false = self.get(*if_false, provenance)?;
                let primal =
                    self.builder
                        .select(condition, if_true.primal, if_false.primal, provenance)?;
                let tangent = if is_real(&self.primal.register_types()[destination.index()]) {
                    let value_type = self.primal.register_types()[destination.index()].clone();
                    let if_true = self.tangent_or_zero(if_true, &value_type, provenance)?;
                    let if_false = self.tangent_or_zero(if_false, &value_type, provenance)?;
                    Some(
                        self.builder
                            .select(condition, if_true, if_false, provenance)?,
                    )
                } else {
                    None
                };
                self.bind(*destination, Directional { primal, tangent }, provenance)
            }
            SolveOperation::Conditional {
                condition,
                captures,
                destinations,
                if_true,
                else_ifs,
                otherwise,
            } => self.derive_conditional(
                *condition,
                captures,
                destinations,
                (if_true, else_ifs, otherwise),
                provenance,
            ),
            SolveOperation::Fold {
                domain,
                initial,
                captures,
                state_captures,
                destinations,
                transition,
                continuation,
            } => self.derive_fold(
                domain,
                initial,
                (captures, state_captures),
                destinations,
                (transition, continuation.as_deref()),
                provenance,
            ),
            SolveOperation::Map {
                domain,
                captures,
                destination,
                body,
            } => self.derive_map(domain, captures, *destination, body, provenance),
            SolveOperation::Scale {
                destination,
                aggregate,
                scalar,
            } => self.derive_scale(*destination, *aggregate, *scalar, provenance),
            SolveOperation::BroadcastBinary {
                destination,
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
            } => self.derive_broadcast(
                *destination,
                *operator,
                *aggregate,
                *scalar,
                *scalar_on_lhs,
                provenance,
            ),
            SolveOperation::Transpose {
                destination,
                operand,
            } => self.derive_linear_tensor_unary(
                *destination,
                *operand,
                provenance,
                |builder, value, provenance| builder.transpose(value, provenance),
            ),
            SolveOperation::MatrixMultiply {
                destination,
                lhs,
                rhs,
            } => self.derive_matrix_multiply(*destination, *lhs, *rhs, provenance),
            SolveOperation::LinearSolve {
                destination,
                matrix,
                rhs,
            } => self.derive_linear_solve(*destination, *matrix, *rhs, provenance),
            SolveOperation::Cross {
                destination,
                lhs,
                rhs,
            } => self.derive_cross(*destination, *lhs, *rhs, provenance),
            SolveOperation::Reduce {
                destination,
                operator,
                operand,
            } => self.derive_reduce(*destination, *operator, *operand, provenance),
            SolveOperation::Identity { destination } => {
                let value_type = self.primal.register_types()[destination.index()].clone();
                let [rows, columns] = value_type.dimensions() else {
                    return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance });
                };
                if rows != columns {
                    return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance });
                }
                let primal = self
                    .builder
                    .identity(value_type.element_type(), *rows, provenance)?;
                let tangent = is_real(&value_type)
                    .then(|| self.zero(&value_type, provenance))
                    .transpose()?;
                self.bind(*destination, Directional { primal, tangent }, provenance)
            }
            SolveOperation::Diagonal {
                destination,
                operand,
            } => self.derive_linear_tensor_unary(
                *destination,
                *operand,
                provenance,
                |builder, value, provenance| builder.diagonal(value, provenance),
            ),
            SolveOperation::Concatenate {
                destination,
                axis,
                operands,
            } => self.derive_concatenate(*destination, *axis, operands, provenance),
            SolveOperation::Fill { destination, value } => {
                let dimensions = self.primal.register_types()[destination.index()]
                    .dimensions()
                    .to_vec();
                let value = self.get(*value, provenance)?;
                let primal = self
                    .builder
                    .fill(value.primal, dimensions.clone(), provenance)?;
                let tangent = match value.tangent {
                    Some(tangent) => Some(self.builder.fill(tangent, dimensions, provenance)?),
                    None => None,
                };
                self.bind(*destination, Directional { primal, tangent }, provenance)
            }
            SolveOperation::ConstructAggregate {
                destination,
                elements,
            } => self.derive_construct(*destination, elements, provenance),
            SolveOperation::ProjectElement {
                destination,
                aggregate,
                indices,
            } => {
                self.derive_project_element(*destination, *aggregate, indices.to_vec(), provenance)
            }
            SolveOperation::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            } => self.derive_project_element_dynamic(*destination, *aggregate, indices, provenance),
            SolveOperation::ProjectSlice {
                destination,
                aggregate,
                origin,
            } => self.derive_project_slice(*destination, *aggregate, origin.to_vec(), provenance),
            SolveOperation::ProjectView {
                destination,
                aggregate,
                axes,
            } => self.derive_project_view(*destination, *aggregate, axes, provenance),
            SolveOperation::SelectElement {
                destination,
                aggregate,
                indices,
                out_of_range,
            } => self.derive_select_element(
                *destination,
                *aggregate,
                indices,
                *out_of_range,
                provenance,
            ),
            SolveOperation::UpdateElement {
                destination,
                aggregate,
                value,
                indices,
            } => self.derive_update_element(*destination, *aggregate, *value, indices, provenance),
            SolveOperation::UpdateSlice {
                destination,
                aggregate,
                value,
                origin,
            } => self.derive_update_slice(
                *destination,
                *aggregate,
                *value,
                origin.to_vec(),
                provenance,
            ),
            SolveOperation::UpdateView {
                destination,
                aggregate,
                value,
                axes,
            } => self.derive_update_view(*destination, *aggregate, *value, axes, provenance),
            SolveOperation::CheckFinite {
                operand,
                check,
                point,
            } => {
                let primal = self.get(*operand, provenance)?.primal;
                match (*check, point) {
                    (
                        SolveFiniteCheck::MappedPrimal {
                            program_base,
                            point_count,
                            operation,
                        },
                        Some(point),
                    ) => {
                        let point = self.get(*point, provenance)?.primal;
                        self.builder.check_finite_mapped(
                            primal,
                            program_base,
                            point_count,
                            operation,
                            point,
                            provenance,
                        )
                    }
                    (check, None) => self.builder.check_finite(primal, check, provenance),
                    (_, Some(_)) => Err(SolveProgramConstructionError::TypeMismatch { provenance }),
                }
            }
            SolveOperation::CheckAssertion {
                predicate_output,
                condition,
                captures,
                destinations,
                message,
                message_outputs: _,
            } => self.derive_assertion(
                (*predicate_output, *condition),
                captures,
                destinations,
                message,
                provenance,
            ),
            SolveOperation::Call {
                owner,
                arguments,
                destinations,
                assertion_forwarding,
                state_arguments,
                state_destinations,
                runtime_arguments,
                runtime_destinations,
            } if runtime_arguments.is_empty() && runtime_destinations.is_empty() => self
                .derive_call(
                    *owner,
                    (arguments, state_arguments),
                    (destinations, state_destinations),
                    assertion_forwarding,
                    provenance,
                ),
            SolveOperation::Native {
                body,
                operands,
                destinations,
            } => self.derive_native(*body, operands, destinations, provenance),
            SolveOperation::RuntimeTensor { .. } | SolveOperation::Call { .. } => {
                Err(SolveProgramConstructionError::UnavailableDirectionalCall { provenance })
            }
        }
    }

    fn derive_assertion(
        &mut self,
        (predicate_output, condition): (usize, SolveRegisterId),
        captures: &[SolveRegisterId],
        destinations: &[SolveRegisterId],
        message: &SolveAssertionMessage,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let output = *self
            .context
            .locations
            .get(predicate_output)
            .ok_or(SolveProgramConstructionError::InvalidCallOutput { provenance })?;
        let assertion = self.builder.assertion_output(output, provenance)?;
        let condition = self.get(condition, provenance)?.primal;
        let captures = self.expanded_registers(captures, provenance)?;
        // Keep the message as a checked region at its original failed-only
        // source point; its Real captures use the established primal/tangent ABI.
        let message = match message {
            SolveAssertionMessage::NoCaptures => SolveAssertionMessage::NoCaptures,
            SolveAssertionMessage::Captures { program } => SolveAssertionMessage::Captures {
                program: Box::new(derive_region(program, self.available, self.context)?),
            },
        };
        let values = self
            .builder
            .check_assertion_from_region(assertion, condition, &captures, message, provenance)?;
        self.bind_expanded(destinations, &values, provenance)
    }

    fn expanded_registers(
        &mut self,
        registers: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        let mut expanded = Vec::new();
        for register in registers {
            let value = self.get(*register, provenance)?;
            expanded.push(value.primal);
            let value_type = &self.primal.register_types()[register.index()];
            // Known zero tangents still occupy the established Real-pair ABI.
            if is_real(value_type) {
                expanded.push(self.tangent_or_zero(value, value_type, provenance)?);
            }
        }
        Ok(expanded)
    }

    fn bind_expanded(
        &mut self,
        destinations: &[SolveRegisterId],
        values: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let mut value = 0usize;
        for destination in destinations {
            let tangent = is_real(&self.primal.register_types()[destination.index()]);
            let primal = *values
                .get(value)
                .ok_or(SolveProgramConstructionError::InvalidRegion { provenance })?;
            value += 1;
            let tangent = tangent.then(|| values.get(value).copied()).flatten();
            if tangent.is_some() {
                value += 1;
            }
            self.bind(*destination, Directional { primal, tangent }, provenance)?;
        }
        if value != values.len() {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        Ok(())
    }

    fn derive_conditional(
        &mut self,
        condition: SolveRegisterId,
        captures: &[SolveRegisterId],
        destinations: &[SolveRegisterId],
        (if_true, else_ifs, otherwise): (
            &SolveProgramRegion,
            &[super::SolveConditionalArm],
            &SolveProgramRegion,
        ),
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let condition = self.get(condition, provenance)?.primal;
        // Each primal capture position opens its expanded positions: the
        // primal, then its tangent when it is Real.
        let mut expanded_at = Vec::with_capacity(captures.len());
        let mut next = 0usize;
        for capture in captures {
            let real = is_real(&self.primal.register_types()[capture.index()]);
            expanded_at.push((next, real));
            next += 1 + usize::from(real);
        }
        let captures = self.expanded_registers(captures, provenance)?;
        let if_true = derive_region(if_true, self.available, self.context)?;
        // A guard's Boolean has no tangent, so a derived guard returns it
        // followed by each rebound value's primal and, when Real, tangent:
        // the rebinding carried through both positions of the expanded tuple.
        let else_ifs = else_ifs
            .iter()
            .map(|arm| {
                let rebinds = arm
                    .rebinds
                    .iter()
                    .map(|&position| {
                        expanded_at
                            .get(position)
                            .copied()
                            .ok_or(SolveProgramConstructionError::InvalidRegion { provenance })
                    })
                    .collect::<Result<Vec<_>, _>>()?
                    .into_iter()
                    .flat_map(|(at, real)| std::iter::once(at).chain(real.then_some(at + 1)))
                    .collect();
                Ok(super::SolveConditionalArm {
                    guard: derive_region(&arm.guard, self.available, self.context)?,
                    rebinds,
                    body: derive_region(&arm.body, self.available, self.context)?,
                })
            })
            .collect::<Result<Vec<_>, SolveProgramConstructionError>>()?;
        let otherwise = derive_region(otherwise, self.available, self.context)?;
        let values = self.builder.conditional_from_regions(
            condition, &captures, if_true, else_ifs, otherwise, provenance,
        )?;
        self.bind_expanded(destinations, &values, provenance)
    }

    fn derive_fold(
        &mut self,
        domain: &StructuredIndexDomain,
        initial: &[SolveRegisterId],
        (captures, state_captures): (&[SolveRegisterId], &[SolveAssignedStateId]),
        destinations: &[SolveRegisterId],
        (transition, continuation): (&SolveProgramRegion, Option<&SolveProgramRegion>),
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let initial = self.expanded_registers(initial, provenance)?;
        let captures = self.expanded_registers(captures, provenance)?;
        let states = self.expanded_states(state_captures, provenance)?;
        let transition = derive_region(transition, self.available, self.context)?;
        // The predicate decides control flow only; over the expanded tuple it
        // reads the primal values and stops primal and tangent together.
        let continuation = continuation
            .map(|predicate| derive_region(predicate, self.available, self.context))
            .transpose()?;
        let values = self.builder.fold_from_region(
            domain.clone(),
            &initial,
            (&captures, &states),
            transition,
            continuation,
            provenance,
        )?;
        self.bind_expanded(destinations, &values, provenance)
    }

    fn derive_scale(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        scalar: SolveRegisterId,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let aggregate = self.get(aggregate, provenance)?;
        let scalar = self.get(scalar, provenance)?;
        let primal = self
            .builder
            .scale(aggregate.primal, scalar.primal, provenance)?;
        let value_type = self.primal.register_types()[destination.index()].clone();
        if !is_real(&value_type) {
            return self.bind_nonreal(destination, primal, provenance);
        }
        let aggregate_tangent = self.tangent_or_zero(aggregate, &value_type, provenance)?;
        let scalar_type = SolveValueType::scalar(value_type.element_type());
        let scalar_tangent = self.tangent_or_zero(scalar, &scalar_type, provenance)?;
        if self.context.paired {
            let tangent = self.pointwise_broadcast(
                SolveBinaryOperator::Multiply,
                aggregate,
                scalar,
                true,
                (primal, &value_type),
                provenance,
            )?;
            return self.bind(destination, Directional { primal, tangent }, provenance);
        }
        let first = self
            .builder
            .scale(aggregate_tangent, scalar.primal, provenance)?;
        let second = self
            .builder
            .scale(aggregate.primal, scalar_tangent, provenance)?;
        let tangent = self
            .builder
            .binary(SolveBinaryOperator::Add, first, second, provenance)?;
        self.bind(
            destination,
            Directional {
                primal,
                tangent: Some(tangent),
            },
            provenance,
        )
    }

    fn derive_broadcast(
        &mut self,
        destination: SolveRegisterId,
        operator: SolveBinaryOperator,
        aggregate: SolveRegisterId,
        scalar: SolveRegisterId,
        scalar_on_lhs: bool,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let aggregate = self.get(aggregate, provenance)?;
        let scalar = self.get(scalar, provenance)?;
        let primal = self.builder.broadcast_binary(
            operator,
            aggregate.primal,
            scalar.primal,
            scalar_on_lhs,
            provenance,
        )?;
        let value_type = self.primal.register_types()[destination.index()].clone();
        // SOLVE-C56: checked discrete/control payloads retain their primal only.
        // The canonical broadcast constructor has already checked operator/type equality.
        if !is_real(&value_type) {
            return self.bind_nonreal(destination, primal, provenance);
        }
        if pointwise_broadcast_operator(operator)
            || (self.context.paired && operator == SolveBinaryOperator::Multiply)
        {
            let tangent = self.pointwise_broadcast(
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
                (primal, &value_type),
                provenance,
            )?;
            return self.bind(destination, Directional { primal, tangent }, provenance);
        }
        let aggregate_tangent = self.tangent_or_zero(aggregate, &value_type, provenance)?;
        let scalar_type = SolveValueType::scalar(value_type.element_type());
        let scalar_tangent = self.tangent_or_zero(scalar, &scalar_type, provenance)?;
        let tangent = match operator {
            SolveBinaryOperator::Add | SolveBinaryOperator::Subtract => {
                self.builder.broadcast_binary(
                    operator,
                    aggregate_tangent,
                    scalar_tangent,
                    scalar_on_lhs,
                    provenance,
                )?
            }
            SolveBinaryOperator::Multiply => {
                let first = self
                    .builder
                    .scale(aggregate_tangent, scalar.primal, provenance)?;
                let second = self
                    .builder
                    .scale(aggregate.primal, scalar_tangent, provenance)?;
                self.builder
                    .binary(SolveBinaryOperator::Add, first, second, provenance)?
            }
            // `a / s`: the scalar quotient rule of `derive_quotient` per
            // element, `da / s - (a / s²) ds`.
            SolveBinaryOperator::Divide if !scalar_on_lhs => {
                let first = self.builder.broadcast_binary(
                    SolveBinaryOperator::Divide,
                    aggregate_tangent,
                    scalar.primal,
                    false,
                    provenance,
                )?;
                let square = self.builder.binary(
                    SolveBinaryOperator::Multiply,
                    scalar.primal,
                    scalar.primal,
                    provenance,
                )?;
                let partial = self.builder.broadcast_binary(
                    SolveBinaryOperator::Divide,
                    aggregate.primal,
                    square,
                    false,
                    provenance,
                )?;
                let second = self.builder.scale(partial, scalar_tangent, provenance)?;
                self.builder
                    .binary(SolveBinaryOperator::Subtract, first, second, provenance)?
            }
            _ => {
                return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance });
            }
        };
        self.bind(
            destination,
            Directional {
                primal,
                tangent: Some(tangent),
            },
            provenance,
        )
    }

    fn derive_linear_tensor_unary(
        &mut self,
        destination: SolveRegisterId,
        operand: SolveRegisterId,
        provenance: Span,
        operation: impl Fn(
            &mut TypedProgramBuilder<'program>,
            ProgramRegister<'program>,
            Span,
        ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError>,
    ) -> Result<(), SolveProgramConstructionError> {
        let operand = self.get(operand, provenance)?;
        let primal = operation(self.builder, operand.primal, provenance)?;
        let tangent = operand
            .tangent
            .map(|tangent| operation(self.builder, tangent, provenance))
            .transpose()?;
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn derive_matrix_multiply(
        &mut self,
        destination: SolveRegisterId,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let lhs_type = self.primal.register_types()[lhs.index()].clone();
        let rhs_type = self.primal.register_types()[rhs.index()].clone();
        let lhs = self.get(lhs, provenance)?;
        let rhs = self.get(rhs, provenance)?;
        let primal = self
            .builder
            .matrix_multiply(lhs.primal, rhs.primal, provenance)?;
        if !is_real(&lhs_type) {
            return self.bind_nonreal(destination, primal, provenance);
        }
        let lhs_tangent = self.tangent_or_zero(lhs, &lhs_type, provenance)?;
        let rhs_tangent = self.tangent_or_zero(rhs, &rhs_type, provenance)?;
        if self.context.paired {
            let result = &self.primal.register_types()[destination.index()];
            let tangent = paired::contraction(
                self.builder,
                [lhs.primal, lhs_tangent, rhs.primal, rhs_tangent],
                [&lhs_type, &rhs_type, result],
                provenance,
            )?;
            return self.bind(
                destination,
                Directional {
                    primal,
                    tangent: Some(tangent),
                },
                provenance,
            );
        }
        let first = self
            .builder
            .matrix_multiply(lhs_tangent, rhs.primal, provenance)?;
        let second = self
            .builder
            .matrix_multiply(lhs.primal, rhs_tangent, provenance)?;
        let tangent = self
            .builder
            .binary(SolveBinaryOperator::Add, first, second, provenance)?;
        self.bind(
            destination,
            Directional {
                primal,
                tangent: Some(tangent),
            },
            provenance,
        )
    }

    fn derive_cross(
        &mut self,
        destination: SolveRegisterId,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let lhs = self.get(lhs, provenance)?;
        let rhs = self.get(rhs, provenance)?;
        let primal = self.builder.cross(lhs.primal, rhs.primal, provenance)?;
        let value_type = self.primal.register_types()[destination.index()].clone();
        if !is_real(&value_type) {
            return self.bind_nonreal(destination, primal, provenance);
        }
        let lhs_tangent = self.tangent_or_zero(lhs, &value_type, provenance)?;
        let rhs_tangent = self.tangent_or_zero(rhs, &value_type, provenance)?;
        let first = self.builder.cross(lhs_tangent, rhs.primal, provenance)?;
        let second = self.builder.cross(lhs.primal, rhs_tangent, provenance)?;
        let tangent = self
            .builder
            .binary(SolveBinaryOperator::Add, first, second, provenance)?;
        self.bind(
            destination,
            Directional {
                primal,
                tangent: Some(tangent),
            },
            provenance,
        )
    }

    fn derive_reduce(
        &mut self,
        destination: SolveRegisterId,
        operator: SolveReductionOperator,
        operand: SolveRegisterId,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let operand_type = self.primal.register_types()[operand.index()].clone();
        let operand = self.get(operand, provenance)?;
        let primal = self.builder.reduce(operator, operand.primal, provenance)?;
        let tangent = match operator {
            SolveReductionOperator::Sum => operand
                .tangent
                .map(|tangent| self.builder.reduce(operator, tangent, provenance))
                .transpose()?,
            SolveReductionOperator::All => None,
            SolveReductionOperator::Minimum => self.reduce_extremum_tangent(
                SolveBinaryOperator::Min,
                operand,
                &operand_type,
                provenance,
            )?,
            SolveReductionOperator::Maximum => self.reduce_extremum_tangent(
                SolveBinaryOperator::Max,
                operand,
                &operand_type,
                provenance,
            )?,
            _ => {
                return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance });
            }
        };
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn derive_concatenate(
        &mut self,
        destination: SolveRegisterId,
        axis: u32,
        operands: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let source_ids = operands;
        let operands = source_ids
            .iter()
            .map(|operand| self.get(*operand, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let primal_values = operands
            .iter()
            .map(|operand| operand.primal)
            .collect::<Vec<_>>();
        let primal = self.builder.concatenate(axis, &primal_values, provenance)?;
        let tangent = if is_real(&self.primal.register_types()[destination.index()]) {
            let mut tangents = Vec::with_capacity(operands.len());
            for (operand, source) in operands.into_iter().zip(source_ids.iter()) {
                let value_type = self.primal.register_types()[source.index()].clone();
                tangents.push(self.tangent_or_zero(operand, &value_type, provenance)?);
            }
            Some(self.builder.concatenate(axis, &tangents, provenance)?)
        } else {
            None
        };
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn derive_construct(
        &mut self,
        destination: SolveRegisterId,
        elements: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let elements = elements
            .iter()
            .map(|element| self.get(*element, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let primals = elements
            .iter()
            .map(|element| element.primal)
            .collect::<Vec<_>>();
        let dimensions = self.primal.register_types()[destination.index()]
            .dimensions()
            .to_vec();
        let primal = self
            .builder
            .construct_aggregate(&primals, dimensions.clone(), provenance)?;
        let tangent = if is_real(&self.primal.register_types()[destination.index()]) {
            let scalar_type = SolveValueType::scalar(
                self.primal.register_types()[destination.index()].element_type(),
            );
            let mut tangents = Vec::with_capacity(elements.len());
            for element in elements {
                tangents.push(self.tangent_or_zero(element, &scalar_type, provenance)?);
            }
            Some(
                self.builder
                    .construct_aggregate(&tangents, dimensions, provenance)?,
            )
        } else {
            None
        };
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn derive_project_element(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        indices: Vec<u32>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let aggregate = self.get(aggregate, provenance)?;
        let primal = self
            .builder
            .project_element(aggregate.primal, indices.clone(), provenance)?;
        let tangent = aggregate
            .tangent
            .map(|tangent| self.builder.project_element(tangent, indices, provenance))
            .transpose()?;
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn index_registers(
        &self,
        indices: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        indices
            .iter()
            .map(|index| self.get(*index, provenance).map(|value| value.primal))
            .collect()
    }

    fn derive_project_element_dynamic(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        indices: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let aggregate = self.get(aggregate, provenance)?;
        let indices = self.index_registers(indices, provenance)?;
        let primal =
            self.builder
                .project_element_dynamic(aggregate.primal, &indices, provenance)?;
        let tangent = aggregate
            .tangent
            .map(|tangent| {
                self.builder
                    .project_element_dynamic(tangent, &indices, provenance)
            })
            .transpose()?;
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn derive_project_slice(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        origin: Vec<u32>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let aggregate = self.get(aggregate, provenance)?;
        let dimensions = self.primal.register_types()[destination.index()]
            .dimensions()
            .to_vec();
        let primal = self.builder.project_slice(
            aggregate.primal,
            origin.clone(),
            dimensions.clone(),
            provenance,
        )?;
        let tangent = aggregate
            .tangent
            .map(|tangent| {
                self.builder
                    .project_slice(tangent, origin, dimensions, provenance)
            })
            .transpose()?;
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn view_axes(
        &self,
        axes: &[SolveTensorViewAxis],
        provenance: Span,
    ) -> Result<Vec<ProgramTensorViewAxis<'program>>, SolveProgramConstructionError> {
        axes.iter()
            .map(|axis| match *axis {
                SolveTensorViewAxis::Index(index) => self
                    .get(index, provenance)
                    .map(|index| ProgramTensorViewAxis::Index(index.primal)),
                SolveTensorViewAxis::Span { origin, extent } => {
                    Ok(ProgramTensorViewAxis::Span { origin, extent })
                }
                SolveTensorViewAxis::Window { start, extent } => {
                    self.get(start, provenance)
                        .map(|start| ProgramTensorViewAxis::Window {
                            start: start.primal,
                            extent,
                        })
                }
            })
            .collect()
    }

    fn derive_project_view(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        axes: &[SolveTensorViewAxis],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let aggregate = self.get(aggregate, provenance)?;
        let axes = self.view_axes(axes, provenance)?;
        let primal = self
            .builder
            .project_view(aggregate.primal, &axes, provenance)?;
        let tangent = aggregate
            .tangent
            .map(|tangent| self.builder.project_view(tangent, &axes, provenance))
            .transpose()?;
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn derive_select_element(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        indices: &[SolveRegisterId],
        out_of_range: SolveRegisterId,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let aggregate = self.get(aggregate, provenance)?;
        let fallback = self.get(out_of_range, provenance)?;
        let indices = self.index_registers(indices, provenance)?;
        let primal =
            self.builder
                .select_element(aggregate.primal, &indices, fallback.primal, provenance)?;
        let tangent = if let Some(aggregate_tangent) = aggregate.tangent {
            let value_type = self.primal.register_types()[destination.index()].clone();
            let fallback = self.tangent_or_zero(fallback, &value_type, provenance)?;
            Some(
                self.builder
                    .select_element(aggregate_tangent, &indices, fallback, provenance)?,
            )
        } else {
            None
        };
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn derive_update_element(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        indices: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let aggregate = self.get(aggregate, provenance)?;
        let value = self.get(value, provenance)?;
        let indices = self.index_registers(indices, provenance)?;
        let primal =
            self.builder
                .update_element(aggregate.primal, value.primal, &indices, provenance)?;
        let tangent = if is_real(&self.primal.register_types()[destination.index()]) {
            let aggregate_type = self.primal.register_types()[destination.index()].clone();
            let value_type = SolveValueType::scalar(aggregate_type.element_type());
            let aggregate = self.tangent_or_zero(aggregate, &aggregate_type, provenance)?;
            let value = self.tangent_or_zero(value, &value_type, provenance)?;
            Some(
                self.builder
                    .update_element(aggregate, value, &indices, provenance)?,
            )
        } else {
            None
        };
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn derive_update_slice(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        origin: Vec<u32>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let value_type = self.primal.register_types()[value.index()].clone();
        let aggregate = self.get(aggregate, provenance)?;
        let value = self.get(value, provenance)?;
        let primal = self.builder.update_slice(
            aggregate.primal,
            value.primal,
            origin.clone(),
            provenance,
        )?;
        let tangent = if is_real(&self.primal.register_types()[destination.index()]) {
            let aggregate_type = self.primal.register_types()[destination.index()].clone();
            let aggregate = self.tangent_or_zero(aggregate, &aggregate_type, provenance)?;
            let value = self.tangent_or_zero(value, &value_type, provenance)?;
            Some(
                self.builder
                    .update_slice(aggregate, value, origin, provenance)?,
            )
        } else {
            None
        };
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    fn derive_update_view(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        axes: &[SolveTensorViewAxis],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let value_type = self.primal.register_types()[value.index()].clone();
        let aggregate = self.get(aggregate, provenance)?;
        let value = self.get(value, provenance)?;
        let axes = self.view_axes(axes, provenance)?;
        let primal = self
            .builder
            .update_view(aggregate.primal, value.primal, &axes, provenance)?;
        let tangent = if is_real(&self.primal.register_types()[destination.index()]) {
            let aggregate_type = self.primal.register_types()[destination.index()].clone();
            let aggregate = self.tangent_or_zero(aggregate, &aggregate_type, provenance)?;
            let value = self.tangent_or_zero(value, &value_type, provenance)?;
            Some(
                self.builder
                    .update_view(aggregate, value, &axes, provenance)?,
            )
        } else {
            None
        };
        self.bind(destination, Directional { primal, tangent }, provenance)
    }

    /// The directional call hands the callee's directional owner each value
    /// and each assigned state followed by its tangent (#686: a state's
    /// tangent has the same presence and carries the payload's tangent), and
    /// binds what it returns in the same expanded order.
    fn derive_call(
        &mut self,
        owner: SolvePureCallOwnerId,
        (arguments, state_arguments): (&[SolveRegisterId], &[SolveAssignedStateId]),
        (destinations, state_destinations): (&[SolveRegisterId], &[SolveAssignedStateId]),
        forwarding: &[SolveAssertionForwarding],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        if self.available.get(owner.index() as usize).is_none() {
            return Err(SolveProgramConstructionError::UnknownCallOwner { provenance });
        }
        let arguments = self.expanded_registers(arguments, provenance)?;
        let state_arguments = self.expanded_states(state_arguments, provenance)?;
        let call = self.builder.emit_call_with_arguments(
            owner,
            &arguments,
            (&state_arguments, &[]),
            provenance,
        )?;
        self.bind_expanded_states(state_destinations, call.states(), provenance)?;
        let child = self
            .available
            .as_primal()
            .get(owner.index() as usize)
            .ok_or(SolveProgramConstructionError::UnknownCallOwner { provenance })?;
        let child_locations: Vec<_> = directional_output_locations(child.outputs).collect();
        for association in forwarding {
            let child_predicate = *child_locations
                .get(association.child_predicate())
                .ok_or(SolveProgramConstructionError::InvalidCallOutput { provenance })?;
            let parent_predicate = *self
                .context
                .locations
                .get(association.parent_predicate())
                .ok_or(SolveProgramConstructionError::InvalidCallOutput { provenance })?;
            let parent = self
                .builder
                .assertion_output(parent_predicate, provenance)?;
            self.builder
                .forward_assertion(&call, child_predicate, parent, provenance)?;
        }
        self.bind_expanded(destinations, call.registers(), provenance)
    }

    /// Derive a tangent only for catalog rows that define a sensitivity.
    fn derive_native(
        &mut self,
        body: NativeBody,
        operands: &[SolveRegisterId],
        destinations: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        if body == NativeBody::FusedMultiplyAdd {
            return self.derive_fused_multiply_add(body, operands, destinations, provenance);
        }
        if matches!(body, NativeBody::Ptx(_)) {
            return Err(SolveProgramConstructionError::UnavailableDirectionalCall { provenance });
        }
        let operands = operands
            .iter()
            .map(|operand| self.get(*operand, provenance).map(|value| value.primal))
            .collect::<Result<Vec<_>, _>>()?;
        let values = self.builder.native(body, &operands, provenance)?;
        for (destination, primal) in destinations.iter().zip(values) {
            let value_type = self.primal.register_types()[destination.index()].clone();
            let tangent = is_real(&value_type)
                .then(|| self.zero(&value_type, provenance))
                .transpose()?;
            self.bind(*destination, Directional { primal, tangent }, provenance)?;
        }
        Ok(())
    }

    fn derive_fused_multiply_add(
        &mut self,
        body: NativeBody,
        operands: &[SolveRegisterId],
        destinations: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        use SolveBinaryOperator::{Add, Multiply};

        let ([a, b, c], [destination]) = (operands, destinations) else {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        };
        let [a, b, c] = [
            self.get(*a, provenance)?,
            self.get(*b, provenance)?,
            self.get(*c, provenance)?,
        ];
        let [Some(da), Some(db), Some(dc)] = [a.tangent, b.tangent, c.tangent] else {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        };
        let primal = self
            .builder
            .native(body, &[a.primal, b.primal, c.primal], provenance)?[0];
        let df_a = self.builder.binary(Multiply, da, b.primal, provenance)?;
        let df_b = self.builder.binary(Multiply, a.primal, db, provenance)?;
        let product = self.builder.binary(Add, df_a, df_b, provenance)?;
        let tangent = self.builder.binary(Add, product, dc, provenance)?;
        self.bind(
            *destination,
            Directional {
                primal,
                tangent: Some(tangent),
            },
            provenance,
        )
    }
}

fn derive_region(
    primal: &SolveProgramRegion,
    available: SolvePureCallTableView<'_>,
    context: DirectionalContext<'_>,
) -> Result<SolveProgramRegion, SolveProgramConstructionError> {
    let inputs = expand_types(primal.inputs());
    let outputs = expand_types(primal.outputs());
    let body = derive_program(
        primal.body(),
        primal.inputs().len(),
        primal.outputs().len(),
        available,
        context,
        Some(primal.provenance()),
    )?;
    construct_region(inputs, outputs, body, primal.provenance())
}
