//! Checked reverse (adjoint) transformation for typed programs.
//!
//! The reverse owner of a pure call computes the primal outputs and, for
//! output cotangents `λ`, the input cotangents `Jᵀλ` in one evaluation:
//! A. Griewank and A. Walther, "Evaluating Derivatives", 2nd ed., SIAM 2008,
//! chapter 4 (the reverse sweep) and section 3.4 (the linear-solve adjoint).
//!
//! # Interface
//!
//! - **Inputs:** the primal inputs, then one cotangent for each output that
//!   carries a tangent, in output order.
//! - **Outputs:** the primal outputs, then one cotangent for each Real
//!   input, in input order.
//!
//! # Construction
//!
//! - **Forward sweep:** the body replays the primal operations.
//! - **Backward sweep:** the operations are visited in reverse. Each register
//!   and each slot accumulates its adjoint. A `Store` passes its slot's
//!   adjoint to the stored register and clears it, because the store
//!   overwrites the slot; a `Load` adds the loaded register's adjoint to its
//!   slot.
//!
//! # Rules
//!
//! - **Pointwise arithmetic is the directional relation, transposed.** The
//!   Jacobian of a pointwise operation is diagonal, so it is its own
//!   transpose. The adjoint contribution to one operand is the directional
//!   tangent (`tangent_of_unary_source`, `tangent_of_binary_source`: scalar,
//!   or lifted over an aggregate) with the cotangent as that operand's
//!   tangent and none on the other. An owner is admitted only where the
//!   directional owner is (`program_supports_directional`). Every kink rule (`rumoca_eval_solve::reverse`) therefore
//!   holds here by construction, with no second statement of a partial.
//! - **Tensor algebra** (`Scale`, `Transpose`, `MatrixMultiply`, `Fill`,
//!   `Reduce(Sum)`, static `ProjectElement`) uses its linear adjoint.
//! - **`Reduce(Minimum/Maximum)`** scatters the seed to the same ordered
//!   coordinate used to gather the directional derivative.
//! - **`LinearSolve`** (`x = A⁻¹b`): `μ = A⁻ᵀλ`, then `λ_b += μ` and
//!   `λ_A −= μ xᵀ`.
//! - **`ProjectElementDynamic`** adds `λ` to one element of the aggregate's
//!   adjoint, at the same run-time coordinates.
//! - **`Map`**: the iterations are independent, so nothing is taped. One fold
//!   over the map's domain recomputes each iteration from the captures,
//!   seeds its result with that iteration's `λ`, and pulls its body back,
//!   carrying the captures' adjoints (`pull_back_map`).
//!
//! A seeded slot that the body never stores is handed to the register its
//! first load defines, so element contributions update the seed in place: a
//! map that gathers one element of a capture per iteration costs O(1) per
//! iteration in that capture's adjoint.
//!
//! - **`Select`, broadcasts, `Cross`, aggregate construction, slices, views and
//!   element updates** use their linear adjoints (`tensor`), with a guard for
//!   the zero an untaken `Select` operand receives.
//! - **`Call`**: the callee's body is inlined as a nested sweep (`inlined`).
//! - **`Fold`**: each pass is recomputed with no value for the carry, so
//!   nothing is taped (`folded`). A pullback that needs a value its sweep
//!   does not have refuses, and the owner has no reverse form.
//!
//! - **`Conditional`** with two arms: the taken arm pulls back, recomputed
//!   inside a second conditional on the same condition (`branched`).
//!
//! Anything else — `elseif` chains, folds over several binders, assertions,
//! assigned states, run-time tensors, the non-sum reductions — is not
//! admitted, and the owner has no reverse form. Its callers keep the
//! directional column sweep.

use super::super::collected_fold::{iteration_axes, ordinal_domain, source_binders};
use super::pointwise::{tangent_of_binary_source, tangent_of_unary_source};
use super::*;
use crate::typed_program::SolvePureCallOwner;
use rumoca_core::StructuredIndexBinder;
use std::cell::Cell;
use std::collections::HashMap;
use std::sync::Arc;

mod branched;
mod columns;
mod folded;
mod forwarded;
mod inlined;
mod linear;
mod tensor;

use inlined::{CallFrame, MAX_INLINED_CALL_DEPTH, ReplaySlots};

/// One owner's checked reverse form.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SolvePureCallReverseOwner {
    inputs: Arc<[SolveValueType]>,
    outputs: Arc<[SolvePureCallOutput]>,
    body: Arc<TypedProgram>,
}

impl SolvePureCallReverseOwner {
    /// Primal inputs, then the cotangents of the outputs that carry tangents.
    pub fn inputs(&self) -> &[SolveValueType] {
        &self.inputs
    }

    /// Primal outputs, then the cotangents of the Real inputs.
    pub fn outputs(&self) -> &[SolvePureCallOutput] {
        &self.outputs
    }

    pub fn body(&self) -> &TypedProgram {
        &self.body
    }
}

fn pullback_interface(
    inputs: &[SolveValueType],
    outputs: &[SolvePureCallOutput],
) -> (Vec<SolveValueType>, Vec<SolvePureCallOutput>) {
    let reverse_inputs: Vec<_> = inputs
        .iter()
        .cloned()
        .chain(
            outputs
                .iter()
                .filter(|output| output.carries_tangent())
                .map(|output| output.value_type().clone()),
        )
        .collect();
    let reverse_outputs: Vec<_> = outputs
        .iter()
        .cloned()
        .chain(
            inputs
                .iter()
                .filter(|value_type| is_real(value_type))
                .map(|value_type| SolvePureCallOutput::result(value_type.clone())),
        )
        .collect();
    (reverse_inputs, reverse_outputs)
}

impl TypedProgram {
    pub(in crate::typed_program) fn derive_reverse_owner(
        &self,
        inputs: &[SolveValueType],
        outputs: &[SolvePureCallOutput],
        available: SolvePureCallTableView<'_>,
        callees: &[SolvePureCallOwner],
        provenance: Span,
    ) -> Result<Option<SolvePureCallReverseOwner>, SolveProgramConstructionError> {
        if !reverse_admitted(self, outputs, callees)
            || !program_supports_directional(self, available, true)
        {
            return Ok(None);
        }
        let (reverse_inputs, reverse_outputs) = pullback_interface(inputs, outputs);
        let refusal = Cell::new(None);
        let scope = Scope {
            callees,
            refusal: &refusal,
        };
        let body = TypedProgram::construct_with_assigned_interface(
            self.arithmetic(),
            available,
            &reverse_outputs,
            Vec::new(),
            Vec::new(),
            None,
            |builder| derive_owner_body(self, builder, scope, inputs.len(), outputs, provenance),
        );
        // A pullback that needed a value its sweep cannot have (a fold's
        // carry) leaves the owner without a reverse form; its callers keep
        // the directional column sweep.
        if refusal.get().is_some() {
            return Ok(None);
        }
        let body = body?;
        if body.slots().len() < reverse_inputs.len() + reverse_outputs.len() {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        }
        Ok(Some(SolvePureCallReverseOwner {
            inputs: reverse_inputs.into(),
            outputs: reverse_outputs.into(),
            body: Arc::new(body),
        }))
    }
}

/// Whether every operation of `program` has a reverse rule here, and its
/// interface is plain values.
fn reverse_admitted(
    program: &TypedProgram,
    outputs: &[SolvePureCallOutput],
    callees: &[SolvePureCallOwner],
) -> bool {
    outputs
        .iter()
        .all(|output| output.assertion_level().is_none())
        && body_admitted(program, callees, 0)
}

fn call_admitted(operation: &SolveOperation, callees: &[SolvePureCallOwner], depth: usize) -> bool {
    let SolveOperation::Call {
        assertion_forwarding,
        owner,
        destinations,
        state_arguments,
        state_destinations,
        runtime_arguments,
        runtime_destinations,
        ..
    } = operation
    else {
        return false;
    };
    depth < MAX_INLINED_CALL_DEPTH
        && assertion_forwarding.is_empty()
        && state_arguments.is_empty()
        && state_destinations.is_empty()
        && runtime_arguments.is_empty()
        && runtime_destinations.is_empty()
        && !destinations.is_empty()
        && callees.get(owner.index() as usize).is_some_and(|callee| {
            callee.id() == *owner
                && callee.outputs().len() == destinations.len()
                && callee
                    .outputs()
                    .iter()
                    .all(|output| output.assertion_level().is_none())
                && body_admitted(callee.body(), callees, depth + 1)
        })
}

/// Whether `program` reads and writes plain values only, and every operation
/// has a reverse rule here (a map's body recursively).
fn body_admitted(program: &TypedProgram, callees: &[SolvePureCallOwner], depth: usize) -> bool {
    let types = program.register_types();
    let real = |register: &SolveRegisterId| types.get(register.index()).is_some_and(is_real);
    program.assigned_state_inputs().is_empty()
        && program.assigned_state_outputs().is_empty()
        && program.runtime_tensor_inputs().is_empty()
        && program.runtime_tensor_results().is_empty()
        && program
            .operations()
            .iter()
            .all(|operation| match operation.operation() {
                SolveOperation::Constant { .. }
                | SolveOperation::Load { .. }
                | SolveOperation::Store { .. }
                | SolveOperation::Unary { .. }
                | SolveOperation::Binary { .. }
                | SolveOperation::Compare { .. }
                | SolveOperation::Scale { .. }
                | SolveOperation::Transpose { .. }
                | SolveOperation::MatrixMultiply { .. }
                | SolveOperation::Fill { .. }
                | SolveOperation::ProjectElementDynamic { .. }
                | SolveOperation::Select { .. }
                | SolveOperation::BroadcastBinary { .. }
                | SolveOperation::Cross { .. }
                | SolveOperation::Concatenate { .. }
                | SolveOperation::ConstructAggregate { .. }
                | SolveOperation::ProjectView { .. }
                | SolveOperation::UpdateElement { .. }
                | SolveOperation::UpdateView { .. }
                | SolveOperation::Convert { .. }
                | SolveOperation::ProjectSlice { .. }
                | SolveOperation::UpdateSlice { .. }
                | SolveOperation::Native {
                    body: NativeBody::FusedMultiplyAdd,
                    ..
                }
                | SolveOperation::LinearSolve { .. } => true,
                SolveOperation::Map { body, .. } => {
                    body.outputs().len() == 1
                        && body.body().slots().len() > body.inputs().len()
                        && body_admitted(body.body(), callees, depth)
                }
                call @ SolveOperation::Call { .. } => call_admitted(call, callees, depth),
                // Two arms: the backward sweep branches on the same condition.
                SolveOperation::Conditional {
                    if_true,
                    else_ifs,
                    otherwise,
                    ..
                } => {
                    else_ifs.is_empty()
                        && body_admitted(if_true.body(), callees, depth)
                        && body_admitted(otherwise.body(), callees, depth)
                }
                // Early exits count and reverse the visited prefix on one axis.
                SolveOperation::Fold {
                    domain,
                    state_captures,
                    transition,
                    continuation,
                    ..
                } => {
                    (continuation.is_none() || domain.binders.len() == 1)
                        && state_captures.is_empty()
                        && body_admitted(transition.body(), callees, depth)
                        && continuation
                            .as_ref()
                            .is_none_or(|predicate| body_admitted(predicate.body(), callees, depth))
                }
                SolveOperation::Reduce {
                    operator, operand, ..
                } => {
                    matches!(
                        operator,
                        SolveReductionOperator::Sum
                            | SolveReductionOperator::Minimum
                            | SolveReductionOperator::Maximum
                    ) || !real(operand)
                }
                SolveOperation::ProjectElement {
                    aggregate, indices, ..
                } => types
                    .get(aggregate.index())
                    .is_some_and(|value_type| value_type.dimensions().len() == indices.len()),
                _ => false,
            })
}

/// What every nested sweep of one derivation shares.
#[derive(Clone, Copy)]
struct Scope<'a> {
    /// The owners a call may name, whose bodies are inlined.
    callees: &'a [SolvePureCallOwner],
    /// Where a sweep that needs a value it cannot have records why: the
    /// span of the operation whose pullback needed it. The owner then has
    /// no reverse form.
    refusal: &'a Cell<Option<Span>>,
}

struct ReverseBuilder<'primal, 'program> {
    primal: &'primal TypedProgram,
    scope: Scope<'primal>,
    /// Each inlined call's sweep state between the forward and backward
    /// sweeps, by its first destination.
    frames: HashMap<usize, CallFrame<'program>>,
    builder: &'primal mut TypedProgramBuilder<'program>,
    /// The owner or region's external slots, or an inlined call's bindings.
    slots: ReplaySlots<'program>,
    /// Each primal register's replayed value.
    values: Vec<Option<ProgramRegister<'program>>>,
    /// Registers with no value in this sweep: they depend on a value the
    /// sweep does not have, a fold's carry while a pass is pulled back.
    /// Their operations are not replayed, and a pullback that needs one
    /// refuses (`Scope::refusal`).
    unavailable: Vec<bool>,
    slot_unavailable: Vec<bool>,
    /// This sweep's own writes into aggregates it has no value for, which
    /// a projection of the written place reads back (`forwarded`).
    writes: forwarded::Writes,
    /// Registers that depend on a slot. The others are constants, whose
    /// adjoints nothing reads, so no pullback computes one.
    active: Vec<bool>,
    /// Each primal register's accumulated adjoint; none is zero.
    adjoints: Vec<Option<ProgramRegister<'program>>>,
    /// Unmodified tensor carries of a map pullback initialized from +0.
    /// A caller-supplied adjoint could contain -0, where adding an untouched
    /// +0 and leaving the value in place have different IEEE results.
    zero_carries: Vec<ProgramRegister<'program>>,
    /// Each primal slot's accumulated adjoint; none is zero.
    slot_adjoints: Vec<Option<ProgramRegister<'program>>>,
    /// Whether a register's adjoint may hold the zero an untaken `Select`
    /// operand receives (see `tensor::zero_guard`).
    guarded: Vec<bool>,
    slot_guarded: Vec<bool>,
    /// The guard of the operation being pulled back, given to every
    /// contribution it makes.
    current_guard: bool,
}

/// The owner's reverse body. Slots: primal inputs, output cotangents, primal
/// outputs, input cotangents, then the primal's other slots.
fn derive_owner_body<'program>(
    primal: &TypedProgram,
    builder: &mut TypedProgramBuilder<'program>,
    scope: Scope<'_>,
    input_count: usize,
    outputs: &[SolvePureCallOutput],
    provenance: Span,
) -> Result<(), SolveProgramConstructionError> {
    let output_count = outputs.len();
    let primal_slots = primal.slots();
    if primal_slots.len() < input_count + output_count {
        return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
    }
    let declare = |builder: &mut TypedProgramBuilder<'program>, index: usize| {
        let slot = &primal_slots[index];
        builder.declare_slot(
            slot.value_type().clone(),
            slot.storage(),
            slot.access(),
            slot.provenance(),
        )
    };
    let mut slots = Vec::with_capacity(primal_slots.len());
    for index in 0..input_count {
        slots.push(declare(builder, index)?);
    }
    let mut output_cotangents = Vec::with_capacity(output_count);
    for (index, output) in outputs.iter().enumerate() {
        output_cotangents.push(
            output
                .carries_tangent()
                .then(|| {
                    builder.declare_slot(
                        output.value_type().clone(),
                        SolveStorageClass::Input,
                        SolveSlotAccess::ReadOnly,
                        primal_slots[input_count + index].provenance(),
                    )
                })
                .transpose()?,
        );
    }
    for index in input_count..input_count + output_count {
        slots.push(declare(builder, index)?);
    }
    let mut input_cotangents = Vec::with_capacity(input_count);
    for slot in &primal_slots[..input_count] {
        input_cotangents.push(
            is_real(slot.value_type())
                .then(|| {
                    builder.declare_slot(
                        slot.value_type().clone(),
                        SolveStorageClass::Output,
                        SolveSlotAccess::ReadWrite,
                        slot.provenance(),
                    )
                })
                .transpose()?,
        );
    }
    for index in input_count + output_count..primal_slots.len() {
        slots.push(declare(builder, index)?);
    }
    let mut sweep = ReverseBuilder::new(primal, builder, ReplaySlots::Region(slots), scope);
    sweep.forward()?;
    for (output, cotangent) in output_cotangents.into_iter().enumerate() {
        if let Some(cotangent) = cotangent {
            let at = primal_slots[input_count + output].provenance();
            let seed = sweep.builder.load(cotangent, at)?;
            sweep.slot_adjoints[input_count + output] = Some(seed);
        }
    }
    sweep.backward()?;
    for (input, cotangent) in input_cotangents.into_iter().enumerate() {
        let Some(cotangent) = cotangent else {
            continue;
        };
        let slot = &primal_slots[input];
        let (value_type, at) = (slot.value_type().clone(), slot.provenance());
        let adjoint = match sweep.slot_adjoints[input] {
            Some(adjoint) => adjoint,
            None => sweep.zero(&value_type, at)?,
        };
        sweep.builder.store(cotangent, adjoint, at)?;
    }
    Ok(())
}

impl<'primal, 'program> ReverseBuilder<'primal, 'program> {
    /// A sweep over `primal`, whose slot `i` is `slots[i]` in the builder.
    fn new(
        primal: &'primal TypedProgram,
        builder: &'primal mut TypedProgramBuilder<'program>,
        slots: ReplaySlots<'program>,
        scope: Scope<'primal>,
    ) -> Self {
        let registers = primal.register_types().len();
        let slot_count = primal.slots().len();
        Self {
            primal,
            scope,
            active: active_registers(primal),
            unavailable: vec![false; registers],
            slot_unavailable: vec![false; slot_count],
            writes: forwarded::Writes::default(),
            frames: HashMap::new(),
            builder,
            slots,
            values: vec![None; registers],
            adjoints: vec![None; registers],
            zero_carries: Vec::new(),
            slot_adjoints: vec![None; slot_count],
            guarded: vec![false; registers],
            slot_guarded: vec![false; slot_count],
            current_guard: false,
        }
    }

    /// The forward sweep: replay every primal operation.
    fn forward(&mut self) -> Result<(), SolveProgramConstructionError> {
        for operation in self.primal.operations() {
            self.replay(operation.operation(), operation.provenance())?;
        }
        Ok(())
    }

    /// The backward sweep, from the slot adjoints seeded so far.
    ///
    /// A seeded slot that no operation stores holds its adjoint for the whole
    /// sweep, so the seed is handed to the register its first load defines:
    /// contributions to that register then update the seed itself (an element
    /// update in place), not a fresh aggregate added to it at the end.
    fn backward(&mut self) -> Result<(), SolveProgramConstructionError> {
        let stored = |slot: SolveSlotId| {
            self.primal.operations().iter().any(|operation| {
                matches!(operation.operation(), SolveOperation::Store { slot: target, .. } if *target == slot)
            })
        };
        let mut handed = Vec::new();
        for operation in self.primal.operations() {
            if let SolveOperation::Load { destination, slot } = operation.operation()
                && self.slot_adjoints[slot.index()].is_some()
                && !handed.contains(&slot.index())
                && !stored(*slot)
            {
                handed.push(slot.index());
                self.adjoints[destination.index()] = self.slot_adjoints[slot.index()].take();
                self.guarded[destination.index()] = self.slot_guarded[slot.index()];
            }
        }
        for operation in self.primal.operations().iter().rev() {
            self.pull_back(operation.operation(), operation.provenance())?;
        }
        Ok(())
    }

    /// The replayed value of `register`. One this sweep does not have is a
    /// refusal: the pullback at `provenance` needs it.
    fn value(
        &self,
        register: SolveRegisterId,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        if self.unavailable.get(register.index()) == Some(&true) {
            self.scope.refusal.set(Some(provenance));
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        self.values
            .get(register.index())
            .copied()
            .flatten()
            .ok_or(SolveProgramConstructionError::InvalidRegion { provenance })
    }

    fn values_of(
        &self,
        registers: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        registers
            .iter()
            .map(|register| self.value(*register, provenance))
            .collect()
    }

    fn type_of(&self, register: SolveRegisterId) -> SolveValueType {
        self.primal.register_types()[register.index()].clone()
    }

    fn set(
        &mut self,
        destination: SolveRegisterId,
        value: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let slot = self
            .values
            .get_mut(destination.index())
            .ok_or(SolveProgramConstructionError::InvalidRegion { provenance })?;
        if slot.replace(value).is_some() {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        Ok(())
    }

    fn zero(
        &mut self,
        value_type: &SolveValueType,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        DirectionalArithmetic::dense(self.builder).zero(value_type, provenance)
    }

    /// A sweep over `region`'s body in `builder`, with its inputs in
    /// `inputs` (none for one this sweep has no value for) and its outputs
    /// in `outputs`.
    fn region(
        region: &'primal SolveProgramRegion,
        builder: &'primal mut TypedProgramBuilder<'program>,
        inputs: &[Option<ProgramSlot<'program>>],
        outputs: &[ProgramSlot<'program>],
        scope: Scope<'primal>,
    ) -> Result<Self, SolveProgramConstructionError> {
        let slots = region_slots(builder, region, inputs, outputs)?;
        let mut sweep = Self::new(region.body(), builder, ReplaySlots::Region(slots), scope);
        for (index, input) in inputs.iter().enumerate() {
            sweep.slot_unavailable[index] = input.is_none();
        }
        Ok(sweep)
    }

    /// Refuse unless the forward sweep stored `slot`: a region output that
    /// depends on a value this sweep does not have was never written.
    fn require_stored(
        &self,
        slot: usize,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        if self.slot_unavailable[slot] {
            self.scope.refusal.set(Some(provenance));
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        Ok(())
    }

    /// Each register's value, or none where this sweep has none.
    fn present_values(
        &self,
        registers: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<Vec<Option<ProgramRegister<'program>>>, SolveProgramConstructionError> {
        registers
            .iter()
            .map(|register| {
                if self.unavailable[register.index()] {
                    Ok(None)
                } else {
                    self.value(*register, provenance).map(Some)
                }
            })
            .collect()
    }

    /// Whether `operation` reads a value this sweep does not have. Its
    /// results then have none either, and it is not replayed. A call is
    /// replayed regardless: its inlined body decides what it can compute.
    fn skips(&mut self, operation: &SolveOperation) -> bool {
        let missing = match operation {
            SolveOperation::Call { .. } => return false,
            SolveOperation::Load { slot, .. } => self.slot_unavailable[slot.index()],
            _ => {
                let mut missing = false;
                operation.visit_input_registers(|register| {
                    missing |= self.unavailable[register.index()];
                });
                missing
            }
        };
        if missing {
            if let SolveOperation::Store { slot, .. } = operation {
                self.slot_unavailable[slot.index()] = true;
            }
            operation.visit_output_registers(|register| {
                self.unavailable[register.index()] = true;
            });
        }
        missing
    }

    /// The forward sweep: issue the primal operation again.
    // One arm per operation keeps the admitted vocabulary auditable in one place.
    // SPEC_0021: Exception - exhaustive replay over the admitted operations.
    #[allow(clippy::too_many_lines)]
    fn replay(
        &mut self,
        operation: &SolveOperation,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        self.observe_writes(operation);
        if self.forwards(operation) {
            return Ok(());
        }
        if self.skips(operation) {
            return Ok(());
        }
        if let Some(fold) = folded::Fold::of(operation) {
            return self.replay_fold(&fold, provenance);
        }
        if let Some(branch) = branched::Branch::of(operation) {
            return self.replay_branch(&branch, provenance);
        }
        let b = &mut *self.builder;
        let (destination, value) = match operation {
            SolveOperation::Call {
                owner,
                arguments,
                destinations,
                ..
            } => return self.replay_call(*owner, arguments, destinations, provenance),
            SolveOperation::Constant { destination, value } => {
                (*destination, b.constant(value.clone(), provenance)?)
            }
            SolveOperation::Load { destination, slot } => {
                (*destination, self.slots.read(b, slot.index(), provenance)?)
            }
            SolveOperation::Store { slot, source } => {
                let source = self.value(*source, provenance)?;
                self.slot_unavailable[slot.index()] = false;
                return self.slots.write(
                    self.builder,
                    self.primal,
                    slot.index(),
                    source,
                    provenance,
                );
            }
            SolveOperation::Unary {
                destination,
                operator,
                operand,
            } => {
                let operand = self.value(*operand, provenance)?;
                (
                    *destination,
                    self.builder.unary(*operator, operand, provenance)?,
                )
            }
            SolveOperation::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let (lhs, rhs) = (self.value(*lhs, provenance)?, self.value(*rhs, provenance)?);
                (
                    *destination,
                    self.builder.binary(*operator, lhs, rhs, provenance)?,
                )
            }
            SolveOperation::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let (lhs, rhs) = (self.value(*lhs, provenance)?, self.value(*rhs, provenance)?);
                (
                    *destination,
                    self.builder.compare(*operator, lhs, rhs, provenance)?,
                )
            }
            SolveOperation::Convert {
                destination,
                operator,
                operand,
            } => {
                let operand = self.value(*operand, provenance)?;
                (
                    *destination,
                    self.builder.convert(*operator, operand, provenance)?,
                )
            }
            SolveOperation::Scale {
                destination,
                aggregate,
                scalar,
            } => {
                let aggregate = self.value(*aggregate, provenance)?;
                let scalar = self.value(*scalar, provenance)?;
                (
                    *destination,
                    self.builder.scale(aggregate, scalar, provenance)?,
                )
            }
            SolveOperation::Transpose {
                destination,
                operand,
            } => {
                let operand = self.value(*operand, provenance)?;
                (*destination, self.builder.transpose(operand, provenance)?)
            }
            SolveOperation::MatrixMultiply {
                destination,
                lhs,
                rhs,
            } => {
                let (lhs, rhs) = (self.value(*lhs, provenance)?, self.value(*rhs, provenance)?);
                (
                    *destination,
                    self.builder.matrix_multiply(lhs, rhs, provenance)?,
                )
            }
            SolveOperation::Reduce {
                destination,
                operator,
                operand,
            } => {
                let operand = self.value(*operand, provenance)?;
                (
                    *destination,
                    self.builder.reduce(*operator, operand, provenance)?,
                )
            }
            SolveOperation::Fill { destination, value } => {
                let dimensions = self.type_of(*destination).dimensions().to_vec();
                let value = self.value(*value, provenance)?;
                (
                    *destination,
                    self.builder.fill(value, dimensions, provenance)?,
                )
            }
            SolveOperation::ProjectElement {
                destination,
                aggregate,
                indices,
            } => {
                let aggregate = self.value(*aggregate, provenance)?;
                (
                    *destination,
                    self.builder
                        .project_element(aggregate, indices.to_vec(), provenance)?,
                )
            }
            SolveOperation::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            } => {
                let aggregate = self.value(*aggregate, provenance)?;
                let indices = self.values_of(indices, provenance)?;
                (
                    *destination,
                    self.builder
                        .project_element_dynamic(aggregate, &indices, provenance)?,
                )
            }
            SolveOperation::Native {
                body: NativeBody::FusedMultiplyAdd,
                operands,
                destinations,
            } => {
                let inputs = self.values_of(operands, provenance)?;
                (
                    destinations[0],
                    self.builder
                        .native(NativeBody::FusedMultiplyAdd, &inputs, provenance)?[0],
                )
            }
            SolveOperation::Select { destination, .. }
            | SolveOperation::ProjectSlice { destination, .. }
            | SolveOperation::UpdateSlice { destination, .. }
            | SolveOperation::BroadcastBinary { destination, .. }
            | SolveOperation::Cross { destination, .. }
            | SolveOperation::Concatenate { destination, .. }
            | SolveOperation::ConstructAggregate { destination, .. }
            | SolveOperation::ProjectView { destination, .. }
            | SolveOperation::UpdateElement { destination, .. }
            | SolveOperation::UpdateView { destination, .. } => {
                (*destination, self.replay_tensor(operation, provenance)?)
            }
            SolveOperation::Map {
                domain,
                captures,
                destination,
                body,
            } => {
                let captures = self.values_of(captures, provenance)?;
                let scope = self.scope;
                let value = self.builder.map(
                    domain.clone(),
                    &captures,
                    body.outputs()[0].clone(),
                    provenance,
                    |builder, captures, binders, output| {
                        let inputs: Vec<_> =
                            captures.iter().chain(binders).copied().map(Some).collect();
                        ReverseBuilder::region(body, builder, &inputs, &[output], scope)?.forward()
                    },
                )?;
                (*destination, value)
            }
            SolveOperation::LinearSolve {
                destination,
                matrix,
                rhs,
            } => {
                let (matrix, rhs) = (
                    self.value(*matrix, provenance)?,
                    self.value(*rhs, provenance)?,
                );
                (
                    *destination,
                    self.builder.linear_solve(matrix, rhs, provenance)?,
                )
            }
            _ => return Err(SolveProgramConstructionError::InvalidRegion { provenance }),
        };
        self.set(destination, value, provenance)
    }

    /// Add `contribution` to the adjoint of `register`.
    fn accumulate(
        &mut self,
        register: SolveRegisterId,
        contribution: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let sum = match self.adjoints[register.index()] {
            Some(adjoint) => {
                self.builder
                    .binary(SolveBinaryOperator::Add, adjoint, contribution, provenance)?
            }
            None => contribution,
        };
        self.adjoints[register.index()] = Some(sum);
        self.guarded[register.index()] |= self.current_guard;
        Ok(())
    }

    fn accumulate_slot(
        &mut self,
        slot: usize,
        contribution: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let sum = match self.slot_adjoints[slot] {
            Some(adjoint) => {
                self.builder
                    .binary(SolveBinaryOperator::Add, adjoint, contribution, provenance)?
            }
            None => contribution,
        };
        self.slot_adjoints[slot] = Some(sum);
        self.slot_guarded[slot] |= self.current_guard;
        Ok(())
    }

    /// The backward sweep for one operation.
    // Each arm states one adjoint rule beside the others.
    // SPEC_0021: Exception - exhaustive pullback over the admitted operations.
    #[allow(clippy::too_many_lines)]
    fn pull_back(
        &mut self,
        operation: &SolveOperation,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        if let SolveOperation::Call {
            owner,
            arguments,
            destinations,
            ..
        } = operation
        {
            return self.pull_back_call(*owner, arguments, destinations, provenance);
        }
        if let Some(fold) = folded::Fold::of(operation) {
            return self.pull_back_fold(&fold, provenance);
        }
        if let Some(branch) = branched::Branch::of(operation) {
            return self.pull_back_branch(&branch, provenance);
        }
        if let SolveOperation::Store { slot, source } = operation {
            self.current_guard = self.slot_guarded[slot.index()];
            if let Some(adjoint) = self.slot_adjoints[slot.index()].take() {
                self.accumulate(*source, adjoint, provenance)?;
            }
            return Ok(());
        }
        let Some(destination) = operation_destination(operation) else {
            return Ok(());
        };
        if !is_real(&self.type_of(destination)) {
            return Ok(());
        }
        let Some(cotangent) = self.adjoints[destination.index()] else {
            return Ok(());
        };
        if !self.active[destination.index()] {
            return Ok(());
        }
        self.current_guard = self.guarded[destination.index()];
        match operation {
            SolveOperation::Load { slot, .. } => {
                self.accumulate_slot(slot.index(), cotangent, provenance)
            }
            SolveOperation::Unary {
                operator: SolveUnaryOperator::Negate,
                operand,
                ..
            } if self.type_of(*operand) == self.type_of(destination) => {
                let contribution =
                    self.builder
                        .unary(SolveUnaryOperator::Negate, cotangent, provenance)?;
                self.accumulate(*operand, contribution, provenance)
            }
            SolveOperation::Unary {
                operator, operand, ..
            } => {
                let value_type = self.type_of(destination);
                let primal = self.value(destination, provenance)?;
                let operand_value = self.value(*operand, provenance)?;
                let contribution = tangent_of_unary_source(
                    self.builder,
                    *operator,
                    Directional {
                        primal: operand_value,
                        tangent: Some(cotangent),
                    },
                    primal,
                    &value_type,
                    provenance,
                    false,
                )?;
                match contribution {
                    Some(contribution) => {
                        let contribution = self.zero_guard(contribution, cotangent, provenance)?;
                        self.accumulate(*operand, contribution, provenance)
                    }
                    None => Ok(()),
                }
            }
            SolveOperation::Binary {
                operator, lhs, rhs, ..
            } => self.pull_back_binary(*operator, [*lhs, *rhs], destination, cotangent, provenance),
            SolveOperation::Scale {
                aggregate, scalar, ..
            } => {
                let scalar_value = self.value(*scalar, provenance)?;
                let to_aggregate = self.builder.scale(cotangent, scalar_value, provenance)?;
                self.accumulate(*aggregate, to_aggregate, provenance)?;
                if !self.active[scalar.index()] {
                    return Ok(());
                }
                let aggregate_value = self.value(*aggregate, provenance)?;
                let product = self.builder.binary(
                    SolveBinaryOperator::Multiply,
                    cotangent,
                    aggregate_value,
                    provenance,
                )?;
                let to_scalar =
                    self.builder
                        .reduce(SolveReductionOperator::Sum, product, provenance)?;
                self.accumulate(*scalar, to_scalar, provenance)
            }
            SolveOperation::Transpose { operand, .. } => {
                let contribution = self.builder.transpose(cotangent, provenance)?;
                self.accumulate(*operand, contribution, provenance)
            }
            SolveOperation::MatrixMultiply { lhs, rhs, .. } => {
                self.pull_back_product(*lhs, *rhs, cotangent, provenance)
            }
            SolveOperation::Reduce {
                operand, operator, ..
            } => self.pull_back_reduction(*operand, *operator, cotangent, provenance),
            SolveOperation::Fill { value, .. } => {
                let contribution =
                    self.builder
                        .reduce(SolveReductionOperator::Sum, cotangent, provenance)?;
                self.accumulate(*value, contribution, provenance)
            }
            SolveOperation::ProjectElement {
                aggregate, indices, ..
            } => {
                let aggregate_type = self.type_of(*aggregate);
                let current = match self.adjoints[aggregate.index()] {
                    Some(adjoint) => adjoint,
                    None => self.zero(&aggregate_type, provenance)?,
                };
                let element =
                    self.builder
                        .project_element(current, indices.to_vec(), provenance)?;
                let sum = self.builder.binary(
                    SolveBinaryOperator::Add,
                    element,
                    cotangent,
                    provenance,
                )?;
                let updated = self.builder.update_element_static(
                    current,
                    sum,
                    indices.to_vec(),
                    provenance,
                )?;
                self.replace_adjoint(*aggregate, updated);
                Ok(())
            }
            SolveOperation::ProjectElementDynamic {
                aggregate, indices, ..
            } => {
                let aggregate_type = self.type_of(*aggregate);
                let current = match self.adjoints[aggregate.index()] {
                    Some(adjoint) => adjoint,
                    None => self.zero(&aggregate_type, provenance)?,
                };
                let indices = self.values_of(indices, provenance)?;
                let element = self
                    .builder
                    .project_element_dynamic(current, &indices, provenance)?;
                let sum = self.builder.binary(
                    SolveBinaryOperator::Add,
                    element,
                    cotangent,
                    provenance,
                )?;
                let updated = self
                    .builder
                    .update_element(current, sum, &indices, provenance)?;
                self.replace_adjoint(*aggregate, updated);
                Ok(())
            }
            SolveOperation::Native {
                body: NativeBody::FusedMultiplyAdd,
                operands,
                ..
            } => {
                // The product shares the directional owner's two partials.
                // Replay retains the fused primal even at a cancellation.
                self.pull_back_pointwise_product(
                    [operands[0], operands[1]],
                    cotangent,
                    provenance,
                )?;
                self.accumulate(operands[2], cotangent, provenance)
            }
            SolveOperation::Select { .. }
            | SolveOperation::ProjectSlice { .. }
            | SolveOperation::UpdateSlice { .. }
            | SolveOperation::BroadcastBinary { .. }
            | SolveOperation::Cross { .. }
            | SolveOperation::Concatenate { .. }
            | SolveOperation::ConstructAggregate { .. }
            | SolveOperation::ProjectView { .. }
            | SolveOperation::UpdateElement { .. }
            | SolveOperation::UpdateView { .. } => {
                self.pull_back_tensor(operation, destination, cotangent, provenance)
            }
            SolveOperation::Map {
                domain,
                captures,
                body,
                ..
            } => self.pull_back_map(domain, captures, body, cotangent, provenance),
            SolveOperation::LinearSolve { matrix, rhs, .. } => {
                // μ = A⁻ᵀλ; λ_b += μ; λ_A −= μ xᵀ (Griewank and Walther §3.4).
                let matrix_value = self.value(*matrix, provenance)?;
                let solution = self.value(destination, provenance)?;
                let transposed = self.builder.transpose(matrix_value, provenance)?;
                let multiplier = self
                    .builder
                    .linear_solve(transposed, cotangent, provenance)?;
                self.accumulate(*rhs, multiplier, provenance)?;
                let negated =
                    self.builder
                        .unary(SolveUnaryOperator::Negate, multiplier, provenance)?;
                let contribution = self.outer(negated, solution, provenance)?;
                self.accumulate(*matrix, contribution, provenance)
            }
            _ => Ok(()),
        }
    }

    /// `y[i] = body(captures, i)`: each capture's adjoint is the sum over the
    /// iterations of the body's pullback of `λ[i]`.
    ///
    /// The iterations are independent, so none is taped: one fold over the
    /// map's ordinal domain recomputes iteration `i` from the captures, seeds
    /// its result with `λ[i]`, and pulls it back. The fold carries the Real
    /// captures' adjoints, starting from what they had accumulated. Each pass
    /// seeds a capture's slot with its carried adjoint, so a body that reads
    /// one element of a capture updates that element of the carry in place.
    fn pull_back_map(
        &mut self,
        domain: &StructuredIndexDomain,
        captures: &[SolveRegisterId],
        body: &SolveProgramRegion,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let real: Vec<usize> = (0..captures.len())
            .filter(|&index| is_real(&self.type_of(captures[index])))
            .collect();
        if real.is_empty() {
            return Ok(());
        }
        let mut initial = Vec::with_capacity(real.len());
        let mut fresh_tensors = Vec::with_capacity(real.len());
        for &index in &real {
            let register = captures[index];
            fresh_tensors.push(
                self.adjoints[register.index()].is_none()
                    && !body.inputs()[index].dimensions().is_empty(),
            );
            let start = match self.adjoints[register.index()].take() {
                Some(adjoint) => adjoint,
                None => self.zero(&self.type_of(register), provenance)?,
            };
            initial.push(start);
        }
        // A capture this sweep has no value for (a fold's carry) is not
        // captured; the body's sweep has no value for it either.
        let present = self.present_values(captures, provenance)?;
        let mut fold_captures: Vec<_> = present.iter().flatten().copied().collect();
        fold_captures.push(cotangent);
        let capture_count = fold_captures.len() - 1;
        let present = &present;
        let body_type = &body.outputs()[0];
        let real_captures = &real;
        let scope = self.scope;
        let guard = self.current_guard;
        let totals = self.builder.fold(
            ordinal_domain(domain, provenance)?,
            &initial,
            &fold_captures,
            provenance,
            |builder, carried, captured, binders, outputs| {
                let mut inputs = present_inputs(present, &captured[..capture_count]);
                inputs.extend(
                    source_binders(builder, domain, binders, provenance)?
                        .into_iter()
                        .map(Some),
                );
                let result = builder.declare_slot(
                    body_type.clone(),
                    SolveStorageClass::MethodLocal,
                    SolveSlotAccess::ReadWrite,
                    provenance,
                )?;
                let mut sweep = ReverseBuilder::region(body, builder, &inputs, &[result], scope)?;
                sweep.forward()?;
                let coordinates = binders
                    .iter()
                    .map(|binder| sweep.builder.load(*binder, provenance))
                    .collect::<Result<Vec<_>, _>>()?;
                let mapped = sweep.builder.load(captured[capture_count], provenance)?;
                let seed = if body_type.dimensions().is_empty() {
                    sweep
                        .builder
                        .project_element_dynamic(mapped, &coordinates, provenance)?
                } else {
                    let axes = iteration_axes(&coordinates, body_type);
                    sweep.builder.project_view(mapped, &axes, provenance)?
                };
                sweep.slot_adjoints[body.inputs().len()] = Some(seed);
                sweep.slot_guarded[body.inputs().len()] = guard;
                for (carry, &index) in real_captures.iter().enumerate() {
                    let running = sweep.builder.load(carried[carry], provenance)?;
                    sweep.slot_adjoints[index] = Some(running);
                    sweep
                        .zero_carries
                        .extend(fresh_tensors[carry].then_some(running));
                }
                sweep.backward()?;
                for (carry, &index) in real_captures.iter().enumerate() {
                    let total = match sweep.slot_adjoints[index] {
                        Some(total) => total,
                        None => sweep.builder.load(carried[carry], provenance)?,
                    };
                    sweep.builder.store(outputs[carry], total, provenance)?;
                }
                Ok(())
            },
        )?;
        // A select in the body can leave an untaken zero in a capture's adjoint.
        self.current_guard |= tensor::contains_select(body.body(), self.scope.callees);
        for (&index, total) in real.iter().zip(totals) {
            self.accumulate(captures[index], total, provenance)?;
        }
        Ok(())
    }

    fn pull_back_binary(
        &mut self,
        operator: SolveBinaryOperator,
        operands: [SolveRegisterId; 2],
        destination: SolveRegisterId,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let value_type = self.type_of(destination);
        let pointwise = operands
            .iter()
            .all(|operand| self.type_of(*operand) == value_type);
        match operator {
            SolveBinaryOperator::Add | SolveBinaryOperator::Subtract if pointwise => {
                return self.pull_back_sum(operator, operands, cotangent, provenance);
            }
            SolveBinaryOperator::Multiply if pointwise => {
                return self.pull_back_pointwise_product(operands, cotangent, provenance);
            }
            _ => {}
        }
        let primal = self.value(destination, provenance)?;
        let values = [
            self.value(operands[0], provenance)?,
            self.value(operands[1], provenance)?,
        ];
        for (side, &operand_register) in operands.iter().enumerate() {
            if !is_real(&self.type_of(operand_register)) || !self.active[operand_register.index()] {
                continue;
            }
            let operand = |index: usize| Directional {
                primal: values[index],
                tangent: (index == side).then_some(cotangent),
            };
            let contribution = tangent_of_binary_source(
                self.builder,
                operator,
                [operand(0), operand(1)],
                primal,
                &value_type,
                provenance,
                false,
            )?;
            if let Some(contribution) = contribution {
                let contribution = self.zero_guard(contribution, cotangent, provenance)?;
                self.accumulate(operand_register, contribution, provenance)?;
            }
        }
        Ok(())
    }

    /// `C = A·B` in each matrix-product shape: `λ_A += λ·Bᵀ`, `λ_B += Aᵀ·λ`.
    fn pull_back_product(
        &mut self,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
        cotangent: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let (a, b) = (self.value(lhs, provenance)?, self.value(rhs, provenance)?);
        let lhs_rank = self.type_of(lhs).dimensions().len();
        let rhs_rank = self.type_of(rhs).dimensions().len();
        let (to_lhs, to_rhs) = match (lhs_rank, rhs_rank) {
            // a·b: λ_a = λ b, λ_b = λ a.
            (1, 1) => (
                self.builder.scale(b, cotangent, provenance)?,
                self.builder.scale(a, cotangent, provenance)?,
            ),
            // A·b: λ_A = λ bᵀ, λ_b = Aᵀ λ.
            (2, 1) => {
                let at = self.builder.transpose(a, provenance)?;
                (
                    self.outer(cotangent, b, provenance)?,
                    self.builder.matrix_multiply(at, cotangent, provenance)?,
                )
            }
            // a·B: λ_a = B λ, λ_B = a λᵀ.
            (1, 2) => (
                self.builder.matrix_multiply(b, cotangent, provenance)?,
                self.outer(a, cotangent, provenance)?,
            ),
            // A·B: λ_A = λ Bᵀ, λ_B = Aᵀ λ.
            (2, 2) => {
                let bt = self.builder.transpose(b, provenance)?;
                let at = self.builder.transpose(a, provenance)?;
                (
                    self.builder.matrix_multiply(cotangent, bt, provenance)?,
                    self.builder.matrix_multiply(at, cotangent, provenance)?,
                )
            }
            _ => return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance }),
        };
        self.accumulate(lhs, to_lhs, provenance)?;
        self.accumulate(rhs, to_rhs, provenance)
    }

    /// The outer product `u vᵀ` of two vectors, as one structured map over
    /// the rows: row `i` is `v` scaled by `u[i]`.
    fn outer(
        &mut self,
        u: ProgramRegister<'program>,
        v: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        let u_type = self.builder.value_type_of(u, provenance)?.clone();
        let v_type = self.builder.value_type_of(v, provenance)?.clone();
        let ([rows], [_]) = (u_type.dimensions(), v_type.dimensions()) else {
            return Err(SolveProgramConstructionError::InvalidTensorAlgebra { provenance });
        };
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".into(),
                lower: 1,
                upper: i64::from(*rows),
                step: 1,
            }],
        };
        self.builder.map(
            domain,
            &[u, v],
            v_type,
            provenance,
            |builder, captures, binders, output| {
                let u = builder.load(captures[0], provenance)?;
                let v = builder.load(captures[1], provenance)?;
                let i = builder.load(binders[0], provenance)?;
                let ui = builder.project_element_dynamic(u, &[i], provenance)?;
                let row = builder.scale(v, ui, provenance)?;
                builder.store(output, row, provenance)
            },
        )
    }
}

/// The region inputs for values that are `present` or not, given the slots
/// of the present ones in order.
fn present_inputs<'region, T>(
    present: &[Option<T>],
    slots: &[ProgramSlot<'region>],
) -> Vec<Option<ProgramSlot<'region>>> {
    let mut slots = slots.iter().copied();
    present
        .iter()
        .map(|value| value.as_ref().and_then(|_| slots.next()))
        .collect()
}

/// Per register: whether it depends on a Real slot, through a load. An
/// Integer or Boolean (a binder, a count) carries no adjoint, so what derives
/// from it alone is as constant as a literal.
fn active_registers(program: &TypedProgram) -> Vec<bool> {
    let types = program.register_types();
    let mut active = vec![false; types.len()];
    for operation in program.operations() {
        let operation = operation.operation();
        let mut live = matches!(
            operation,
            SolveOperation::Load { destination, .. } if is_real(&types[destination.index()])
        );
        operation.visit_input_registers(|register| live |= active[register.index()]);
        if live {
            operation.visit_output_registers(|register| active[register.index()] = true);
        }
    }
    active
}

/// The register an admitted operation defines.
fn operation_destination(operation: &SolveOperation) -> Option<SolveRegisterId> {
    match operation {
        SolveOperation::Constant { destination, .. }
        | SolveOperation::Load { destination, .. }
        | SolveOperation::Unary { destination, .. }
        | SolveOperation::Binary { destination, .. }
        | SolveOperation::Compare { destination, .. }
        | SolveOperation::Convert { destination, .. }
        | SolveOperation::Scale { destination, .. }
        | SolveOperation::Transpose { destination, .. }
        | SolveOperation::MatrixMultiply { destination, .. }
        | SolveOperation::Reduce { destination, .. }
        | SolveOperation::Fill { destination, .. }
        | SolveOperation::ProjectElement { destination, .. }
        | SolveOperation::ProjectElementDynamic { destination, .. }
        | SolveOperation::Map { destination, .. }
        | SolveOperation::Select { destination, .. }
        | SolveOperation::BroadcastBinary { destination, .. }
        | SolveOperation::Cross { destination, .. }
        | SolveOperation::Concatenate { destination, .. }
        | SolveOperation::ConstructAggregate { destination, .. }
        | SolveOperation::ProjectView { destination, .. }
        | SolveOperation::UpdateElement { destination, .. }
        | SolveOperation::UpdateView { destination, .. }
        | SolveOperation::ProjectSlice { destination, .. }
        | SolveOperation::UpdateSlice { destination, .. }
        | SolveOperation::LinearSolve { destination, .. } => Some(*destination),
        SolveOperation::Native {
            body: NativeBody::FusedMultiplyAdd,
            destinations,
            ..
        } => destinations.first().copied(),
        _ => None,
    }
}

/// A region body's slots in the builder: `inputs` (for a map the captures,
/// then the binders), `outputs`, then a fresh local for each other slot. An
/// input given as none is one the sweep has no value for: it gets a fresh
/// local, which `region_sweep` marks unavailable.
fn region_slots<'region>(
    builder: &mut TypedProgramBuilder<'region>,
    region: &SolveProgramRegion,
    inputs: &[Option<ProgramSlot<'region>>],
    outputs: &[ProgramSlot<'region>],
) -> Result<Vec<ProgramSlot<'region>>, SolveProgramConstructionError> {
    let provenance = region.provenance();
    let input_count = region.inputs().len();
    let slots = region.body().slots();
    if inputs.len() != input_count
        || outputs.len() != region.outputs().len()
        || slots.len() < input_count + outputs.len()
    {
        return Err(SolveProgramConstructionError::InvalidRegion { provenance });
    }
    let mut mapped = Vec::with_capacity(slots.len());
    for (slot, input) in slots.iter().zip(inputs) {
        mapped.push(match input {
            Some(input) => *input,
            None => builder.declare_slot(
                slot.value_type().clone(),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                slot.provenance(),
            )?,
        });
    }
    mapped.extend_from_slice(outputs);
    for slot in &slots[input_count + outputs.len()..] {
        mapped.push(builder.declare_slot(
            slot.value_type().clone(),
            SolveStorageClass::MethodLocal,
            slot.access(),
            slot.provenance(),
        )?);
    }
    Ok(mapped)
}
