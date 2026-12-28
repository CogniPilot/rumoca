//! Folds in a reverse body: every pass is recomputed, and nothing is taped.
//!
//! A fold `cₚ₊₁ = T(cₚ, x, iₚ)` pulls back pass by pass in reverse order:
//! `λ_c ← ∂T/∂cᵀ λ_c` and `λ_x += ∂T/∂xᵀ λ_c`. The reverse is one more fold
//! over the same number of passes. It carries the carries' adjoints and the
//! Real captures' adjoints, and each pass recomputes the transition from the
//! captures and the pass's binder value, seeds the transition's outputs with
//! the carried adjoints, and pulls the transition back.
//!
//! The pass has no value for the carry `cₚ`: the carry is the one thing a
//! pass cannot recompute, and keeping it for every pass is a tape of
//! O(passes × carry). It is marked unavailable instead. Operations that read
//! it are not replayed, and their pullbacks work whenever they need no primal
//! value: sums, projections, updates, and products by a value that does not
//! depend on the carry. That covers row-by-row assembly into a carried
//! matrix and running sums. A pullback that does need a carried value (a
//! product of two carried values, a branch on one) refuses, and the owner
//! keeps the directional column sweep.
//! A projection of the place the pass itself last wrote is the written value,
//! carry or not (`forwarded`), so a pass may read back what it wrote.
//!
//! An early exit runs only the passes before the predicate first fails. A
//! fold over the same domain with the same predicate counts them; the
//! predicate also may not depend on the carry. The reverse then starts from
//! the last pass that ran.

use super::super::super::collected_fold::{ordinal_domain, source_binders};
use super::*;

/// One fold, as the operation states it.
pub(super) struct Fold<'a> {
    pub(super) domain: &'a StructuredIndexDomain,
    pub(super) initial: &'a [SolveRegisterId],
    pub(super) captures: &'a [SolveRegisterId],
    pub(super) destinations: &'a [SolveRegisterId],
    pub(super) transition: &'a SolveProgramRegion,
    pub(super) continuation: Option<&'a SolveProgramRegion>,
}

impl<'a> Fold<'a> {
    pub(super) fn of(operation: &'a SolveOperation) -> Option<Self> {
        let SolveOperation::Fold {
            domain,
            initial,
            captures,
            destinations,
            transition,
            continuation,
            ..
        } = operation
        else {
            return None;
        };
        Some(Self {
            domain,
            initial,
            captures,
            destinations,
            transition,
            continuation: continuation.as_deref(),
        })
    }
}

impl<'program> ReverseBuilder<'_, 'program> {
    /// The forward sweep of a fold: the fold again, its transition and
    /// predicate replayed.
    pub(super) fn replay_fold(
        &mut self,
        fold: &Fold<'_>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let initial = self.values_of(fold.initial, provenance)?;
        let captures = self.values_of(fold.captures, provenance)?;
        let scope = self.scope;
        let transition = fold.transition;
        let values = match fold.continuation {
            None => self.builder.fold(
                fold.domain.clone(),
                &initial,
                &captures,
                provenance,
                |builder, carried, captured, binders, outputs| {
                    replay_region(
                        builder,
                        transition,
                        [carried, captured, binders],
                        outputs,
                        scope,
                    )
                },
            )?,
            Some(predicate) => self.builder.fold_while(
                fold.domain.clone(),
                &initial,
                &captures,
                provenance,
                |builder, carried, captured, binders, outputs| {
                    replay_region(
                        builder,
                        predicate,
                        [carried, captured, binders],
                        outputs,
                        scope,
                    )
                },
                |builder, carried, captured, binders, outputs| {
                    replay_region(
                        builder,
                        transition,
                        [carried, captured, binders],
                        outputs,
                        scope,
                    )
                },
            )?,
        };
        for (destination, value) in fold.destinations.iter().zip(values) {
            self.set(*destination, value, provenance)?;
        }
        Ok(())
    }

    /// The backward sweep of a fold (see the module documentation).
    pub(super) fn pull_back_fold(
        &mut self,
        fold: &Fold<'_>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        if fold
            .destinations
            .iter()
            .all(|destination| self.adjoints[destination.index()].is_none())
        {
            return Ok(());
        }
        let real_carries: Vec<usize> = (0..fold.initial.len())
            .filter(|&index| is_real(&self.type_of(fold.initial[index])))
            .collect();
        let real_captures: Vec<usize> = (0..fold.captures.len())
            .filter(|&index| is_real(&self.type_of(fold.captures[index])))
            .collect();
        let guard = self.fold_guard(fold, &real_carries);
        let mut initial = Vec::with_capacity(real_carries.len() + real_captures.len());
        for &index in &real_carries {
            let destination = fold.destinations[index];
            let start = match self.adjoints[destination.index()].take() {
                Some(adjoint) => adjoint,
                None => self.zero(&self.type_of(destination), provenance)?,
            };
            initial.push(start);
        }
        for &index in &real_captures {
            let register = fold.captures[index];
            let start = match self.adjoints[register.index()].take() {
                Some(adjoint) => adjoint,
                None => self.zero(&self.type_of(register), provenance)?,
            };
            initial.push(start);
        }
        let present = self.present_values(fold.captures, provenance)?;
        let mut captures: Vec<_> = present.iter().flatten().copied().collect();
        let scope = self.scope;
        let pass = ReversePass {
            fold,
            present: &present,
            carries: &real_carries,
            reals: &real_captures,
            guard,
            scope,
        };
        let totals = if let Some(predicate) = fold.continuation {
            let capture_count = captures.len();
            captures.push(self.passes_run(fold, predicate, &present, provenance)?);
            self.builder.fold_while(
                ordinal_domain(fold.domain, provenance)?,
                &initial,
                &captures,
                provenance,
                // Pass k runs while k ≤ the number of passes the fold ran.
                |builder, _, captured, binders, outputs| {
                    let ordinal = builder.load(binders[0], provenance)?;
                    let passes = builder.load(captured[capture_count], provenance)?;
                    let running = builder.compare(
                        SolveCompareOperator::LessEqual,
                        ordinal,
                        passes,
                        provenance,
                    )?;
                    builder.store(outputs[0], running, provenance)
                },
                |builder, carried, captured, binders, outputs| {
                    let source = pass.source_binders(
                        builder,
                        binders[0],
                        captured[capture_count],
                        provenance,
                    )?;
                    pass.build(
                        builder,
                        (carried, &captured[..capture_count]),
                        &source,
                        outputs,
                        provenance,
                    )
                },
            )?
        } else {
            self.builder.fold(
                reverse_domain(fold.domain, provenance)?,
                &initial,
                &captures,
                provenance,
                |builder, carried, captured, binders, outputs| {
                    pass.build(builder, (carried, captured), binders, outputs, provenance)
                },
            )?
        };
        self.current_guard =
            guard || tensor::contains_select(fold.transition.body(), scope.callees);
        for (&index, total) in real_carries.iter().zip(&totals) {
            self.accumulate(fold.initial[index], *total, provenance)?;
        }
        for (&index, total) in real_captures.iter().zip(&totals[real_carries.len()..]) {
            self.accumulate(fold.captures[index], *total, provenance)?;
        }
        Ok(())
    }

    /// Whether the fold's adjoints are marked (see `zero_guard`): already
    /// marked, or a Real carry nothing reads, which is seeded with a
    /// structural zero that an infinite partial must not turn into NaN.
    fn fold_guard(&self, fold: &Fold<'_>, real_carries: &[usize]) -> bool {
        self.current_guard
            || fold
                .destinations
                .iter()
                .any(|destination| self.guarded[destination.index()])
            || real_carries
                .iter()
                .any(|&index| self.adjoints[fold.destinations[index].index()].is_none())
    }

    /// How many passes a fold with an early exit runs: a fold over the same
    /// domain with the same predicate that counts them. The predicate has no
    /// value for the carry.
    fn passes_run(
        &mut self,
        fold: &Fold<'_>,
        predicate: &SolveProgramRegion,
        present: &[Option<ProgramRegister<'program>>],
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        let zero = integer_constant(self.builder, 0, provenance)?;
        let captures: Vec<_> = present.iter().flatten().copied().collect();
        let carries = fold.initial.len();
        let scope = self.scope;
        let counted = self.builder.fold_while(
            fold.domain.clone(),
            &[zero],
            &captures,
            provenance,
            |builder, _, captured, binders, outputs| {
                let mut inputs = vec![None; carries];
                inputs.extend(present_inputs(present, captured));
                inputs.extend(binders.iter().copied().map(Some));
                let mut sweep =
                    ReverseBuilder::region(predicate, builder, &inputs, outputs, scope)?;
                sweep.forward()?;
                // A predicate that reads the carry decides nothing without it.
                sweep.require_stored(predicate.inputs().len(), provenance)
            },
            |builder, carried, _, _, outputs| {
                let count = builder.load(carried[0], provenance)?;
                let one = integer_constant(builder, 1, provenance)?;
                let next = builder.binary(SolveBinaryOperator::Add, count, one, provenance)?;
                builder.store(outputs[0], next, provenance)
            },
        )?;
        counted
            .first()
            .copied()
            .ok_or(SolveProgramConstructionError::InvalidFold { provenance })
    }
}

/// Reversing every axis, without permuting axes, reverses lexicographic
/// iteration. A strided range need not land on its declared upper bound.
fn reverse_domain(
    domain: &StructuredIndexDomain,
    provenance: Span,
) -> Result<StructuredIndexDomain, SolveProgramConstructionError> {
    let invalid = || SolveProgramConstructionError::InvalidFold { provenance };
    let count = domain.scalar_count().map_err(|_| invalid())?;
    let Some(ordinal) = count.checked_sub(1) else {
        return Ok(domain.clone());
    };
    let last = domain
        .index_tuple_at(ordinal)
        .map_err(|_| invalid())?
        .ok_or_else(invalid)?;
    let mut reverse = domain.clone();
    for (axis, end) in reverse.binders.iter_mut().zip(last) {
        axis.upper = axis.lower;
        axis.lower = end;
        axis.step = if axis.lower == axis.upper {
            1
        } else {
            axis.step.checked_neg().ok_or_else(invalid)?
        };
    }
    Ok(reverse)
}

/// One pass of a fold's reverse.
struct ReversePass<'a, 'program> {
    fold: &'a Fold<'a>,
    present: &'a [Option<ProgramRegister<'program>>],
    carries: &'a [usize],
    reals: &'a [usize],
    guard: bool,
    scope: Scope<'a>,
}

impl ReversePass<'_, '_> {
    /// A short-circuited loop visited only a prefix. Convert the reversed
    /// ordinal of that prefix back to its original source binder.
    fn source_binders<'region>(
        &self,
        builder: &mut TypedProgramBuilder<'region>,
        ordinal: ProgramSlot<'region>,
        passes: ProgramSlot<'region>,
        provenance: Span,
    ) -> Result<Vec<ProgramSlot<'region>>, SolveProgramConstructionError> {
        let k = builder.load(ordinal, provenance)?;
        let n = builder.load(passes, provenance)?;
        let one = integer_constant(builder, 1, provenance)?;
        let remaining = builder.binary(SolveBinaryOperator::Subtract, n, k, provenance)?;
        let reversed = builder.binary(SolveBinaryOperator::Add, remaining, one, provenance)?;
        let reversed_slot = builder.declare_slot(
            SolveValueType::scalar(SolveScalarType::integer(builder.arithmetic)),
            SolveStorageClass::MethodLocal,
            SolveSlotAccess::ReadWrite,
            provenance,
        )?;
        builder.store(reversed_slot, reversed, provenance)?;
        source_binders(builder, self.fold.domain, &[reversed_slot], provenance)
    }

    /// The carried slots hold the carries' adjoints, then the Real captures'.
    fn build<'region>(
        &self,
        builder: &mut TypedProgramBuilder<'region>,
        (carried, captured): (&[ProgramSlot<'region>], &[ProgramSlot<'region>]),
        binders: &[ProgramSlot<'region>],
        outputs: &[ProgramSlot<'region>],
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let transition = self.fold.transition;
        let carry_count = self.fold.initial.len();
        let mut inputs = vec![None; carry_count];
        inputs.extend(present_inputs(self.present, captured));
        inputs.extend(binders.iter().copied().map(Some));
        let mut transition_outputs = Vec::with_capacity(transition.outputs().len());
        for output in transition.outputs() {
            transition_outputs.push(builder.declare_slot(
                output.clone(),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                provenance,
            )?);
        }
        let mut sweep = ReverseBuilder::region(
            transition,
            builder,
            &inputs,
            &transition_outputs,
            self.scope,
        )?;
        sweep.forward()?;
        let first_output = transition.inputs().len();
        for (position, &index) in self.carries.iter().enumerate() {
            let adjoint = sweep.builder.load(carried[position], provenance)?;
            sweep.slot_adjoints[first_output + index] = Some(adjoint);
            sweep.slot_guarded[first_output + index] = self.guard;
        }
        let captured_adjoints = &carried[self.carries.len()..];
        for (position, &index) in self.reals.iter().enumerate() {
            let running = sweep
                .builder
                .load(captured_adjoints[position], provenance)?;
            sweep.slot_adjoints[carry_count + index] = Some(running);
        }
        sweep.backward()?;
        for (position, &index) in self.carries.iter().enumerate() {
            let adjoint = match sweep.slot_adjoints[index] {
                Some(adjoint) => adjoint,
                None => sweep.zero(&transition.inputs()[index], provenance)?,
            };
            sweep
                .builder
                .store(outputs[position], adjoint, provenance)?;
        }
        let first_capture_output = self.carries.len();
        for (position, &index) in self.reals.iter().enumerate() {
            let total = match sweep.slot_adjoints[carry_count + index] {
                Some(total) => total,
                None => sweep
                    .builder
                    .load(captured_adjoints[position], provenance)?,
            };
            sweep
                .builder
                .store(outputs[first_capture_output + position], total, provenance)?;
        }
        Ok(())
    }
}

/// Replay `region`, whose inputs are the slot groups `inputs` in order.
fn replay_region<'region>(
    builder: &mut TypedProgramBuilder<'region>,
    region: &SolveProgramRegion,
    inputs: [&[ProgramSlot<'region>]; 3],
    outputs: &[ProgramSlot<'region>],
    scope: Scope<'_>,
) -> Result<(), SolveProgramConstructionError> {
    let inputs: Vec<_> = inputs.concat().into_iter().map(Some).collect();
    ReverseBuilder::region(region, builder, &inputs, outputs, scope)?.forward()
}

fn integer_constant<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    value: i64,
    provenance: Span,
) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
    let value = SolveValue::integer(builder.arithmetic, value)
        .map_err(|_| SolveProgramConstructionError::ProfileMismatch { provenance })?;
    builder.constant(value, provenance)
}
