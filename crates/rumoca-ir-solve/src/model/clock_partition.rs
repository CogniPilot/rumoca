//! Validation of the SPEC_0040 SOLVE-C57 issued clock-partition order.
//!
//! The order is a construction-issued value: the runtime replays it and never
//! reconstructs membership from targets, names, spans, provenance, or program
//! shape. This module is the one place that checks the value is well formed,
//! kept beside [`DiscreteSolveSystem`] rather than inside it so the discrete
//! system stays a shape declaration.

use super::{
    ClockPartitionStep, DiscreteRowRole, DiscreteSolveSystem, EventTransactionProducerOwner,
    SolveProblem,
};
use crate::{ContinuousStructuralArtifacts, SolveProblemShapeContractError};

/// One flag per clock-partition producer, used both for the transaction-owned
/// exclusion set and for the coverage the issued order claims.
struct ClockPartitionOwnerMask {
    rows: Vec<bool>,
    guarded: Vec<bool>,
    structured: Vec<bool>,
    transactions: Vec<bool>,
    intermediates: Vec<bool>,
}

impl ClockPartitionOwnerMask {
    fn sized_for(discrete: &DiscreteSolveSystem) -> Self {
        Self {
            rows: vec![false; discrete.rhs.len()],
            guarded: vec![false; discrete.guarded_assignments.len()],
            structured: vec![false; discrete.structured_updates.len()],
            transactions: vec![false; discrete.event_transactions.len()],
            intermediates: vec![false; discrete.clock_partition_intermediates.len()],
        }
    }

    fn claim_transaction_owner(
        &mut self,
        owner: EventTransactionProducerOwner,
        scalars: usize,
        row_count: usize,
    ) -> Result<(), SolveProblemShapeContractError> {
        match owner {
            EventTransactionProducerOwner::ScalarRows { start_row } => {
                let end = start_row
                    .checked_add(scalars)
                    .filter(|&end| end <= row_count)
                    .ok_or_else(|| {
                        order_error(start_row, "transaction scalar coverage overflows")
                    })?;
                self.rows[start_row..end].fill(true);
            }
            EventTransactionProducerOwner::StructuredUpdate { update_index } => {
                *self.structured.get_mut(update_index).ok_or_else(|| {
                    order_error(update_index, "transaction structured owner out of bounds")
                })? = true;
            }
            EventTransactionProducerOwner::GuardedAssignment { program_index, .. } => {
                *self.guarded.get_mut(program_index).ok_or_else(|| {
                    order_error(program_index, "transaction guarded owner out of bounds")
                })? = true;
            }
        }
        Ok(())
    }
}

/// Claim the one issued step of an intermediate-definition refresh row.
fn admit_intermediate_step(
    row: usize,
    covered: &mut ClockPartitionOwnerMask,
) -> Result<(), SolveProblemShapeContractError> {
    let claimed = covered
        .intermediates
        .get_mut(row)
        .ok_or_else(|| order_error(row, "intermediate step out of bounds"))?;
    if std::mem::replace(claimed, true) {
        return Err(order_error(row, "intermediate row scheduled twice"));
    }
    Ok(())
}

/// One typed contract error shape for every clock-partition order failure.
fn order_error(row: usize, detail: &'static str) -> SolveProblemShapeContractError {
    SolveProblemShapeContractError::DiscreteCertificate {
        context: "clock_partition_order",
        row,
        detail,
        span: None,
    }
}

impl SolveProblem {
    /// Certificate for committing one clocked event pass without repeating it.
    ///
    /// The construction-issued clock partition already orders every clocked
    /// producer. This predicate admits only the case where that order is the
    /// complete action of one periodic clock: no event roots, no dynamic time
    /// events, no event transactions or structured updates, no clocked history
    /// bindings, and no unclocked equation rows. Condition memories may remain;
    /// they are updated at event commit and do not participate in the pass.
    pub fn single_pass_clock_partition(&self) -> bool {
        self.events.root_conditions.output_count() == 0 && self.single_pass_periodic_owners()
    }

    /// Whether the clock and discrete owners admit a single periodic pass.
    /// The caller owns admission of its event root projection.
    pub fn single_pass_periodic_owners(&self) -> bool {
        let clocks = &self.clocks;
        let events = &self.events;
        let discrete = &self.discrete;
        if crate::solve_has_runtime_events(self)
            || clocks.periodic_event_schedules.len() != 1
            || !events.scheduled_root_conditions.is_empty()
            || !events.dynamic_time_event_rhs.is_empty()
            || !events.dynamic_time_event_names.is_empty()
            || !discrete.event_transactions.is_empty()
            || !discrete.structured_rhs.is_empty()
            || !discrete.structured_updates.is_empty()
            || !discrete.clock_partition_intermediates.is_empty()
            || discrete.clock_owners.iter().any(Option::is_some)
            || discrete.row_roles.iter().any(|role| {
                !matches!(
                    role,
                    DiscreteRowRole::ConditionMemory | DiscreteRowRole::PulseConditionMemory
                )
            })
            || !discrete.runtime_assignment_targets.is_empty()
            || self
                .solve_layout
                .pre_param_bindings
                .iter()
                .any(|binding| binding.clock_schedule.is_some())
        {
            return false;
        }
        let Some(clock) = clocks.periodic_clock_id(0) else {
            return false;
        };
        if discrete
            .guarded_assignments
            .iter()
            .any(|program| program.clock_owners() != [clock])
            || discrete.validate_clock_partition_order().is_err()
        {
            return false;
        }
        let mut covered = vec![false; discrete.guarded_assignments.len()];
        for step in &discrete.clock_partition_order {
            let ClockPartitionStep::GuardedAssignment { program_index } = step else {
                return false;
            };
            let Some(slot) = covered.get_mut(*program_index) else {
                return false;
            };
            if std::mem::replace(slot, true) {
                return false;
            }
        }
        covered.into_iter().all(|value| value)
    }

    /// ME-CLOCK-001 (SPEC_0044): certificate for the clocked tick step.
    ///
    /// The single periodic pass is the complete event iteration
    /// ([`Self::single_pass_clock_partition`]), no static instant can share or
    /// precede the tick, the component has no continuous state, its event
    /// commit has no post-commit assignment, and the algebraic refresh is a
    /// function of parameter values alone (ME-NUM-011). A Co-Simulation step
    /// whose first time event is the clock's due tick then reduces to the
    /// stateless end point, the tick's event and a tick-free remainder; the
    /// root scan, indicator domains and interval refinement have nothing to
    /// observe.
    pub(crate) fn clocked_tick_step(&self, structural: &ContinuousStructuralArtifacts) -> bool {
        self.single_pass_clock_partition()
            && self.events.scheduled_time_events.is_empty()
            && self.discrete.post_commit_assignment_targets.is_empty()
            && self.solve_layout.state_scalar_count() == 0
            && self.static_event_refresh(structural)
    }
}

impl DiscreteSolveSystem {
    /// Validate the SOLVE-C57 issued clock-partition order.
    ///
    /// Every clock-owned producer that is not owned by an event transaction
    /// must be named by exactly one step, no step may name an unclocked or
    /// transaction-owned producer, and every intermediate-definition row must
    /// be scheduled exactly once with a row-aligned work-state target and
    /// non-empty, canonical consumer-clock set.
    pub fn validate_clock_partition_order(&self) -> Result<(), SolveProblemShapeContractError> {
        let excluded = self.transaction_owned_producers()?;
        let covered = self.issued_step_coverage(&excluded)?;
        self.validate_clock_partition_coverage(&excluded, &covered)
    }

    /// Mark every producer a DAE-C21/SOLVE-C55 transaction owns: those are
    /// excluded from clock-partition admission, so they are neither schedulable
    /// nor required to carry a step.
    fn transaction_owned_producers(
        &self,
    ) -> Result<ClockPartitionOwnerMask, SolveProblemShapeContractError> {
        let mut mask = ClockPartitionOwnerMask::sized_for(self);
        for transaction in &self.event_transactions {
            for (target, owner) in transaction
                .targets()
                .iter()
                .zip(transaction.producer_owners())
            {
                let scalars = target.value_type().scalar_count() as usize;
                mask.claim_transaction_owner(*owner, scalars, self.rhs.len())?;
            }
        }
        Ok(mask)
    }

    /// Walk the issued order once, rejecting any step that names an unclocked
    /// or transaction-owned producer, or that schedules one twice.
    fn issued_step_coverage(
        &self,
        excluded: &ClockPartitionOwnerMask,
    ) -> Result<ClockPartitionOwnerMask, SolveProblemShapeContractError> {
        let mut covered = ClockPartitionOwnerMask::sized_for(self);
        for step in &self.clock_partition_order {
            match *step {
                ClockPartitionStep::ScalarRows { start_row, count } => {
                    self.admit_scalar_step(start_row, count, excluded, &mut covered)?;
                }
                ClockPartitionStep::GuardedAssignment { program_index } => {
                    self.admit_guarded_step(program_index, excluded, &mut covered)?;
                }
                ClockPartitionStep::StructuredUpdate { update_index } => {
                    self.admit_structured_step(update_index, excluded, &mut covered)?;
                }
                ClockPartitionStep::EventTransaction { program_index } => {
                    self.admit_transaction_step(program_index, &mut covered)?;
                }
                ClockPartitionStep::Intermediate { row } => {
                    admit_intermediate_step(row, &mut covered)?;
                }
            }
        }
        Ok(covered)
    }

    fn admit_scalar_step(
        &self,
        start_row: usize,
        count: usize,
        excluded: &ClockPartitionOwnerMask,
        covered: &mut ClockPartitionOwnerMask,
    ) -> Result<(), SolveProblemShapeContractError> {
        if count == 0 {
            return Err(order_error(start_row, "scalar step covers no rows"));
        }
        let end = start_row
            .checked_add(count)
            .filter(|&end| end <= self.rhs.len())
            .ok_or_else(|| order_error(start_row, "scalar step row overflow"))?;
        for row in start_row..end {
            if self.clock_owners[row].is_none() {
                return Err(order_error(row, "scalar step names an unclocked row"));
            }
            if excluded.rows[row] {
                return Err(order_error(
                    row,
                    "scalar step names a transaction-owned row",
                ));
            }
            if std::mem::replace(&mut covered.rows[row], true) {
                return Err(order_error(row, "scalar row scheduled twice"));
            }
        }
        Ok(())
    }

    fn admit_guarded_step(
        &self,
        program_index: usize,
        excluded: &ClockPartitionOwnerMask,
        covered: &mut ClockPartitionOwnerMask,
    ) -> Result<(), SolveProblemShapeContractError> {
        let owner = self
            .guarded_assignments
            .get(program_index)
            .ok_or_else(|| order_error(program_index, "guarded step out of bounds"))?;
        if !owner.is_clock_owned() {
            return Err(order_error(
                program_index,
                "guarded step names an unclocked owner",
            ));
        }
        if excluded.guarded[program_index] {
            return Err(order_error(
                program_index,
                "guarded step names a transaction-owned owner",
            ));
        }
        if std::mem::replace(&mut covered.guarded[program_index], true) {
            return Err(order_error(program_index, "guarded owner scheduled twice"));
        }
        Ok(())
    }

    fn admit_structured_step(
        &self,
        update_index: usize,
        excluded: &ClockPartitionOwnerMask,
        covered: &mut ClockPartitionOwnerMask,
    ) -> Result<(), SolveProblemShapeContractError> {
        let update = self
            .structured_updates
            .get(update_index)
            .ok_or_else(|| order_error(update_index, "structured step out of bounds"))?;
        if update.clock_owner.is_none() {
            return Err(order_error(
                update_index,
                "structured step names an unclocked owner",
            ));
        }
        if excluded.structured[update_index] {
            return Err(order_error(
                update_index,
                "structured step names a transaction-owned owner",
            ));
        }
        if std::mem::replace(&mut covered.structured[update_index], true) {
            return Err(order_error(
                update_index,
                "structured owner scheduled twice",
            ));
        }
        Ok(())
    }

    fn admit_transaction_step(
        &self,
        program_index: usize,
        covered: &mut ClockPartitionOwnerMask,
    ) -> Result<(), SolveProblemShapeContractError> {
        let transaction = self
            .event_transactions
            .get(program_index)
            .ok_or_else(|| order_error(program_index, "transaction step out of bounds"))?;
        if !transaction.is_clock_owned() {
            return Err(order_error(
                program_index,
                "transaction step names an unclocked owner",
            ));
        }
        if std::mem::replace(&mut covered.transactions[program_index], true) {
            return Err(order_error(
                program_index,
                "transaction owner scheduled twice",
            ));
        }
        Ok(())
    }

    /// Every clock-owned producer outside a transaction, and every issued
    /// intermediate row, must be scheduled exactly once.
    fn validate_clock_partition_coverage(
        &self,
        excluded: &ClockPartitionOwnerMask,
        covered: &ClockPartitionOwnerMask,
    ) -> Result<(), SolveProblemShapeContractError> {
        for (row, owner) in self.clock_owners.iter().enumerate() {
            if owner.is_some() && !excluded.rows[row] && !covered.rows[row] {
                return Err(order_error(
                    row,
                    "clock-owned scalar row has no issued step",
                ));
            }
        }
        for (program_index, owner) in self.guarded_assignments.iter().enumerate() {
            if owner.is_clock_owned()
                && !excluded.guarded[program_index]
                && !covered.guarded[program_index]
            {
                return Err(order_error(
                    program_index,
                    "clock-owned guarded owner has no issued step",
                ));
            }
        }
        for (update_index, update) in self.structured_updates.iter().enumerate() {
            if update.clock_owner.is_some()
                && !excluded.structured[update_index]
                && !covered.structured[update_index]
            {
                return Err(order_error(
                    update_index,
                    "clock-owned structured owner has no issued step",
                ));
            }
        }
        for (program_index, transaction) in self.event_transactions.iter().enumerate() {
            if transaction.is_clock_owned() && !covered.transactions[program_index] {
                return Err(order_error(
                    program_index,
                    "clock-owned transaction has no issued step",
                ));
            }
        }
        if let Some(row) = covered.intermediates.iter().position(|claimed| !claimed) {
            return Err(order_error(row, "intermediate row has no issued step"));
        }
        if self.clock_partition_intermediate_targets.len()
            != self.clock_partition_intermediates.len()
        {
            return Err(order_error(
                self.clock_partition_intermediate_targets.len(),
                "intermediate targets are not row-aligned",
            ));
        }
        if self.clock_partition_intermediate_clocks.len()
            != self.clock_partition_intermediates.len()
        {
            return Err(order_error(
                self.clock_partition_intermediate_clocks.len(),
                "intermediate consumer clocks are not row-aligned",
            ));
        }
        for (row, clocks) in self.clock_partition_intermediate_clocks.iter().enumerate() {
            if clocks.is_empty() {
                return Err(order_error(row, "intermediate consumer clock set is empty"));
            }
            if clocks
                .windows(2)
                .any(|pair| pair[0].index() >= pair[1].index())
            {
                return Err(order_error(
                    row,
                    "intermediate consumer clocks are not sorted and unique",
                ));
            }
        }
        Ok(())
    }
}
