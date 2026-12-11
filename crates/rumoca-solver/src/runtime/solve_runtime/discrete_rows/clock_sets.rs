//! The periodic clocks that own the issued clock-partition steps.

use rumoca_ir_solve as solve;

/// Append `clock` to `clocks` if it is not already present.
///
/// The partition order is small and already deterministic, so a linear check
/// keeps first-seen order without a second index.
fn push_unique_clock(clocks: &mut Vec<solve::PeriodicClockId>, clock: solve::PeriodicClockId) {
    if !clocks.contains(&clock) {
        clocks.push(clock);
    }
}

/// The periodic clocks the issued clock-partition order carries, in issued
/// order and deduplicated.
pub(in crate::runtime::solve_runtime) fn clock_partition_clocks(
    discrete: &solve::DiscreteSolveSystem,
) -> Vec<solve::PeriodicClockId> {
    let mut clocks = Vec::new();
    for step in &discrete.clock_partition_order {
        for clock in clock_partition_step_clocks(discrete, *step) {
            push_unique_clock(&mut clocks, clock);
        }
    }
    clocks
}

/// The periodic clocks that own one issued step: one for a row or structured
/// producer, each of a guarded owner's or a transaction's, none for an
/// intermediate refresh.
fn clock_partition_step_clocks(
    discrete: &solve::DiscreteSolveSystem,
    step: solve::ClockPartitionStep,
) -> Vec<solve::PeriodicClockId> {
    match step {
        solve::ClockPartitionStep::ScalarRows { start_row, .. } => discrete
            .clock_owners
            .get(start_row)
            .copied()
            .flatten()
            .into_iter()
            .collect(),
        solve::ClockPartitionStep::GuardedAssignment { program_index } => discrete
            .guarded_assignments
            .get(program_index)
            .map(|program| program.clock_owners().to_vec())
            .unwrap_or_default(),
        solve::ClockPartitionStep::StructuredUpdate { update_index } => discrete
            .structured_updates
            .get(update_index)
            .and_then(|update| update.clock_owner)
            .into_iter()
            .collect(),
        solve::ClockPartitionStep::EventTransaction { program_index } => discrete
            .event_transactions
            .get(program_index)
            .map(|transaction| transaction.clock_owners().to_vec())
            .unwrap_or_default(),
        solve::ClockPartitionStep::Intermediate { .. } => Vec::new(),
    }
}
