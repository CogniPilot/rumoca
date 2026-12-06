//! The settle of unclocked rows that precedes a clock's rows at a tick.

use super::{
    DiscretePreSnapshot, DiscreteRowsSettleInput, EventUpdateRowFilter, ProjectAlgebraics,
    RuntimeSolveError, ScalarExecutionView,
};

impl ScalarExecutionView<'_> {
    /// Settle the rows no clock owns before a clock's rows execute at a tick.
    /// Returns whether a pass changed a value.
    ///
    /// MLS §8.5: the equations active at one event instant hold together.
    /// A tick's rows execute once, over the values their pass enters with;
    /// an unclocked equation that sets its target at the tick's own instant
    /// (`when time >= c`, a table's step) must have done so by then, or the
    /// tick reads the value of before the instant and its result is one
    /// period late. So what no clock owns settles first, as it does before
    /// the phase-zero tick of the initial event.
    pub(super) fn settle_unowned_rows_before_a_tick(
        &self,
        snapshot: &DiscretePreSnapshot<'_>,
        input: &mut DiscreteRowsSettleInput<'_>,
        project_algebraics: &mut ProjectAlgebraics<'_>,
    ) -> Result<bool, RuntimeSolveError> {
        let first_pass_of_a_tick = snapshot.event_iteration == 0
            && snapshot.row_filter == EventUpdateRowFilter::All
            && self.clock_partition_ticks_at(input.t)?;
        if !first_pass_of_a_tick {
            return Ok(false);
        }
        let unowned = DiscretePreSnapshot {
            row_filter: EventUpdateRowFilter::UnownedOnly,
            root_relation_overrides: snapshot.root_relation_overrides,
            event_iteration: 0,
        };
        let mut changed_any = false;
        for _ in 0..self.event_schedule().fixed_point_cap() {
            if !self.run_settle_pass(&unowned, input, project_algebraics)? {
                break;
            }
            changed_any = true;
        }
        Ok(changed_any)
    }
}
