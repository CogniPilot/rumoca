//! The one list of continuous refresh plans every owner loop walks.
//!
//! Each accessor destructures [`ContinuousRefreshOwners`] without `..`, so a
//! plan added to the owner set fails to compile here until it is listed, and
//! every loop that walks the plans through these accessors covers it.

use super::{ContinuousRefreshOwners, RefreshPlan};

impl ContinuousRefreshOwners {
    /// The fixed refresh plans with their labels, in issue order.
    pub(super) fn fixed_plans(&self) -> [(&'static str, &RefreshPlan); 5] {
        let Self {
            compact_projection: _,
            native_assignment: _,
            projection_affinities: _,
            algebraic,
            derivative,
            root,
            event,
            accepted_step_assertions,
            clock_events: _,
            exact_assignment_programs: _,
            exact_assignment_schedules: _,
            trial_sequence: _,
            root_after_derivative: _,
            root_after_algebraic: _,
            algebraic_after_derivative: _,
            clock_events_after_event: _,
        } = self;
        [
            ("algebraic", algebraic),
            ("derivative", derivative),
            ("root", root),
            ("event", event),
            ("accepted-step assertion", accepted_step_assertions),
        ]
    }

    /// The fixed refresh plans, mutably, in the order of [`Self::fixed_plans`],
    /// and the per-clock plans.
    fn split_plans_mut(&mut self) -> ([&mut RefreshPlan; 5], &mut Vec<RefreshPlan>) {
        let Self {
            compact_projection: _,
            native_assignment: _,
            projection_affinities: _,
            algebraic,
            derivative,
            root,
            event,
            accepted_step_assertions,
            clock_events,
            exact_assignment_programs: _,
            exact_assignment_schedules: _,
            trial_sequence: _,
            root_after_derivative: _,
            root_after_algebraic: _,
            algebraic_after_derivative: _,
            clock_events_after_event: _,
        } = self;
        (
            [algebraic, derivative, root, event, accepted_step_assertions],
            clock_events,
        )
    }

    /// Every refresh plan: the fixed ones, then one per periodic clock.
    pub fn plans(&self) -> impl Iterator<Item = &RefreshPlan> {
        self.fixed_plans()
            .into_iter()
            .map(|(_, plan)| plan)
            .chain(self.clock_events.iter())
    }

    /// Every refresh plan, mutably, in the order of [`Self::plans`].
    pub(super) fn plans_mut(&mut self) -> impl Iterator<Item = &mut RefreshPlan> {
        let (fixed, clock_events) = self.split_plans_mut();
        fixed.into_iter().chain(clock_events.iter_mut())
    }
}
