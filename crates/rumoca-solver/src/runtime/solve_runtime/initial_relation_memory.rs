//! Relation truth at the current simultaneous initialization solution.

use super::*;

impl ScalarExecutionView<'_> {
    /// The root refresh's certified remainder after the algebraic refresh,
    /// when the initialization projection settles the algebraic refresh
    /// itself (its continuation re-solves that refresh at every continuation
    /// value, so it has run at the final one).
    fn algebraic_settled_root_remainder(&self) -> Option<&solve::RefreshRemainderRelation> {
        let projection_settles_algebraics = self
            .scalar
            .initial_continuation
            .as_ref()
            .is_some_and(InitialContinuationCoverage::drives_algebraic_refresh);
        projection_settles_algebraics
            .then_some(self.scalar.root_refresh_after_algebraic.as_ref())
            .flatten()
    }

    pub(super) fn refresh_initial_relation_memory(
        &self,
        t: f64,
        y: &mut [f64],
        p: &mut [f64],
        tol: f64,
        max_iters: usize,
    ) -> Result<bool, RuntimeSolveError> {
        if self
            .model
            .problem
            .events
            .root_relation_memory_targets
            .iter()
            .all(Option::is_none)
        {
            return Ok(false);
        }
        // The no-continuation projection can leave algebraics unvisited. Settle
        // the issued root cone on this same geometry; reconstructing from state
        // starts would discard a root that homotopy has already selected.
        //
        // When the continuation drives the algebraic refresh, the projection
        // has just settled those coordinates through their owner, so only the
        // construction-certified remainder of the root refresh is still owed.
        // Solving the settled coordinates a second time, by a separately torn
        // plan, returns them only to that plan's own accuracy, and the
        // initialization fixed point then never sees the geometry come to rest.
        let before = support::copy_runtime_values(y, "initial relation geometry")?;
        let args = RefreshSlotArgs {
            t,
            solver_y: y,
            params: p,
            tol,
            max_iters,
            certify_coordinates: true,
        };
        match self.algebraic_settled_root_remainder() {
            Some(relation) => self.refresh_root_remainder(relation, args)?,
            None => self.refresh_slots_with_plan(&self.scalar.root_refresh, args)?,
        }
        let roots = self.eval_root_conditions_from_solver_y(t, y, p)?;
        let memory_changed = self.update_root_relation_memory_from_values(&roots, p, &[])?;
        Ok(memory_changed || crate::runtime_values_changed(&before, y, tol))
    }
}
