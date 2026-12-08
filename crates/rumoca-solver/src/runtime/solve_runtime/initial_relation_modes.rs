//! Initialization refresh through held relation modes (SPEC_0022 EQN-041).
//!
//! A relation is literal at every initialization iterate, so a block that
//! reads one has a residual that is only piecewise smooth. Its Newton step is
//! taken from one side of the relation and can end on the other, where the
//! linearization that proposed it does not hold; when no fraction of the step
//! lowers the residual the block stays where it started, although the model
//! has a solution on the far side. A check valve seeded closed while its
//! boundary conditions open it is the standard case.
//!
//! The solve then follows the iteration of S. E. Mattsson, M. Otter and
//! H. Elmqvist, "Modelica Hybrid Modeling and Efficient Simulation",
//! Proceedings of the 38th IEEE Conference on Decision and Control, 1999,
//! section 4 (mixed systems of equations): hold every relation on the side of
//! the current iterate, solve the smooth system that leaves, take the
//! relations of its solution, and repeat until they agree with the sides
//! held. At that point the held system and the literal one are the same
//! equations, which the literal refresh then certifies.

use super::*;

impl ScalarExecutionView<'_> {
    /// Refresh `plan` at the initialization instant by iterating the relation
    /// modes, after its literal refresh did not converge.
    ///
    /// `Ok(true)` leaves the certified solution of the literal system in
    /// `args.solver_y`. `Ok(false)` means the iteration reached no such
    /// solution and restores the incoming coordinate, so the caller reports
    /// the literal refresh's own failure.
    pub(super) fn refresh_through_held_relation_modes(
        &self,
        plan: &solve::RefreshPlan,
        args: RefreshSlotArgs<'_>,
    ) -> Result<bool, RuntimeSolveError> {
        let Some(initial) = self.literal_relation_mode_index(args.params) else {
            return Ok(false);
        };
        let incoming =
            support::copy_runtime_values(args.solver_y, "held relation mode coordinate")?;
        let solver_y = &mut *args.solver_y;
        let settled = self.iterate_held_relation_modes(
            plan,
            initial,
            RefreshSlotArgs {
                solver_y: &mut *solver_y,
                ..args
            },
        );
        match settled {
            Ok(true) => {
                crate::runtime::fallbacks::note_initial_relation_modes();
                Ok(true)
            }
            Ok(false) => {
                solver_y.copy_from_slice(&incoming);
                Ok(false)
            }
            Err(error) => {
                solver_y.copy_from_slice(&incoming);
                match error {
                    RuntimeSolveError::CompiledExecution { .. } => Err(error),
                    // The literal refresh's failure names the system that has
                    // no solution here; this iteration's own does not.
                    _ => Ok(false),
                }
            }
        }
    }

    /// Whether the iteration left the certified literal solution in
    /// `args.solver_y`; the coordinate is unspecified otherwise.
    fn iterate_held_relation_modes(
        &self,
        plan: &solve::RefreshPlan,
        initial: usize,
        args: RefreshSlotArgs<'_>,
    ) -> Result<bool, RuntimeSolveError> {
        let RefreshSlotArgs {
            t,
            solver_y,
            params,
            tol,
            max_iters,
            certify_coordinates,
        } = args;
        let mut held = support::copy_runtime_values(params, "held relation mode parameters")?;
        // Outside initialization a relation reads its memory; clearing the
        // mode in this copy selects that read for the refreshes below.
        held[initial] = 0.0;
        let roots = self.eval_root_conditions_from_solver_y(t, solver_y, &held)?;
        self.update_root_relation_memory_from_values(&roots, &mut held, &[])?;
        for _ in 0..max_iters {
            self.refresh_slots_at_relation_modes(
                plan,
                RefreshSlotArgs {
                    t,
                    solver_y: &mut *solver_y,
                    params: &held,
                    tol,
                    max_iters,
                    certify_coordinates,
                },
            )?;
            let roots = self.eval_root_conditions_from_solver_y(t, solver_y, &held)?;
            if self.update_root_relation_memory_from_values(&roots, &mut held, &[])? {
                continue;
            }
            self.refresh_slots_at_relation_modes(
                plan,
                RefreshSlotArgs {
                    t,
                    solver_y,
                    params,
                    tol,
                    max_iters,
                    certify_coordinates,
                },
            )?;
            return Ok(true);
        }
        Ok(false)
    }

    /// The parameter slot that makes relations literal, when `params` is an
    /// initialization vector of a model that owns relation memory.
    fn literal_relation_mode_index(&self, params: &[f64]) -> Option<usize> {
        let events = &self.model.problem.events;
        if events
            .root_relation_memory_targets
            .iter()
            .all(Option::is_none)
            || !self.initial_event_flag(params)
        {
            return None;
        }
        self.model
            .problem
            .solve_layout
            .initial_event_parameter_index
    }
}
