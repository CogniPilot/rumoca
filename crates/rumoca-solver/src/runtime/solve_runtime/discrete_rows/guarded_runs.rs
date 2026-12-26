//! Stage guarded programs in issued order. Only independent neighbors
//! sharing the same row filter may read one unchanged private coordinate.

use super::*;

pub(super) struct GuardedRun {
    programs: std::ops::Range<usize>,
    values: Vec<f64>,
}

impl GuardedRun {
    pub(super) fn publish(
        &self,
        view: &ScalarExecutionView<'_>,
        overrides: &[(usize, f64)],
        y: &mut [f64],
        p: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        let mut changed = false;
        let mut rest = self.values.as_slice();
        for index in self.programs.clone() {
            let width = view.scalar.guarded_assignment_programs[index].output_count();
            let (values, remaining) = rest.split_at(width);
            changed |= view.apply_guarded_assignment_outputs(index, values, overrides, y, p)?;
            rest = remaining;
        }
        debug_assert!(rest.is_empty());
        Ok(changed)
    }
}

impl ScalarExecutionView<'_> {
    fn evaluate_guarded_run(
        &self,
        index: usize,
        point: RowEvalPoint<'_>,
        can_group: bool,
    ) -> Result<GuardedRun, RuntimeSolveError> {
        if can_group
            && let Some(code) = self.scalar.lifecycle()
            && let Some((end, values)) =
                code.guarded
                    .together(index, point, self.model.external_tables.as_slice())?
        {
            return Ok(GuardedRun {
                programs: index..end,
                values,
            });
        }
        let mut values = Vec::new();
        self.eval_guarded_assignment_outputs(index, point.y, point.p, point.t, &mut values)?;
        Ok(GuardedRun {
            programs: index..index + 1,
            values,
        })
    }

    pub(super) fn collect_guarded_discrete_row_values(
        &self,
        input: DiscreteSnapshotEvalInput<'_, '_, '_>,
        eval_p_cache: &mut EventEvalParamCache,
    ) -> Result<Vec<GuardedRun>, RuntimeSolveError> {
        let mut guarded_values = Vec::new();
        let ordered_clocked = self.clock_partition_owns_clocked_rows();
        // SOLVE-C58 / MLS §8.5: the equations active at one event instant are solved
        // simultaneously. Solve lowering issues each guarded producer before
        // every program that reads its current value, so evaluating the
        // programs in issued order over a working state that carries each
        // produced value forward gives every reader the instant's value; a
        // program with no such reader sees exactly the pass-entry state.
        let can_group = !input.scope.skip_solver_or_time_rows
            && input.eval_y.len() == self.model.problem.layout.y_scalars()
            && input.eval_p.len() == self.model.problem.layout.p_scalars()
            && !tracing::enabled!(target: "rumoca_solver::guarded_assignments", tracing::Level::TRACE);
        let frozen_entry = can_group && self.scalar.guarded_rows_read_frozen_entry;
        let mut work = None;
        let mut next = 0;
        for program_index in 0..self.scalar.guarded_assignment_programs.len() {
            if program_index < next
                || self.scalar.event_transaction_coverage.guarded_assignments[program_index]
            {
                continue;
            }
            let owner = &self.model.problem.discrete.guarded_assignments[program_index];
            if ordered_clocked && owner.is_clock_owned() {
                continue;
            }
            if input.scope.observation_only && !owner.observation_refresh() {
                continue;
            }
            if !input.scope.observation_only && reinitializes_between_passes(owner) {
                continue;
            }
            if input.scope.initialization_equations_only
                && owner.role() != solve::DiscreteRowRole::Equation
            {
                continue;
            }
            if input.scope.skip_solver_or_time_rows && row_reads_solver_or_time(owner.program()) {
                continue;
            }
            if !self.guarded_assignment_accepts_snapshot(program_index, input.snapshot, input.t)? {
                continue;
            }
            if work.is_none() && !frozen_entry {
                work = Some((
                    copy_runtime_values(input.eval_y, "guarded row work y")?,
                    copy_runtime_values(input.eval_p, "guarded row work p")?,
                ));
            }
            let (work_y, work_p) = work
                .as_ref()
                .map_or((input.eval_y, input.eval_p), |(y, p)| {
                    (y.as_slice(), p.as_slice())
                });
            let row_p = eval_p_cache.params(work_p);
            let overrides = input.snapshot.root_relation_overrides;
            let row_p_with_overrides;
            let targets = &self.model.problem.events.root_relation_memory_targets;
            let row_p = if frozen_entry {
                overridden_event_params(&mut eval_p_cache.overridden, targets, overrides, row_p)?
            } else if overrides.is_empty() {
                row_p
            } else {
                row_p_with_overrides =
                    event_eval_params_with_relation_overrides(targets, overrides, row_p)?;
                &row_p_with_overrides
            };
            let point = RowEvalPoint {
                y: work_y,
                p: row_p,
                t: input.t,
            };
            let run = self.evaluate_guarded_run(program_index, point, can_group)?;
            if let Some((work_y, work_p)) = work.as_mut() {
                run.publish(self, overrides, work_y, work_p)?;
            }
            next = run.programs.end;
            guarded_values.push(run);
        }
        Ok(guarded_values)
    }
}
