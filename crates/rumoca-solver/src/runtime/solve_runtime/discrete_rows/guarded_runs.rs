//! Stage guarded programs in issued order. Only independent neighbors
//! sharing the same row filter may read one unchanged private coordinate.

use super::*;

use crate::runtime::solve_events::apply_relation_overrides_to_params;
use std::ops::Range;

#[derive(Default)]
pub(super) struct GuardedRuns {
    runs: Vec<GuardedRun>,
    outputs: Vec<f64>,
}

struct GuardedRun {
    programs: Range<usize>,
    outputs: Range<usize>,
}

impl GuardedRun {
    fn publish(
        &self,
        data: &[f64],
        view: &ScalarExecutionView<'_>,
        overrides: &[(usize, f64)],
        y: &mut [f64],
        p: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        let mut changed = false;
        let mut rest = &data[self.outputs.clone()];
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

impl GuardedRuns {
    pub(super) fn publish(
        &self,
        view: &ScalarExecutionView<'_>,
        overrides: &[(usize, f64)],
        y: &mut [f64],
        p: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        let mut changed = false;
        for run in &self.runs {
            changed |= run.publish(&self.outputs, view, overrides, y, p)?;
        }
        Ok(changed)
    }

    fn reserve(&mut self, view: &ScalarExecutionView<'_>) -> Result<(), RuntimeSolveError> {
        let programs = &view.scalar.guarded_assignment_programs;
        let width = programs
            .iter()
            .try_fold(0usize, |sum, program| {
                sum.checked_add(program.output_count())
            })
            .ok_or_else(|| RuntimeSolveError::solve_ir("guarded result count overflows"))?;
        reserve_runtime_vec_capacity(&mut self.outputs, width, "guarded outputs")?;
        reserve_runtime_vec_capacity(&mut self.runs, programs.len(), "guarded runs")
    }

    fn evaluate(
        &mut self,
        view: &ScalarExecutionView<'_>,
        index: usize,
        point: RowEvalPoint<'_>,
        can_group: bool,
        single: &mut Vec<f64>,
    ) -> Result<GuardedRun, RuntimeSolveError> {
        if self.runs.is_empty() {
            self.reserve(view)?;
        }
        let offset = self.outputs.len();
        let end = if can_group
            && let Some(code) = view.scalar.lifecycle()
            && let Some(end) = code.guarded.append(
                index,
                point,
                view.model.external_tables.as_slice(),
                &mut self.outputs,
            )? {
            end
        } else {
            view.eval_guarded_assignment_outputs(index, point.y, point.p, point.t, single)?;
            self.outputs.extend_from_slice(single);
            index + 1
        };
        Ok(GuardedRun {
            programs: index..end,
            outputs: offset..self.outputs.len(),
        })
    }
}

impl ScalarExecutionView<'_> {
    pub(super) fn collect_guarded_discrete_row_values(
        &self,
        input: DiscreteSnapshotEvalInput<'_, '_, '_>,
        eval_p_cache: &mut EventEvalParamCache,
    ) -> Result<GuardedRuns, RuntimeSolveError> {
        let mut staged = GuardedRuns::default();
        let mut single = Vec::new();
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
            let overrides = input.snapshot.root_relation_overrides;
            let targets = &self.model.problem.events.root_relation_memory_targets;
            let (work_y, row_p) = if let Some((y, p)) = work.as_mut() {
                // Each producer sees the previous writes plus all relation
                // overrides, in their original order even for shared targets.
                apply_relation_overrides_to_params(targets, overrides, p);
                (y.as_slice(), p.as_slice())
            } else {
                let base = eval_p_cache.params(input.eval_p);
                let p = overridden_event_params(
                    &mut eval_p_cache.overridden,
                    targets,
                    overrides,
                    base,
                )?;
                (input.eval_y, p)
            };
            let point = RowEvalPoint {
                y: work_y,
                p: row_p,
                t: input.t,
            };
            let run = staged.evaluate(self, program_index, point, can_group, &mut single)?;
            if let Some((work_y, work_p)) = work.as_mut() {
                run.publish(&staged.outputs, self, overrides, work_y, work_p)?;
            }
            next = run.programs.end;
            staged.runs.push(run);
        }
        Ok(staged)
    }
}
