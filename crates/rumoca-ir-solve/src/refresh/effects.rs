//! Effects of a chart's issued continuous refresh and its event history.
use std::collections::BTreeSet;

use super::{ExactRefreshAssignmentSchedule, RefreshPlan, StagedRefreshStep};
use crate::{ContinuousStructuralArtifacts, PreParamSource, ScalarSlot, SolveLayout, SolveProblem};

/// Solver coordinates an assignment-only refresh can write, grouped into contiguous ranges.
pub struct DirectRefreshEffects {
    runs: Vec<[usize; 2]>,
    history_independent: bool,
}

impl DirectRefreshEffects {
    /// Each pair is the first coordinate and the number of coordinates to save.
    pub fn rollback_runs(&self) -> &[[usize; 2]] {
        &self.runs
    }
}

/// Packed snapshot of the solver coordinates a checked refresh may write.
pub struct RefreshRollback {
    runs: Vec<[usize; 2]>,
}

impl RefreshRollback {
    /// Pairs of source coordinate and length in packed snapshot order.
    pub fn runs(&self) -> &[[usize; 2]] {
        &self.runs
    }

    /// Exact storage required by the checked, disjoint write ranges.
    pub fn scalar_count(&self) -> usize {
        self.runs.iter().map(|run| run[1]).sum()
    }

    /// The slot a seed rescue restores for this source coordinate.
    pub fn snapshot_index(&self, coordinate: usize) -> Option<usize> {
        let mut offset = 0;
        for &[start, count] in &self.runs {
            if let Some(local) = coordinate.checked_sub(start)
                && local < count
            {
                return Some(offset + local);
            }
            offset += count;
        }
        None
    }
}

impl SolveProblem {
    /// Assignment-only algebraic remainder at the unchanged coordinate of a
    /// successful causal derivative evaluation. Reject any predecessor whose
    /// successful execution could have observable effects if repeated.
    pub fn accepted_endpoint_remainder(
        &self,
        structural: &ContinuousStructuralArtifacts,
    ) -> Option<Vec<StagedRefreshStep<'_>>> {
        let owners = &self.continuous.refresh_owners;
        let remainder = owners.algebraic_remainder_steps(structural)?;
        let derivative = owners.derivative();
        let before = owners
            .staged_refresh_steps(derivative, derivative.stage_schedule(structural))
            .ok()?;
        for step in before {
            let StagedRefreshStep::Assignments(schedule) = step else {
                return None;
            };
            for &id in schedule.program_ids() {
                let assignment = owners.exact_assignment_program(id)?;
                self.admit_endpoint_assignment(assignment)?;
            }
        }
        Some(remainder)
    }

    fn admit_endpoint_assignment(
        &self,
        assignment: &super::ExactRefreshAssignmentProgram,
    ) -> Option<()> {
        for (lane, &target) in assignment.target_indices().iter().enumerate() {
            if assignment.assignment_y_dependencies(lane)?.contains(target) {
                return None;
            }
        }
        let program = assignment.bind_source(&self.continuous.implicit_rhs).ok()?;
        crate::linear_op::program_effects::success_can_be_reused(program.source_prefix().ok()?)
            .then_some(())
    }

    /// Whether `program`'s source reads no history destination; `None` when
    /// the program is not bound to this problem's source.
    fn reads_no_history(
        &self,
        program: &super::ExactRefreshAssignmentProgram,
        history: &BTreeSet<usize>,
    ) -> Option<bool> {
        let bound = program.bind_source(&self.continuous.implicit_rhs).ok()?;
        Some(
            crate::program_parameter_indices(bound.source_prefix().ok()?)
                .iter()
                .all(|index| !history.contains(index)),
        )
    }
}

impl SolveProblem {
    /// Issue a snapshot covering assignments, projected unknowns, and every
    /// block a complete fallback may update. Only the selected refresh owner
    /// can grant the write footprint.
    pub fn refresh_rollback(
        &self,
        plan: &RefreshPlan,
        structural: &ContinuousStructuralArtifacts,
    ) -> Option<RefreshRollback> {
        let owners = &self.continuous.refresh_owners;
        let steps =
            if std::ptr::eq(plan, owners.algebraic()) || std::ptr::eq(plan, owners.derivative()) {
                owners
                    .staged_refresh_steps(plan, plan.stage_schedule(structural))
                    .ok()?
            } else if owners
                .algebraic_after_derivative()
                .is_some_and(|r| std::ptr::eq(plan, r.remainder()))
            {
                owners.algebraic_remainder_steps(structural)?
            } else {
                return None;
            };
        let blocks = self
            .continuous
            .algebraic_projection_plan
            .blocks
            .scalar_blocks();
        let mut targets = BTreeSet::new();
        let include_assignments = |schedule: &ExactRefreshAssignmentSchedule,
                                   targets: &mut BTreeSet<usize>|
         -> Option<()> {
            for &id in schedule.program_ids() {
                let program = owners.exact_assignment_program(id)?;
                program.bind_source(&self.continuous.implicit_rhs).ok()?;
                targets.extend(program.target_indices().iter().copied());
            }
            Some(())
        };
        for &step in &steps {
            let schedule = match step {
                StagedRefreshStep::Assignments(schedule) => Some(schedule),
                StagedRefreshStep::Project {
                    block_index,
                    seeds,
                    seed_rows,
                } => {
                    let block = blocks.get(block_index)?;
                    targets.extend(super::projection_seed_rescue_targets(
                        plan.selected_rows(seed_rows),
                        block,
                    ));
                    seeds
                }
                StagedRefreshStep::ProjectComplete => None,
            };
            if let Some(schedule) = schedule {
                include_assignments(schedule, &mut targets)?;
            }
        }
        if !steps.is_empty() && !plan.causal_solution_certified {
            for &index in &plan.simultaneous_block_indices {
                targets.extend(blocks.get(index)?.y_indices.iter().copied());
            }
        }
        if targets
            .last()
            .is_some_and(|&last| last >= self.layout.y_scalars())
        {
            return None;
        }
        Some(RefreshRollback {
            runs: contiguous_runs(targets),
        })
    }

    /// Describe the assignment-only refresh footprint and its history dependencies.
    /// Projection and fallback paths require their own rollback and history proofs.
    pub fn direct_refresh_effects(
        &self,
        plan: &RefreshPlan,
        structural: &ContinuousStructuralArtifacts,
    ) -> Option<DirectRefreshEffects> {
        let owners = &self.continuous.refresh_owners;
        if !std::ptr::eq(plan, owners.algebraic()) && !std::ptr::eq(plan, owners.derivative()) {
            return None;
        }
        let steps = owners
            .staged_refresh_steps(plan, plan.stage_schedule(structural))
            .ok()?;
        if !steps.is_empty() && !plan.causal_solution_certified {
            return None;
        }
        let history = self.solve_layout.pre_destinations();
        let mut history_independent = true;
        let mut targets = BTreeSet::new();
        for step in steps {
            let StagedRefreshStep::Assignments(schedule) = step else {
                return None;
            };
            for id in schedule.program_ids() {
                let program = owners.exact_assignment_program(*id)?;
                targets.extend(program.target_indices().iter().copied());
                history_independent = history_independent
                    && (history.is_empty() || self.reads_no_history(program, &history)?);
            }
        }
        Some(DirectRefreshEffects {
            runs: contiguous_runs(targets),
            history_independent,
        })
    }

    /// The exact assignment route of a successful algebraic refresh can be
    /// reused after the public observation rows write disjoint parameters.
    /// The executor must still repeat a refresh whose direct route did not
    /// finish, including one that returned successfully through projection.
    pub(crate) fn reuses_public_observation_refresh(
        &self,
        structural: &ContinuousStructuralArtifacts,
    ) -> bool {
        if self.discrete.observation_refresh_reads_y
            || self
                .continuous
                .reduced_chart_set
                .charts
                .iter()
                .any(|chart| chart.plan.is_some())
        {
            return false;
        }
        let Some(writes) = self
            .discrete
            .observation_refresh
            .iter()
            .enumerate()
            .filter(|&(_, selected)| *selected)
            .map(|(row, _)| match self.discrete.update_targets.get(row) {
                Some(ScalarSlot::P { index, .. }) => Some(*index),
                _ => None,
            })
            .collect::<Option<BTreeSet<_>>>()
        else {
            return false;
        };
        if writes.is_empty() {
            return false;
        }

        let owners = &self.continuous.refresh_owners;
        let plan = owners.algebraic();
        let Ok(steps) = owners.staged_refresh_steps(plan, plan.stage_schedule(structural)) else {
            return false;
        };
        let state_count = self.solve_layout.state_scalar_count();
        let checks_assignment = |&id| {
            let Some(assignment) = owners.exact_assignment_program(id) else {
                return false;
            };
            if assignment
                .target_indices()
                .iter()
                .any(|&index| index < state_count)
            {
                return false;
            }
            assignment
                .bind_source(&self.continuous.implicit_rhs)
                .ok()
                .and_then(|bound| bound.source_prefix().ok())
                .is_some_and(|prefix| {
                    crate::linear_op::program_effects::success_can_be_reused(prefix)
                        && crate::program_parameter_indices(prefix)
                            .iter()
                            .all(|index| !writes.contains(index))
                })
        };
        owners.assignments_replay_settled_coordinate(&steps)
            && steps.iter().all(|step| {
                let StagedRefreshStep::Assignments(schedule) = step else {
                    return false;
                };
                schedule.program_ids().iter().all(checks_assignment)
            })
    }

    /// The first derivative stage has only held-parameter dependencies and its
    /// outputs survive every subsequent assignment and integrator state write.
    /// Valid inside one trial sequence before any event or history commit.
    pub(crate) fn retains_static_trial_refresh(
        &self,
        structural: &ContinuousStructuralArtifacts,
    ) -> bool {
        let owners = &self.continuous.refresh_owners;
        let plan = owners.derivative();
        if !plan.causal_solution_certified
            || self.solve_layout.state_scalar_count() == 0
            || self
                .continuous
                .reduced_chart_set
                .charts
                .iter()
                .any(|chart| chart.plan.is_some())
        {
            return false;
        }
        let Ok(steps) = owners.staged_refresh_steps(plan, plan.stage_schedule(structural)) else {
            return false;
        };
        let Some((StagedRefreshStep::Assignments(prefix), suffix)) = steps.split_first() else {
            return false;
        };
        if prefix.sequence_id() != plan.static_causal_sequence {
            return false;
        }
        let targets = plan
            .static_causal_rows()
            .iter()
            .map(|row| row.target_index())
            .collect::<BTreeSet<_>>();
        !targets.is_empty()
            && targets
                .first()
                .is_some_and(|&first| first >= self.solve_layout.state_scalar_count())
            && suffix.iter().all(|step| {
                matches!(step, StagedRefreshStep::Assignments(schedule)
                if schedule.sequence_id() == plan.dynamic_causal_sequence)
            })
            && plan
                .dynamic_causal_rows()
                .iter()
                .all(|row| !targets.contains(&row.target_index()))
    }

    /// Once the checked static prefix is ready, a direct trial owns its
    /// dynamic scratch lanes until success, retry, or outer-step rollback.
    /// Each retry must write these lanes before reading them.
    pub(crate) fn replayable_trial_assignments(
        &self,
        structural: &ContinuousStructuralArtifacts,
    ) -> bool {
        let owners = &self.continuous.refresh_owners;
        let plan = owners.derivative();
        let state_count = self.solve_layout.state_scalar_count();
        plan.dynamic_causal_rows()
            .iter()
            .all(|row| row.target_index() >= state_count)
            && owners
                .staged_refresh_steps(plan, plan.stage_schedule(structural))
                .is_ok_and(|steps| owners.assignments_replay_settled_coordinate(&steps))
    }

    /// The integrator has settled this chart and subsequently advanced only pre() lanes.
    /// The caller must invalidate the settled state at an event, input write or new time/state.
    pub fn projection_valid_after_history_copy(
        &self,
        structural: &ContinuousStructuralArtifacts,
    ) -> bool {
        let owners = &self.continuous.refresh_owners;
        !self
            .continuous
            .reduced_chart_set
            .charts
            .iter()
            .any(|chart| chart.plan.is_some())
            && self
                .direct_refresh_effects(owners.algebraic(), structural)
                .is_some_and(|effects| effects.history_independent)
    }
}

fn contiguous_runs(targets: BTreeSet<usize>) -> Vec<[usize; 2]> {
    let mut runs: Vec<[usize; 2]> = Vec::new();
    for target in targets {
        if let Some([first, len]) = runs.last_mut()
            && target - *first == *len
        {
            *len += 1;
        } else {
            runs.push([target, 1]);
        }
    }
    runs
}

impl SolveLayout {
    fn pre_destinations(&self) -> BTreeSet<usize> {
        self.pre_param_bindings
            .iter()
            .map(|binding| binding.dest_p_index)
            .collect()
    }

    /// Between events and external writes, repeated copies of unchanged P sources are
    /// idempotent only if none is overwritten by another history binding.
    pub fn repeatable_parameter_history(&self) -> bool {
        let targets = self.pre_destinations();
        !targets.is_empty() && self.pre_param_bindings.iter().all(|binding| {
            matches!(binding.source, PreParamSource::P { index } if !targets.contains(&index))
        })
    }
}
