//! Checked input equality for successful guarded inner-settle passes.

use std::ops::Range;

use serde::Serialize;

use crate::{
    DiscreteRowRole, GuardedAssignmentProgram, IndexIntervals, LinearOp, LinearOpSliceKind,
    ScalarSlot, SolveProblem, SolveVisitor, TensorInputKind,
};

#[derive(Debug, Serialize)]
pub(super) struct GuardedSettleReplay {
    activation: usize,
    scalar_count: usize,
    reads: Vec<ReadRun>,
}

#[derive(Debug, Serialize)]
struct ReadRun {
    column: &'static str,
    index: usize,
    count: usize,
    packed: usize,
}

impl GuardedSettleReplay {
    /// Every guarded writer runs on this one clock. Nothing else in the inner
    /// settle pass writes its outputs. With binding parameters already clean,
    /// equal bits in the captured read runs preserve a successful result and
    /// the settled outputs, even when an algebraic projection precedes the
    /// next pass. Other owners and the convergence checks still run.
    pub(super) fn derive(problem: &SolveProblem) -> Option<Self> {
        let discrete = &problem.discrete;
        let [activation] = problem.clocks.activation_parameter_indices.as_slice() else {
            return None;
        };
        let clock = problem.clocks.periodic_clock_id(0)?;
        let guards = &discrete.guarded_assignments;
        if problem.clocks.periodic_event_schedules.len() != 1
            || guards.is_empty()
            || guards.iter().any(|guard| {
                guard.clock_owner() != Some(clock) || guard.role() != DiscreteRowRole::Equation
            })
        {
            return None;
        }
        exclusive_guard_writes(problem, *activation)?;
        let reads = GuardedReads::derive(guards)?;
        let mutable = problem.event_iteration_parameters();
        let parameters = IndexIntervals::of(
            reads
                .p
                .into_iter()
                .flat_map(|range| mutable.range(range).copied()),
        );
        let solver_coordinates = IndexIntervals::of_intervals(
            reads
                .y
                .into_iter()
                .filter(|range| !range.is_empty())
                .map(|range| range.start..=range.end - 1),
        );
        let mut replay = Self {
            activation: *activation,
            scalar_count: 0,
            reads: Vec::new(),
        };
        replay.capture("p", &parameters, problem.layout.p_scalars())?;
        replay.capture("y", &solver_coordinates, problem.layout.y_scalars())?;
        Some(replay)
    }

    fn capture(
        &mut self,
        column: &'static str,
        indices: &IndexIntervals,
        capacity: usize,
    ) -> Option<()> {
        // Limit the extra C stack frame for this optional execution plan.
        const MAX_SNAPSHOT_SCALARS: usize = 256;
        for range in indices.intervals() {
            let (start, end) = range.into_inner();
            if end >= capacity {
                return None;
            }
            let count = end - start + 1;
            let packed = self.scalar_count;
            self.scalar_count = packed.checked_add(count)?;
            if self.scalar_count > MAX_SNAPSHOT_SCALARS {
                return None;
            }
            self.reads.push(ReadRun {
                column,
                index: start,
                count,
                packed,
            });
        }
        Some(())
    }
}

fn exclusive_guard_writes(problem: &SolveProblem, activation: usize) -> Option<()> {
    let discrete = &problem.discrete;
    let guarded = disjoint_guarded_parameter_writes(&discrete.guarded_assignments)?;
    let mut writes = discrete
        .update_targets
        .iter()
        .chain(&discrete.runtime_assignment_targets)
        .chain(problem.events.root_relation_memory_targets.iter().flatten());
    let is_guarded = |index| guarded.iter().any(|range| range.contains(&index));
    (!is_guarded(activation)
        && writes.all(|slot| {
            !matches!(*slot, ScalarSlot::P { index, .. } if index == activation || is_guarded(index))
        }))
    .then_some(())
}

pub(super) fn disjoint_guarded_parameter_writes(
    guards: &[GuardedAssignmentProgram],
) -> Option<Vec<Range<usize>>> {
    let mut guarded = guards
        .iter()
        .flat_map(|owner| owner.target_ranges())
        .map(|range| match range.base() {
            ScalarSlot::P { index, .. } => Some(index..index.checked_add(range.count())?),
            _ => None,
        })
        .collect::<Option<Vec<_>>>()?;
    guarded.sort_unstable_by_key(|range| range.start);
    (!guarded.windows(2).any(|pair| pair[0].end > pair[1].start)).then_some(guarded)
}

#[derive(Default)]
pub(super) struct GuardedReads {
    pub(super) p: Vec<Range<usize>>,
    pub(super) y: Vec<Range<usize>>,
}

impl GuardedReads {
    pub(super) fn derive(guards: &[GuardedAssignmentProgram]) -> Option<Self> {
        let mut reads = Self::default();
        for (program_index, guard) in guards.iter().enumerate() {
            if !crate::linear_op::program_effects::success_can_be_reused(guard.program()) {
                return None;
            }
            reads
                .visit_linear_op_slice(
                    LinearOpSliceKind::GuardedAssignmentProgram {
                        program_index,
                        span: guard.span(),
                    },
                    guard.program(),
                )
                .ok()?;
        }
        Some(reads)
    }
}

impl SolveVisitor for GuardedReads {
    type Error = ();

    fn visit_linear_op_slice(
        &mut self,
        kind: LinearOpSliceKind,
        operations: &[LinearOp],
    ) -> Result<(), Self::Error> {
        for operation in operations {
            if let LinearOp::FunctionConditional { program, .. } = operation {
                let mut reaches_fallback = true;
                for arm in &program.arms {
                    self.visit_linear_op_slice(kind, &arm.condition)?;
                    let decision = super::constant_boolean(&arm.condition);
                    if decision != Some(false) {
                        self.visit_linear_op_slice(kind, &arm.result)?;
                    }
                    if decision == Some(true) {
                        reaches_fallback = false;
                        break;
                    }
                }
                if reaches_fallback {
                    self.visit_linear_op_slice(kind, &program.fallback)?;
                }
            } else {
                crate::visitor::walk_linear_op_slice(self, kind, std::slice::from_ref(operation))?;
            }
        }
        Ok(())
    }

    fn visit_linear_op(
        &mut self,
        _: LinearOpSliceKind,
        _: usize,
        operation: &LinearOp,
    ) -> Result<(), Self::Error> {
        self.p
            .extend(crate::parameter_reads::parameter_read_range(operation));
        match *operation {
            LinearOp::LoadY { index, .. } => self.y.push(index..index.checked_add(1).ok_or(())?),
            LinearOp::TensorLoad {
                input: TensorInputKind::Y,
                input_start,
                count,
                ..
            } => self
                .y
                .push(input_start..input_start.checked_add(count).ok_or(())?),
            _ => {}
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use rumoca_core::{SourceId, Span};

    use super::*;
    use crate::{
        DiscreteEventPreMode, IntegratorHistoryEffect, PeriodicEventSchedule, VarLayout,
        scalar_slot_p,
    };

    fn fixture() -> SolveProblem {
        let mut problem = SolveProblem {
            layout: VarLayout::from_parts(Default::default(), 4, 8),
            ..Default::default()
        };
        problem.clocks.periodic_event_schedules =
            vec![PeriodicEventSchedule::from_seconds(0.02, 0.02).unwrap()];
        problem.clocks.activation_parameter_indices = vec![7];
        let clock = problem.clocks.periodic_clock_id(0);
        let provenance = Span::from_offsets(SourceId::from_source_name("guarded-replay.mo"), 0, 1)
            .require_provenance("guarded replay test")
            .unwrap();
        let guard = |op, destination| {
            GuardedAssignmentProgram::checked(
                vec![op, LinearOp::StoreOutput { src: 0 }],
                provenance,
                [(scalar_slot_p(destination), 1)],
                DiscreteRowRole::Equation,
                DiscreteEventPreMode::Fixed,
                false,
                IntegratorHistoryEffect::Preserve,
                clock,
            )
            .unwrap()
        };
        problem.discrete.guarded_assignments = vec![
            guard(LinearOp::LoadY { dst: 0, index: 2 }, 6),
            guard(LinearOp::LoadP { dst: 0, index: 6 }, 5),
            guard(LinearOp::LoadP { dst: 0, index: 1 }, 4),
        ];
        problem
    }

    #[test]
    fn snapshot_covers_solver_values_and_changing_clock_feedback() {
        let problem = fixture();
        let replay = GuardedSettleReplay::derive(&problem).unwrap();
        assert_eq!(replay.activation, 7);
        assert_eq!(replay.scalar_count, 2);
        assert_eq!(
            replay
                .reads
                .iter()
                .map(|read| (read.column, read.index, read.count, read.packed))
                .collect::<Vec<_>>(),
            [("p", 6, 1, 0), ("y", 2, 1, 1)],
        );
    }

    #[test]
    fn a_competing_write_or_clock_alias_cannot_claim_replay() {
        let mut problem = fixture();
        problem.discrete.runtime_assignment_targets = vec![scalar_slot_p(5)];
        assert!(GuardedSettleReplay::derive(&problem).is_none());
        problem.discrete.runtime_assignment_targets.clear();

        problem.events.root_relation_memory_targets = vec![Some(scalar_slot_p(4))];
        assert!(GuardedSettleReplay::derive(&problem).is_none());
        problem.events.root_relation_memory_targets.clear();

        problem.clocks.activation_parameter_indices = vec![6];
        assert!(GuardedSettleReplay::derive(&problem).is_none());
    }
}
