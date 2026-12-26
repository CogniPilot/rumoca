use super::ScalarExecutionView;
use rumoca_eval_solve as solve_eval;
use rumoca_ir_solve as solve;

use crate::RuntimeSolveError;

use super::event_update::DiscretePreSnapshot;

/// The ordered guarded row walk can read its immutable entry when no
/// execution reads a preceding row's writes. Check complete execution reads
/// (including branch guards and checked effects), not only output dependencies.
pub(super) fn can_read_frozen_event_entry(discrete: &solve::DiscreteSolveSystem) -> bool {
    let ordered_clocked = !discrete.clock_partition_order.is_empty();
    let mut writes = GuardedWrites::default();
    discrete
        .guarded_assignments
        .iter()
        .filter(|owner| !(ordered_clocked && owner.is_clock_owned()))
        .all(|owner| writes.admit(owner))
}

#[derive(Default)]
pub(super) struct GuardedWrites {
    prior_y: solve::IndexIntervals,
    prior_p: solve::IndexIntervals,
}

impl GuardedWrites {
    /// Extend the independent prefix only while every executed read is
    /// disjoint from its writes. A failed proof ends this prefix.
    pub(super) fn admit(&mut self, owner: &solve::GuardedAssignmentProgram) -> bool {
        if !self.prior_y.is_empty()
            && !solve::StructuralPattern::derive_execution_y_dependency_ranges(
                owner.program(),
                Some(owner.span()),
            )
            .is_ok_and(|reads| reads.intersection(&self.prior_y).is_empty())
        {
            return false;
        }
        if !self.prior_p.is_empty()
            && !solve::StructuralPattern::derive_execution_p_dependency_ranges(
                owner.program(),
                Some(owner.span()),
            )
            .is_ok_and(|reads| reads.intersection(&self.prior_p).is_empty())
        {
            return false;
        }
        for range in owner.target_ranges() {
            let (writes, start) = match range.base() {
                solve::ScalarSlot::Y { index, .. } => (&mut self.prior_y, index),
                solve::ScalarSlot::P { index, .. } => (&mut self.prior_p, index),
                _ => return false,
            };
            let Some(end) = start.checked_add(range.count()) else {
                return false;
            };
            *writes = writes.union(&solve::IndexIntervals::range(start, end));
        }
        true
    }
}

impl ScalarExecutionView<'_> {
    pub(super) fn guarded_assignment_active_at(
        &self,
        program_index: usize,
        t: f64,
    ) -> Result<bool, RuntimeSolveError> {
        let owner = self.guarded_assignment_owner(program_index)?;
        if !owner.is_clock_owned() {
            return Ok(true);
        }
        // A program owned by several clocks (a `when`/`elsewhen` over
        // different periodic clocks) runs when any of them ticks; its branch
        // guards choose the branch.
        for &clock in owner.clock_owners() {
            if self.periodic_clock_active(clock, t, "guarded assignment")? {
                return Ok(true);
            }
        }
        Ok(false)
    }

    pub(super) fn guarded_assignment_accepts_snapshot(
        &self,
        program_index: usize,
        snapshot: &DiscretePreSnapshot<'_>,
        t: f64,
    ) -> Result<bool, RuntimeSolveError> {
        let owner = self.guarded_assignment_owner(program_index)?;
        let clock_owned = owner.is_clock_owned();
        if clock_owned && snapshot.event_iteration != 0 {
            return Ok(false);
        }
        Ok(snapshot
            .row_filter
            .accepts(crate::EventPreMode::from(owner.pre_mode()), clock_owned)
            && self.guarded_assignment_active_at(program_index, t)?)
    }

    pub(super) fn eval_guarded_assignment_outputs(
        &self,
        program_index: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
        out: &mut Vec<f64>,
    ) -> Result<(), RuntimeSolveError> {
        let prepared = self
            .scalar
            .guarded_assignment_programs
            .get(program_index)
            .ok_or_else(|| {
                RuntimeSolveError::solve_ir(format!(
                    "prepared guarded assignment program {program_index} is out of bounds"
                ))
            })?;
        if let Some(lifecycle) = self.scalar.lifecycle() {
            return lifecycle.guarded.one(
                program_index,
                super::RowEvalPoint { y, p, t },
                self.model.external_tables.as_slice(),
                out,
            );
        }
        if let Some(compiled) = self
            .scalar
            .compiled_guarded_assignments
            .borrow()
            .get(&program_index)
            .cloned()
        {
            let mut scratch = self.scalar.compiled_output_scratch.borrow_mut();
            super::resize_runtime_values(
                &mut scratch,
                prepared.output_count(),
                0.0,
                "compiled guarded assignment outputs",
            )?;
            compiled
                .call(y, p, t, self.model.external_tables.as_slice(), &mut scratch)
                .map_err(|error| {
                    super::admitted_compiled_error("guarded assignment", &[prepared.span()], error)
                })?;
            super::copy_runtime_values_into(out, &scratch, "guarded assignment output commit")?;
            return Ok(());
        } else {
            self.compile_guarded_assignment(program_index);
            if self
                .scalar
                .compiled_guarded_assignments
                .borrow()
                .contains_key(&program_index)
            {
                return self.eval_guarded_assignment_outputs(program_index, y, p, t, out);
            }
        }
        prepared
            .eval_outputs_with_context(y, p, t, self.row_eval_context(), out)
            .map_err(Into::into)
    }

    fn compile_guarded_assignment(&self, program_index: usize) {
        let Some(backend) = &self.scalar.execution_backend else {
            return;
        };
        if self
            .scalar
            .failed_guarded_assignments
            .borrow()
            .contains(&program_index)
        {
            return;
        }
        let Some(prepared) = self.scalar.guarded_assignment_programs.get(program_index) else {
            self.scalar
                .failed_guarded_assignments
                .borrow_mut()
                .insert(program_index);
            return;
        };
        let block = match solve::ScalarProgramBlock::with_output_indices(
            vec![prepared.program().to_vec()],
            vec![prepared.span()],
            (0..prepared.output_count()).collect(),
        ) {
            Ok(block) => block,
            Err(error) => {
                super::trace_native_execution_failure(program_index, &error.to_string());
                self.scalar
                    .failed_guarded_assignments
                    .borrow_mut()
                    .insert(program_index);
                return;
            }
        };
        match backend.compile_expression(&block) {
            Ok(expression) => {
                self.scalar
                    .compiled_guarded_assignments
                    .borrow_mut()
                    .insert(program_index, expression);
            }
            Err(error) => {
                super::trace_native_execution_failure(program_index, &error.to_string());
                self.scalar
                    .failed_guarded_assignments
                    .borrow_mut()
                    .insert(program_index);
            }
        }
    }

    pub(super) fn apply_guarded_assignment_outputs(
        &self,
        program_index: usize,
        values: &[f64],
        root_relation_overrides: &[(usize, f64)],
        y: &mut [f64],
        p: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        let owner = self.guarded_assignment_owner(program_index)?;
        if values.len() != owner.output_count() {
            return Err(RuntimeSolveError::solve_ir(format!(
                "guarded assignment program {program_index} produced {} values for {} checked targets",
                values.len(),
                owner.output_count()
            )));
        }
        let bulk = root_relation_overrides.is_empty()
            && !tracing::enabled!(target: "rumoca_solver::guarded_assignments", tracing::Level::TRACE);
        let mut changed = false;
        let mut output = 0usize;
        for range in owner.target_ranges() {
            if bulk && let Some(target) = guarded_destination_range(*range, y, p) {
                let end = output + range.count();
                let source = &values[output..end];
                changed |= publish_changed_range(target, source);
                output = end;
                continue;
            }
            // A short caller coordinate still publishes the same valid
            // prefix and reports the same first out-of-bounds lane.
            for offset in 0..range.count() {
                let target = guarded_target_at(range.base(), offset)?;
                let value = guarded_relation_override(
                    &self.model.problem.events.root_relation_memory_targets,
                    root_relation_overrides,
                    target,
                )
                .unwrap_or(values[output]);
                tracing::trace!(
                    target: "rumoca_solver::guarded_assignments",
                    program_index,
                    target = ?target,
                    value,
                    "apply guarded assignment output"
                );
                changed |= solve_eval::apply_scalar_slot_value_exact(target, value, y, p)?;
                output += 1;
            }
        }
        Ok(changed)
    }

    fn guarded_assignment_owner(
        &self,
        program_index: usize,
    ) -> Result<&solve::GuardedAssignmentProgram, RuntimeSolveError> {
        self.model
            .problem
            .discrete
            .guarded_assignments
            .get(program_index)
            .ok_or_else(|| {
                RuntimeSolveError::solve_ir(format!(
                    "guarded assignment program {program_index} is out of bounds"
                ))
            })
    }
}

/// Copy `source` into `target` when any lane's bits differ, and say whether
/// they did.
fn publish_changed_range(target: &mut [f64], source: &[f64]) -> bool {
    let changed = target
        .iter()
        .zip(source)
        .any(|(target, source)| target.to_bits() != source.to_bits());
    if changed {
        target.copy_from_slice(source);
    }
    changed
}

fn guarded_destination_range<'a>(
    range: solve::GuardedAssignmentTargetRange,
    y: &'a mut [f64],
    p: &'a mut [f64],
) -> Option<&'a mut [f64]> {
    let (slots, start) = match range.base() {
        solve::ScalarSlot::Y { index, .. } => (y, index),
        solve::ScalarSlot::P { index, .. } => (p, index),
        _ => return None,
    };
    slots.get_mut(start..start.checked_add(range.count())?)
}

pub(super) fn guarded_target_at(
    base: solve::ScalarSlot,
    offset: usize,
) -> Result<solve::ScalarSlot, RuntimeSolveError> {
    match base {
        solve::ScalarSlot::Y { index, .. } => index
            .checked_add(offset)
            .map(solve::scalar_slot_y)
            .ok_or_else(|| RuntimeSolveError::solve_ir("guarded Y target range overflowed")),
        solve::ScalarSlot::P { index, .. } => index
            .checked_add(offset)
            .map(solve::scalar_slot_p)
            .ok_or_else(|| RuntimeSolveError::solve_ir("guarded P target range overflowed")),
        solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => Err(
            RuntimeSolveError::solve_ir("guarded target range is not mutable storage"),
        ),
    }
}

fn guarded_relation_override(
    relation_targets: &[Option<solve::ScalarSlot>],
    overrides: &[(usize, f64)],
    target: solve::ScalarSlot,
) -> Option<f64> {
    overrides.iter().find_map(|&(root, value)| {
        (relation_targets.get(root).copied().flatten() == Some(target)).then_some(value)
    })
}

#[cfg(test)]
pub(super) mod frozen_event_entry_tests {
    use super::*;
    use crate::SolveRuntime;

    pub(in crate::runtime::solve_runtime) fn reads_parameter(
        index: usize,
        destination: usize,
    ) -> solve::GuardedAssignmentProgram {
        let span = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("guarded_event_read.mo"),
            1,
            2,
        );
        solve::GuardedAssignmentProgram::checked(
            vec![
                solve::LinearOp::LoadP { dst: 0, index },
                solve::LinearOp::StoreOutput { src: 0 },
            ],
            span.require_provenance("guarded fixture").unwrap(),
            [(solve::scalar_slot_p(destination), 1)],
            solve::DiscreteRowRole::Equation,
            solve::DiscreteEventPreMode::FollowCurrent,
            false,
            solve::IntegratorHistoryEffect::Preserve,
            vec![],
        )
        .unwrap()
    }

    #[test]
    fn keeps_ordered_work_when_a_later_guarded_row_reads_an_earlier_write() {
        let mut system = solve::DiscreteSolveSystem {
            guarded_assignments: vec![reads_parameter(0, 2), reads_parameter(1, 3)],
            ..Default::default()
        };
        assert!(can_read_frozen_event_entry(&system));
        system.guarded_assignments[1] = reads_parameter(2, 3);
        assert!(!can_read_frozen_event_entry(&system));
    }

    #[test]
    fn guarded_range_publication_preserves_bits_and_the_short_buffer_prefix() {
        let seed = reads_parameter(1, 1);
        let owner = solve::GuardedAssignmentProgram::checked(
            vec![
                solve::LinearOp::Const { dst: 0, value: 0.0 },
                solve::LinearOp::StoreOutput { src: 0 },
                solve::LinearOp::StoreOutput { src: 0 },
            ],
            seed.span()
                .require_provenance("guarded range fixture")
                .unwrap(),
            [(solve::scalar_slot_p(1), 2)],
            seed.role(),
            seed.pre_mode(),
            seed.observation_refresh(),
            seed.integrator_history_effect(),
            Vec::new(),
        )
        .unwrap();
        let model = solve::SolveModel {
            problem: solve::SolveProblem {
                layout: solve::VarLayout::from_parts(indexmap::IndexMap::new(), 0, 4),
                solve_layout: solve::SolveLayout {
                    parameter_count: 4,
                    compiled_parameter_len: 4,
                    ..Default::default()
                },
                discrete: solve::DiscreteSolveSystem {
                    guarded_assignments: vec![owner],
                    ..Default::default()
                },
                ..Default::default()
            },
            parameters: vec![0.0; 4].into(),
            ..Default::default()
        };
        let runtime = SolveRuntime::new_fixture(&model).unwrap();
        let execution = runtime.scalar_execution().unwrap();
        let values = [-0.0, f64::from_bits(0x7ff8_0000_0000_0001)];
        let mut p = [1.0, 0.0, f64::from_bits(0x7ff8_0000_0000_0002), 2.0];
        let publish =
            |p: &mut [f64]| execution.apply_guarded_assignment_outputs(0, &values, &[], &mut [], p);
        assert!(publish(&mut p).unwrap());
        assert_eq!(
            p.map(f64::to_bits),
            [1.0, values[0], values[1], 2.0].map(f64::to_bits)
        );
        assert!(!publish(&mut p).unwrap());

        let mut short = [1.0, 0.0];
        assert!(publish(&mut short).is_err());
        assert_eq!(short.map(f64::to_bits), [1.0, -0.0].map(f64::to_bits));
    }
}
