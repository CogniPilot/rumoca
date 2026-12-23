//! A derivative assignment may be retained only within one integrator trial.
//! The first complete derivative runs in source order, including its checks.
//! Later stages write the states and time, while the trial still owns the
//! same parameter, input and history values.

use super::{
    ComputeBlock, ContinuousRefreshConstructionError, ContinuousRefreshOwners,
    ExactRefreshAssignmentProgram, ExactRefreshAssignmentSchedule, IndexIntervals, LinearOp,
    RefreshPlan, RefreshSequenceId, chunks, refresh_error, scalar_source_program,
};

impl ContinuousRefreshOwners {
    /// The assignment suffix after a successful complete derivative, for a
    /// consumer that holds P and proves that no assignment writes the states.
    pub fn derivative_trial_remainder(&self) -> Option<&ExactRefreshAssignmentSchedule> {
        self.exact_assignment_schedule(self.trial_sequence)
    }

    pub(super) fn validate_trial_schedule(
        &self,
        source: &ComputeBlock,
    ) -> Result<(), ContinuousRefreshConstructionError> {
        let expected = issue(
            source,
            self.derivative(),
            &self.exact_assignment_programs,
            &self.exact_assignment_schedules,
            self.trial_sequence,
        )?;
        match (expected.as_ref(), self.derivative_trial_remainder()) {
            (None, None) => Ok(()),
            (Some(expected), Some(actual))
                if expected.program_ids == actual.program_ids
                    && expected.chunk_ends == actual.chunk_ends =>
            {
                Ok(())
            }
            _ => refresh_error("derivative trial remainder differs from its proof".to_string()),
        }
    }
}

pub(super) fn issue(
    source: &ComputeBlock,
    derivative: &RefreshPlan,
    programs: &[ExactRefreshAssignmentProgram],
    schedules: &[ExactRefreshAssignmentSchedule],
    sequence: RefreshSequenceId,
) -> Result<Option<ExactRefreshAssignmentSchedule>, ContinuousRefreshConstructionError> {
    if !derivative.causal_solution_certified {
        return Ok(None);
    }
    let lookup = |sequence| schedules.iter().find(|s| s.sequence_id == sequence);
    let Some(prefix) = lookup(derivative.static_causal_sequence) else {
        return Ok(None);
    };
    let Some(suffix) = lookup(derivative.dynamic_causal_sequence) else {
        return Ok(None);
    };
    if prefix.program_ids.is_empty() {
        return Ok(None);
    }
    let mut targets = IndexIntervals::default();
    let mut held = IndexIntervals::default();
    let mut live = Vec::with_capacity(suffix.program_ids.len());
    let prefix_len = prefix.program_ids.len();
    for (position, &id) in prefix
        .program_ids
        .iter()
        .chain(suffix.program_ids.iter())
        .enumerate()
    {
        let Some(program) = programs.get(id.0 as usize) else {
            return Ok(None);
        };
        for &target in program.target_indices() {
            if targets.contains(target) {
                return Ok(None);
            }
            targets.insert(target);
        }
        if reads_only_held(source, program, &held)? {
            for &target in program.target_indices() {
                held.insert(target);
            }
        } else if position >= prefix_len {
            live.push(id);
        }
    }
    if live.len() == suffix.program_ids.len() {
        return Ok(None);
    }
    Ok(Some(ExactRefreshAssignmentSchedule {
        sequence_id: sequence,
        chunk_ends: chunks::chunk_ends(source, programs, &live)?,
        program_ids: live.into_boxed_slice(),
    }))
}

fn reads_only_held(
    source: &ComputeBlock,
    program: &ExactRefreshAssignmentProgram,
    held: &IndexIntervals,
) -> Result<bool, ContinuousRefreshConstructionError> {
    if !(0..program.target_indices().len()).all(|position| {
        program
            .assignment_y_dependencies(position)
            .is_some_and(|reads| reads.is_subset(held))
    }) {
        return Ok(false);
    }
    let end = program
        .assignment_shapes()
        .iter()
        .map(|shape| shape.expr_eval_len())
        .max()
        .unwrap_or(0);
    // These operations cannot observe time or change state. Any non-finite
    // result is caught by the original assignment's store on the first pass.
    // Reject indexed reads, calls, and structured or external operations.
    Ok(scalar_source_program(source, program.source())?
        .and_then(|(ops, _)| ops.get(..end))
        .is_some_and(|ops| ops.iter().all(trial_arithmetic)))
}

fn trial_arithmetic(op: &LinearOp) -> bool {
    matches!(
        op,
        LinearOp::Const { .. }
            | LinearOp::LoadY { .. }
            | LinearOp::LoadP { .. }
            | LinearOp::Move { .. }
            | LinearOp::Unary { .. }
            | LinearOp::Binary { .. }
            | LinearOp::Compare { .. }
            | LinearOp::Select { .. }
            | LinearOp::TensorLoad { .. }
            | LinearOp::StoreOutput { .. }
            | LinearOp::StoreOutputRange { .. }
    )
}
