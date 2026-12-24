//! The shared-value segments of every refresh step, each emitted once.
//!
//! Both refresh plans replay construction-issued exact-assignment schedules;
//! the derivative plan's programs are a subset of the algebraic plan's. The
//! catalog interns each issued program by its owner id and records every
//! schedule as a range of one shared call sequence, so the generated
//! component keeps a single C function per program and drives both refreshes
//! from step tables in the issued order.

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;

use minijinja::Value;
use rumoca_ir_solve as solve;

use super::super::scalar_program_plan::{RegisterNumbering, ScalarProgramPlan};
use crate::errors::CodegenError;

#[derive(Default)]
pub(in crate::codegen) struct AssignmentCatalog {
    /// Emitted segment functions of each (chart, issued schedule).
    schedules: BTreeMap<(usize, solve::RefreshSequenceId), Vec<AssignmentSegment>>,
    /// Emitted functions keyed by their content, so a segment every schedule
    /// or chart issues keeps one function.
    contents: BTreeMap<String, usize>,
    programs: Vec<Vec<solve::LinearOp>>,
    spans: Vec<rumoca_core::Span>,
    targets: Vec<usize>,
    sequence: Vec<usize>,
}

struct AssignmentSegment {
    function: usize,
    first_program: usize,
}

impl AssignmentCatalog {
    /// The call-sequence range (first, count) of one issued schedule of
    /// `chart`: one call per shared-value segment (SPEC_0043 §6a).
    pub(in crate::codegen) fn schedule(
        &mut self,
        (chart, problem): (usize, &solve::SolveProblem),
        schedule: &solve::ExactRefreshAssignmentSchedule,
    ) -> Result<(usize, usize), CodegenError> {
        let first = self.sequence.len();
        let key = (chart, schedule.sequence_id());
        if !self.schedules.contains_key(&key) {
            let segments = self.emit(problem, schedule)?;
            self.schedules.insert(key, segments);
        }
        self.sequence
            .extend(self.schedules[&key].iter().map(|segment| segment.function));
        Ok((first, self.sequence.len() - first))
    }

    /// Reuse the full derivative's emitted segmentation. A segment containing
    /// any live program still runs as a whole, retaining intra-segment sharing
    /// and the original stores in their original order.
    pub(super) fn trial_schedule(
        &mut self,
        full: &solve::ExactRefreshAssignmentSchedule,
        remainder: &solve::ExactRefreshAssignmentSchedule,
    ) -> Result<Option<(usize, usize)>, CodegenError> {
        let segments = self
            .schedules
            .get(&(0, full.sequence_id()))
            .ok_or_else(|| {
                CodegenError::template("the derivative trial does not own an emitted schedule")
            })?;
        let live = remainder
            .program_ids()
            .iter()
            .copied()
            .collect::<BTreeSet<_>>();
        let programs = full.program_ids();
        let first = self.sequence.len();
        self.sequence
            .extend(segments.iter().enumerate().filter_map(|(i, segment)| {
                let end = segments
                    .get(i + 1)
                    .map_or(programs.len(), |next| next.first_program);
                programs[segment.first_program..end]
                    .iter()
                    .any(|id| live.contains(id))
                    .then_some(segment.function)
            }));
        let count = self.sequence.len() - first;
        if count == segments.len() {
            self.sequence.truncate(first);
            return full_schedule_trial();
        }
        Ok(Some((first, count)))
    }

    /// Emit the segments of one schedule, each once by content.
    fn emit(
        &mut self,
        problem: &solve::SolveProblem,
        schedule: &solve::ExactRefreshAssignmentSchedule,
    ) -> Result<Vec<AssignmentSegment>, CodegenError> {
        let shared = schedule
            .shared_segments(
                &problem.continuous.implicit_rhs,
                &problem.continuous.refresh_owners,
            )
            .map_err(|error| CodegenError::template(error.to_string()))?;
        let mut segments = Vec::with_capacity(shared.segments().segments().len());
        for (segment, &span) in shared.segments().segments().iter().zip(shared.spans()) {
            let content = format!("{:?}{:?}", segment.targets(), segment.ops());
            let function = match self.contents.get(&content) {
                Some(&function) => function,
                None => {
                    let function = self.programs.len();
                    self.programs.push(segment.ops().to_vec());
                    self.spans.push(span);
                    self.targets.extend_from_slice(segment.targets());
                    self.contents.insert(content, function);
                    function
                }
            };
            segments.push(AssignmentSegment {
                function,
                first_program: segment.first_program(),
            });
        }
        Ok(segments)
    }

    /// The emitted programs (each storing into its solver-Y targets) and the
    /// shared call sequence.
    /// Every tensor load of the emitted segments reads a single lane.
    pub(in crate::codegen) fn tensor_loads_are_single_lane(&self) -> bool {
        self.programs
            .iter()
            .all(|program| solve::tensor_loads_are_single_lane(program))
    }

    pub(in crate::codegen) fn into_value(
        self,
        numbering: RegisterNumbering,
    ) -> Result<(Value, usize), CodegenError> {
        let programs = self
            .programs
            .into_iter()
            .map(super::table::emitted)
            .collect();
        let block =
            solve::ScalarProgramBlock::with_output_indices(programs, self.spans, self.targets)
                .map_err(|error| CodegenError::template(error.to_string()))?;
        let sequence = if self.sequence.is_empty() {
            vec![0]
        } else {
            self.sequence
        };
        let plan = ScalarProgramPlan::new(Arc::new(block), numbering)?;
        let registers = plan.register_capacity();
        Ok((
            minijinja::context! {
                plan => Value::from_object(plan),
                sequence => sequence,
            },
            registers,
        ))
    }
}

/// A derivative trial whose live programs touch every segment runs the full
/// schedule: no trial step is issued.
fn full_schedule_trial() -> Result<Option<(usize, usize)>, CodegenError> {
    Ok(Option::None)
}
