//! Compact result publication for a periodic parameter update.

use rumoca_ir_solve::{
    ClockPartitionStep, DiscreteRowRole, FunctionConditionalProgram, GuardedAssignmentProgram,
    LinearOp, PeriodicEventSchedule, PreParamBinding, PreParamSource, ScalarSlot, SolveProblem,
};
use serde::Serialize;

#[derive(Serialize)]
pub struct ParameterResultRange {
    start: usize,
    output_start: usize,
    count: usize,
}

pub enum PeriodicUpdateBody<'a> {
    Unconditional(&'a [LinearOp]),
    Conditional(&'a FunctionConditionalProgram),
}

pub struct PeriodicParameterUpdate<'a> {
    pub program: &'a GuardedAssignmentProgram,
    pub targets: Vec<ParameterResultRange>,
    pub output_count: usize,
}

/// The checked execution order and storage effects of one periodic tick.
pub struct PeriodicParameterClock<'a> {
    pub activation: usize,
    pub schedule: &'a PeriodicEventSchedule,
    pub assignments: Vec<PeriodicParameterUpdate<'a>>,
    pub pre_bindings: &'a [PreParamBinding],
}

/// Whether a root observes call-owned assertions evaluated by the typed call
/// itself. A lane with typed calls reports their faults at the call site.
pub fn observes_call_assertion(program: &[LinearOp]) -> bool {
    program
        .iter()
        .any(|op| matches!(op, LinearOp::PureCallObservation { .. }))
}

fn only_call_assertion_roots(program: &[LinearOp]) -> bool {
    let Some(index) = program
        .iter()
        .position(|op| matches!(op, LinearOp::PureCallObservation { .. }))
    else {
        return false;
    };
    let LinearOp::PureCallObservation {
        dst_start,
        ref site,
        ..
    } = program[index]
    else {
        return false;
    };
    let (arguments, outputs) = program.split_at(index);
    if arguments.iter().any(|op| op.dst_register().is_none())
        || outputs.len() != 1 + 4 * site.output_scalar_count()
    {
        return false;
    }
    outputs[1..]
        .chunks_exact(4)
        .enumerate()
        .all(|(offset, ops)| {
            matches!(
                ops,
                [LinearOp::Const { dst: negative, value: -1.0 },
                 LinearOp::Const { dst: positive, value: 1.0 },
                 LinearOp::Select { dst, cond, if_true, if_false },
                 LinearOp::StoreOutput { src }]
                    if *cond == dst_start + offset as rumoca_ir_solve::Reg
                        && if_true == negative && if_false == positive && src == dst
            )
        })
}

pub fn prepare_parameter_clock(
    problem: &SolveProblem,
    inline_call_assertions: bool,
) -> Result<PeriodicParameterClock<'_>, &'static str> {
    let discrete = &problem.discrete;
    let events = &problem.events;
    let has_root_events = events.root_conditions.output_count() != 0
        && !(inline_call_assertions
            && events
                .root_relation_memory_targets
                .iter()
                .all(Option::is_none)
            && events
                .root_conditions
                .programs()
                .iter()
                .all(|row| only_call_assertion_roots(row)));
    if has_root_events {
        return Err(
            "the model does not have a single-pass clock partition: it has root events other than call assertions",
        );
    }
    if !problem.single_pass_periodic_owners() {
        return Err(
            "the model does not have a single-pass clock partition: its periodic owners need event iteration",
        );
    }
    if discrete.guarded_assignments.is_empty()
        || !problem.events.scheduled_time_events.is_empty()
        || !discrete.post_commit_assignment_rhs.is_empty()
        || discrete
            .row_roles
            .iter()
            .any(|role| *role != DiscreteRowRole::PulseConditionMemory)
        || discrete
            .update_targets
            .iter()
            .any(|target| !matches!(target, ScalarSlot::P { .. }))
    {
        return Err("the clock does not have exclusively periodic parameter updates");
    }
    let assignments = discrete
        .clock_partition_order
        .iter()
        .map(|step| {
            let ClockPartitionStep::GuardedAssignment { program_index } = *step else {
                return None;
            };
            let assignment = discrete.guarded_assignments.get(program_index)?;
            prepare_parameter_update(assignment)
        })
        .collect::<Option<Vec<_>>>()
        .ok_or("a clock update does not publish a parameter range")?;
    // The sources hold between ticks. The committed snapshot therefore also
    // represents the left limit when a caller dispatches the next tick.
    let pre_bindings = &problem.solve_layout.pre_param_bindings;
    let held = |index| {
        assignments.iter().any(|update| {
            update
                .targets
                .iter()
                .any(|range| (range.start..range.start + range.count).contains(&index))
        })
    };
    if pre_bindings
        .iter()
        .any(|binding| !matches!(binding.source, PreParamSource::P { index } if held(index)))
    {
        return Err("the clock's pre snapshots need a value that can change outside its tick");
    }
    Ok(PeriodicParameterClock {
        activation: *problem
            .clocks
            .activation_parameter_indices
            .first()
            .ok_or("missing activation slot")?,
        schedule: problem
            .clocks
            .periodic_event_schedules
            .first()
            .ok_or("missing clock schedule")?,
        assignments,
        pre_bindings,
    })
}

/// Borrow the issued body and its simultaneous destination ranges. The
/// target evaluates the complete selected tuple before publishing the ranges.
fn prepare_parameter_update(
    update: &GuardedAssignmentProgram,
) -> Option<PeriodicParameterUpdate<'_>> {
    if !update.is_clock_owned() || update.output_count() == 0 {
        return None;
    }
    let mut output_start = 0;
    let targets = update
        .target_ranges()
        .iter()
        .map(|range| {
            let ScalarSlot::P { index, .. } = range.base() else {
                return None;
            };
            let target = ParameterResultRange {
                start: index,
                output_start,
                count: range.count(),
            };
            output_start += range.count();
            Some(target)
        })
        .collect::<Option<Vec<_>>>()?;
    Some(PeriodicParameterUpdate {
        program: update,
        targets,
        output_count: update.output_count(),
    })
}

/// The shader printer consumes uncaptured branch regions independently.
pub fn parameter_update_body(update: &GuardedAssignmentProgram) -> Option<PeriodicUpdateBody<'_>> {
    let body = match update.program() {
        [
            LinearOp::FunctionConditional {
                dst_start, program, ..
            },
            stores @ ..,
        ] => {
            let mut next = *dst_start;
            for store in stores {
                let LinearOp::StoreOutputRange {
                    start,
                    count,
                    stride: 1,
                } = *store
                else {
                    return None;
                };
                if start != next {
                    return None;
                }
                next = next.checked_add(count.try_into().ok()?)?;
            }
            if program.capture_count != 0
                || program.arms.is_empty()
                || program.result_count != update.output_count()
            {
                return None;
            }
            PeriodicUpdateBody::Conditional(program)
        }
        program => PeriodicUpdateBody::Unconditional(program),
    };
    Some(body)
}
