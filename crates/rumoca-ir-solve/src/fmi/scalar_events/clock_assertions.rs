//! The scalar FMI event profile checks error-only assertions inside the active
//! guarded value call. A separate post-settlement observation could instead
//! see next-tick `pre` values. Discharge only the observation of the same
//! checked invocation, for the clock and argument program that execute it.
//!
//! The checked iteration schedule reaches discrete owners before testing
//! convergence, so a successful event always executed an active unconditional
//! guarded value call. That invocation supplies the assertion outcome for
//! the arguments it actually consumed.

use crate::{LinearOp, Reg, SolveEventActionKind, SolveProblem, SolvePureCallSite, UnaryOp};

use super::{constant_boolean, evaluate_boolean};

pub(super) fn covered_programs(problem: &SolveProblem) -> Vec<usize> {
    let [clock_activation] = problem.clocks.activation_parameter_indices.as_slice() else {
        return Vec::new();
    };
    let Some(clock) = problem.clocks.periodic_clock_id(0) else {
        return Vec::new();
    };
    let events = &problem.events;
    // Warning observations run separately and may have notices to deliver.
    if events
        .actions
        .iter()
        .any(|action| action.kind != SolveEventActionKind::Assert)
    {
        return Vec::new();
    }
    if !problem.event_clock_lanes_are_exclusive() {
        return Vec::new();
    }
    let guards = problem
        .discrete
        .guarded_assignments
        .iter()
        .filter(|guard| guard.clock_owner() == Some(clock))
        .filter_map(|guard| {
            let [
                LinearOp::FunctionConditional { program, .. },
                LinearOp::StoreOutputRange { .. },
            ] = guard.program()
            else {
                return None;
            };
            let [arm] = program.arms.as_ref() else {
                return None;
            };
            (program.capture_count == 0 && constant_boolean(&arm.condition) == Some(true))
                .then(|| value_call(&arm.result))
                .flatten()
        })
        .collect::<Vec<_>>();
    let actions = &events.action_conditions;
    actions
        .programs()
        .iter()
        .enumerate()
        .filter_map(|(index, ops)| {
            let (call, predicates) = clock_observation(ops, *clock_activation)?;
            if !guards.contains(&call) {
                return None;
            }
            let ordinals = actions.program_output_ordinals(index)?;
            (!ordinals.is_empty()
                && ordinals.into_iter().all(|ordinal| {
                    actions
                        .output_index_at(ordinal)
                        .and_then(|index| events.actions.get(index))
                        .is_some_and(|action| {
                            action.clock_owner == Some(clock)
                                && action
                                    .assertion_projection
                                    .as_ref()
                                    .is_some_and(|projection| {
                                        projection.site() == call.site
                                            && predicates.contains(&projection.predicate_output())
                                    })
                        })
                }))
            .then_some(index)
        })
        .collect()
}

#[derive(PartialEq)]
struct Invocation<'a> {
    site: &'a SolvePureCallSite,
    arguments: &'a [LinearOp],
    starts: &'a [Reg],
}

fn value_call(ops: &[LinearOp]) -> Option<Invocation<'_>> {
    let index = ops
        .iter()
        .position(|op| matches!(op, LinearOp::PureCall { .. }))?;
    let LinearOp::PureCall {
        site, input_starts, ..
    } = &ops[index]
    else {
        return None;
    };
    ops[index + 1..]
        .iter()
        .all(|op| {
            matches!(
                op,
                LinearOp::StoreOutput { .. } | LinearOp::StoreOutputRange { .. }
            )
        })
        .then_some(Invocation {
            site,
            starts: input_starts,
            arguments: &ops[..index],
        })
}

fn clock_observation(ops: &[LinearOp], lane: usize) -> Option<(Invocation<'_>, &[usize])> {
    let [
        activation @ ..,
        LinearOp::FunctionConditional {
            capture_start,
            program,
            ..
        },
        LinearOp::StoreOutputRange { .. },
    ] = ops
    else {
        return None;
    };
    let [arm] = program.arms.as_ref() else {
        return None;
    };
    let [
        LinearOp::LoadFunctionConditionalCapture { dst, index: 0 },
        LinearOp::StoreOutput { src },
    ] = arm.condition.as_slice()
    else {
        return None;
    };
    if program.capture_count != 1
        || dst != src
        || evaluate_boolean(activation, *capture_start, Some((lane, true))) != Some(true)
        || evaluate_boolean(activation, *capture_start, Some((lane, false))) != Some(false)
    {
        return None;
    }
    let index = arm
        .result
        .iter()
        .position(|op| matches!(op, LinearOp::PureCallObservation { .. }))?;
    let LinearOp::PureCallObservation {
        site, input_starts, ..
    } = &arm.result[index]
    else {
        return None;
    };
    arm.result[index + 1..]
        .iter()
        .all(|op| {
            matches!(
                op,
                LinearOp::Unary {
                    op: UnaryOp::Not,
                    ..
                } | LinearOp::StoreOutput { .. }
            )
        })
        .then_some((
            Invocation {
                site: site.value_site(),
                starts: input_starts,
                arguments: &arm.result[..index],
            },
            site.predicate_outputs(),
        ))
}
