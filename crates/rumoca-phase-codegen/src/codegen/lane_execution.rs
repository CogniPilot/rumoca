//! Per-lane execution view of a hybrid Solve problem for batched targets.
//!
//! A batched GPU kernel runs one independent model instance per thread and
//! cannot call back into the linked runtime. This module reads the checked
//! Solve owners once and exposes them as straight-line scalar programs plus
//! small tables a per-thread kernel executes on its own:
//!
//! - the continuous algebraic refresh as the ordered exact-assignment
//!   schedules of [`solve::ContinuousRefreshOwners::staged_refresh_steps`];
//! - the event partition: root rows with their relation-memory slots and zero
//!   domains, the discrete rows with their targets and roles, the model
//!   assertion guards, and the static time-event instants;
//! - the delay partition: source, delay-time and delay-max rows and the
//!   parameter slots that receive delayed values;
//! - the initialization: the ordered parameter and start bindings;
//! - the model's start values when the renderer retains a complete model.
//!
//! It derives execution views only; it never records canonical IR. A shape a
//! per-lane kernel cannot reproduce is refused with an `unsupported-feature`
//! error when a template first reads the view. The view holds no solver: an
//! algebraic projection stage, an initialization residual block and a retained
//! state-manifold projection belong to the one projection kernel
//! (SPEC_0044 ME-PROJ-001) and are refused here.

use std::sync::{Arc, OnceLock};

use minijinja::Value;
use minijinja::value::{Enumerator, Object, ObjectRepr};
use rumoca_eval_solve::lower_scalar_ops;
use rumoca_ir_solve as solve;
use rumoca_phase_solve::periodic_updates::observes_call_assertion;
use serde::Serialize;

use super::solve_lazy::SolveRenderHandle;
use crate::errors::CodegenError;

mod periodic;

fn refuse(feature: &str, reason: impl std::fmt::Display) -> CodegenError {
    CodegenError::dae_preparation_failed(
        format!("unsupported-feature:{feature}: {reason}; the per-lane kernel cannot execute it"),
        None,
    )
}

/// One storage slot a lane program writes or iterates.
#[derive(Serialize, Clone, Copy)]
struct Slot {
    /// `"y"` or `"p"`.
    column: &'static str,
    index: usize,
}

fn slot(target: solve::ScalarSlot, feature: &str) -> Result<Slot, CodegenError> {
    match target {
        solve::ScalarSlot::Y { index, .. } => Ok(Slot { column: "y", index }),
        solve::ScalarSlot::P { index, .. } => Ok(Slot { column: "p", index }),
        _ => Err(refuse(feature, "a target is not Y or P storage")),
    }
}

/// Lower every program of `block` to scalar ops and place its stored outputs
/// at `outputs` (one index per stored output, in store order).
fn scalar_block_value(
    programs: Vec<Vec<solve::LinearOp>>,
    spans: Vec<rumoca_core::Span>,
    outputs: Vec<usize>,
    pure_calls: Option<&solve::SolvePureCallTable>,
    feature: &str,
) -> Result<Value, CodegenError> {
    if programs.is_empty() {
        return Ok(empty_block());
    }
    let lowered = programs
        .iter()
        .map(|program| {
            // A conditional the lowering leaves compact, and a call whose
            // body cannot be inlined (a data-dependent loop), render natively:
            // the latter as a call to its typed device function.
            lower_scalar_ops(
                program,
                pure_calls,
                rumoca_eval_solve::AssertionLowering::TypedCall,
            )
            .ok()
            .or_else(|| {
                program
                    .iter()
                    .any(|op| {
                        matches!(
                            op,
                            solve::LinearOp::FunctionConditional { .. }
                                | solve::LinearOp::PureCall { .. }
                                | solve::LinearOp::PureCallObservation { .. }
                        )
                    })
                    .then(|| program.clone())
            })
            .ok_or_else(|| {
                let ops = program
                    .iter()
                    .map(solve::LinearOp::kind_name)
                    .collect::<std::collections::BTreeSet<_>>();
                refuse(
                    feature,
                    format!("a program holds an op no scalar kernel renders (ops: {ops:?})"),
                )
            })
        })
        .collect::<Result<Vec<_>, _>>()?;
    let block = solve::ScalarProgramBlock::with_output_indices(lowered, spans, outputs)
        .map_err(|error| CodegenError::template(error.to_string()))?;
    super::solve_template_compute_block_json(
        &solve::ComputeBlock {
            nodes: vec![solve::ComputeNode::ScalarPrograms(block)],
        },
        None,
    )
}

/// The lane printer can read complete matrix operands directly from the
/// checked model buffers. Other programs take the ordinary scalar projection.
pub(super) fn retains_device_matrix(program: &[solve::LinearOp]) -> bool {
    use solve::LinearOp;

    if !program.iter().any(|op| {
        matches!(op, LinearOp::MatrixMultiply { rows, inner, columns, lanes: 1, .. }
            if rows.saturating_mul(*inner).saturating_mul(*columns)
                >= super::me_projection::DEVICE_CHUNK_MAX_OPS)
    }) {
        return false;
    }
    let matrices = solve::BorrowedCallInputs::derive_matrices(program);
    program
        .iter()
        .enumerate()
        .all(|(index, operation)| match operation {
            LinearOp::MatrixMultiply { .. } => matrices.arguments(index).is_some(),
            LinearOp::TensorLoad {
                lanes: 1,
                seed_start: None,
                ..
            }
            | LinearOp::TensorBinary {
                lanes: 1,
                op:
                    solve::BinaryOp::Add
                    | solve::BinaryOp::Sub
                    | solve::BinaryOp::Mul
                    | solve::BinaryOp::Div,
                ..
            }
            | LinearOp::Const { .. }
            | LinearOp::LoadY { .. }
            | LinearOp::LoadP { .. }
            | LinearOp::LoadTime { .. }
            | LinearOp::Move { .. }
            | LinearOp::StoreOutput { .. }
            | LinearOp::StoreOutputRange { .. } => true,
            _ => false,
        })
}

/// The view of a block without programs.
fn empty_block() -> Value {
    minijinja::context! {
        scalar_plan => minijinja::context! {
            programs => Vec::<Value>::new(),
            device_runs => Vec::<Value>::new(),
            output_count => 0,
        },
        output_count => 0,
    }
}

/// A whole scalar row block, each output at its row (`output_indices`).
fn dense_rows_value(
    block: &solve::ScalarProgramBlock,
    pure_calls: Option<&solve::SolvePureCallTable>,
    feature: &str,
) -> Result<(Value, usize), CodegenError> {
    let count = block.stored_output_count();
    let value = scalar_block_value(
        block.programs().to_vec(),
        block.program_spans().to_vec(),
        block.output_indices().to_vec(),
        pure_calls,
        feature,
    )?;
    Ok((value, count))
}

/// One exact-assignment schedule as one scalar block whose outputs are the
/// `y` slots it assigns, in checked order.
fn assignment_step(
    problem: &solve::SolveProblem,
    schedule: &solve::ExactRefreshAssignmentSchedule,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Value, CodegenError> {
    const FEATURE: &str = "exact_algebraic_assignments";
    let owners = &problem.continuous.refresh_owners;
    let mut programs = Vec::new();
    let mut spans = Vec::new();
    let mut outputs = Vec::new();
    for id in schedule.program_ids() {
        let program = owners
            .exact_assignment_program(*id)
            .ok_or_else(|| refuse(FEATURE, "a schedule names an unissued program"))?;
        let block = program
            .final_scalar_program(&problem.continuous.implicit_rhs)
            .map_err(|error| refuse(FEATURE, error))?;
        let [ops] = block.programs() else {
            return Err(refuse(
                FEATURE,
                "an assignment materializes as several programs",
            ));
        };
        programs.push(ops.clone());
        spans.push(
            block
                .program_span(0)
                .ok_or_else(|| refuse(FEATURE, "an assignment has no provenance"))?,
        );
        outputs.extend(program.target_indices().iter().copied());
    }
    let count = outputs.len();
    // Each row's source, which a lane reports with the row's first fault.
    let sources = Value::from_serialize(&spans);
    let rows = scalar_block_value(programs, spans, outputs, pure_calls, FEATURE)?;
    Ok(minijinja::context! { rows => rows, output_count => count, spans => sources })
}

/// The ordered algebraic refresh of every continuous evaluation: its exact
/// assignment schedules, which assign every algebraic and output slot. A
/// model with neither has no refresh (none); a projection stage is refused.
fn refresh_value(
    problem: &solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Value, CodegenError> {
    const FEATURE: &str = "algebraic_projection";
    if super::solve_lazy::non_state_scalar_count(problem) == 0 {
        return Ok(Value::from(()));
    }
    let owners = &problem.continuous.refresh_owners;
    let plan = owners.algebraic();
    let schedule = plan.stage_schedule(&artifacts.continuous.structural);
    let steps = owners
        .staged_refresh_steps(plan, schedule)
        .map_err(|error| refuse(FEATURE, format!("{error:?}")))?;
    let mut rendered = Vec::new();
    let mut device_runs = Vec::new();
    for step in &steps {
        match step {
            solve::StagedRefreshStep::Assignments(schedule) => {
                let step = assignment_step(problem, schedule, pure_calls)?;
                device_runs.extend(
                    step.get_attr("rows")?
                        .get_attr("scalar_plan")?
                        .get_attr("device_runs")?
                        .try_iter()?,
                );
                rendered.push(step);
            }
            solve::StagedRefreshStep::Project { .. }
            | solve::StagedRefreshStep::ProjectComplete => {
                return Err(refuse(
                    FEATURE,
                    "the algebraic refresh retains a projection stage",
                ));
            }
        }
    }
    Ok(minijinja::context! {
        steps => rendered,
        real_format => problem.row_arithmetic.real_format(),
        device_runs => device_runs,
    })
}

/// The ordered assignment runs used by a lane refresh, shared by executable
/// entries and their deployment metadata. A projection owns its own refresh.
pub(super) fn assignment_refresh_runs(
    blocks: Value,
    projection: Value,
) -> Result<Value, minijinja::Error> {
    let empty = || Value::from(Vec::<Value>::new());
    if !projection.is_none() && projection.get_attr("blocks")?.len().unwrap_or(0) != 0 {
        return Ok(empty());
    }
    let exact = blocks
        .get_attr("continuous")?
        .get_attr("device_algebraic_assignments")?;
    if !exact.is_none() && !exact.is_undefined() {
        let plan = exact.get_attr("scalar_plan")?;
        if plan.get_attr("output_count")?.as_usize().unwrap_or(0) > 0 {
            return plan.get_attr("device_runs");
        }
    }
    let refresh = blocks.get_attr("lanes")?.get_attr("refresh")?;
    if refresh.is_none() || refresh.is_undefined() {
        Ok(empty())
    } else {
        refresh.get_attr("device_runs")
    }
}

fn zero_domain(domain: solve::RootZeroDomain) -> i8 {
    match domain {
        solve::RootZeroDomain::Positive => 1,
        solve::RootZeroDomain::NonPositive => -1,
        solve::RootZeroDomain::Previous => 0,
    }
}

/// Refuse the event shapes a per-lane event iteration does not execute.
fn require_lane_events(
    problem: &solve::SolveProblem,
    has_periodic_plan: bool,
) -> Result<(), CodegenError> {
    const FEATURE: &str = "events";
    let discrete = &problem.discrete;
    let events = &problem.events;
    let checks: [(bool, &str); 14] = [
        (
            !has_periodic_plan && !discrete.event_iteration_plan.runs.is_empty(),
            "the event iteration plan has partition runs",
        ),
        (
            !discrete.runtime_assignment_rhs.is_empty(),
            "runtime discrete assignments are present",
        ),
        (
            !discrete.post_commit_assignment_rhs.is_empty(),
            "post-commit assignments are present",
        ),
        (
            !has_periodic_plan && !discrete.guarded_assignments.is_empty(),
            "guarded assignments are present",
        ),
        (
            !discrete.event_transactions.is_empty(),
            "event algorithms are present",
        ),
        (
            !discrete.structured_updates.is_empty(),
            "structured discrete updates are present",
        ),
        (
            discrete.clock_owners.iter().any(Option::is_some),
            "clocked discrete rows are present",
        ),
        (
            !events.scheduled_root_conditions.is_empty(),
            "scheduled root conditions are present",
        ),
        (
            !events.dynamic_time_event_rhs.is_empty(),
            "dynamic time events are present",
        ),
        (events.has_terminal_event, "terminate() is present"),
        (
            events
                .actions
                .iter()
                .any(|action| matches!(action.kind, solve::SolveEventActionKind::Terminate)),
            "terminate() actions are present",
        ),
        (
            events.actions.iter().any(|action| {
                matches!(action.kind, solve::SolveEventActionKind::Assert)
                    && action.assertion_projection.is_none()
                    && action.clock_owner.is_some()
            }),
            "clock-owned error-level assert() actions are present",
        ),
        (
            discrete.row_roles.len() != discrete.pre_modes.len(),
            "discrete row roles and pre() modes are not aligned",
        ),
        (
            discrete
                .row_roles
                .iter()
                .zip(&discrete.pre_modes)
                .any(|(role, mode)| {
                    !(has_periodic_plan && *role == solve::DiscreteRowRole::PulseConditionMemory
                        || matches!(
                            (role, mode),
                            (
                                solve::DiscreteRowRole::Equation,
                                solve::DiscreteEventPreMode::FollowCurrent
                            ) | (solve::DiscreteRowRole::ConditionMemory, _)
                        ))
                }),
            "a discrete row is not a current-value equation or a condition memory",
        ),
    ];
    match checks.iter().find(|(present, _)| *present) {
        Some((_, reason)) => Err(refuse(FEATURE, reason)),
        None => Ok(()),
    }
}

fn events_value(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Value, CodegenError> {
    let periodic = periodic::value(problem, pure_calls)?;
    require_lane_events(problem, !periodic.is_none())?;
    let events = &problem.events;
    let discrete = &problem.discrete;
    let (roots, root_count) = lane_roots_value(&events.root_conditions, pure_calls)?;
    let mut event_roots = Vec::new();
    let mut crossings = Vec::new();
    for (root, target) in events.root_relation_memory_targets.iter().enumerate() {
        let zero = events
            .root_zero_domains
            .get(root)
            .copied()
            .map(zero_domain)
            .unwrap_or(0);
        // A root without a relation memory is a crossing the event iteration
        // never re-encodes: the rows read its relation directly, so the lane
        // only reports it to the host, which locates it. That of a function
        // assertion, which observes the call, is not even reported: the lane
        // checks the assertion in the call itself and fails at the first
        // point that violates it.
        let Some(target) = target else {
            let roots = &events.root_conditions;
            if !roots
                .program_index_for_output(root)
                .and_then(|program| roots.program(program))
                .is_some_and(observes_call_assertion)
            {
                crossings.push(minijinja::context! { root => root, zero => zero });
            }
            continue;
        };
        let solve::ScalarSlot::P { index, .. } = target else {
            return Err(refuse(
                "events",
                "a relation memory is not parameter storage",
            ));
        };
        event_roots.push(minijinja::context! { root => root, memory => *index, zero => zero });
    }
    let (rows, row_count) = dense_rows_value(&discrete.rhs, pure_calls, "events")?;
    if row_count != discrete.update_targets.len() || row_count != discrete.row_roles.len() {
        return Err(refuse(
            "events",
            "discrete rows and targets are not aligned",
        ));
    }
    let targets = discrete
        .update_targets
        .iter()
        .map(|target| slot(*target, "events"))
        .collect::<Result<Vec<_>, _>>()?;
    let memory = discrete
        .row_roles
        .iter()
        .map(|role| role.is_condition_memory())
        .collect::<Vec<_>>();
    let mut instants = events
        .scheduled_time_events
        .iter()
        .copied()
        .filter(|time| time.is_finite())
        .collect::<Vec<_>>();
    instants.sort_by(f64::total_cmp);
    instants.dedup();
    let assertions = lane_assertions_value(events, pure_calls)?;
    if !assertions.is_none() && discrete.observation_refresh.iter().any(|refresh| *refresh) {
        return Err(refuse(
            "events",
            "an assert() may read a discrete observation the lane cannot refresh at an accepted step",
        ));
    }
    Ok(minijinja::context! {
        roots => roots,
        root_count => root_count,
        event_roots => event_roots,
        crossings => crossings,
        discrete => rows,
        discrete_count => row_count,
        discrete_targets => targets,
        discrete_memory => memory,
        periodic => periodic,
        assertions => assertions,
        time_events => instants.iter().map(|time| float_literal(*time)).collect::<Vec<_>>(),
        initial_flag => problem.solve_layout.initial_event_parameter_index,
        terminal_flag => problem.solve_layout.terminal_event_parameter_index,
        homotopy_lambda => problem.solve_layout.initial_homotopy_parameter_index,
    })
}

/// Unclocked model assertions use the settled event's action guards. The
/// action slots stay in source order. Called functions check their own
/// error assertions, so the lane does not evaluate observation-only rows.
fn lane_assertions_value(
    events: &solve::SolveEventPartition,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Value, CodegenError> {
    let indices = events
        .actions
        .iter()
        .enumerate()
        .filter_map(|(index, action)| {
            (action.kind == solve::SolveEventActionKind::Assert
                && action.assertion_projection.is_none())
            .then_some(index)
        })
        .collect::<Vec<_>>();
    if indices.is_empty() {
        return Ok(Value::from(()));
    }
    let block = &events.action_conditions;
    if block.len() != events.actions.len() {
        return Err(refuse("events", "assert() action guards are not aligned"));
    }
    let selected = indices
        .iter()
        .map(|&index| {
            block
                .program_index_for_output(index)
                .ok_or_else(|| refuse("events", "an assert() action has no guard"))
        })
        .collect::<Result<std::collections::BTreeSet<_>, _>>()?;
    let mut programs = Vec::new();
    let mut spans = Vec::new();
    let mut outputs = Vec::new();
    for index in selected {
        let (Some(ordinals), Some(span)) = (
            block.program_output_ordinals(index),
            block.program_span(index),
        ) else {
            return Err(refuse("events", "an assert() guard has no outputs"));
        };
        programs.push(block.programs()[index].clone());
        spans.push(span);
        outputs.extend_from_slice(&block.output_indices()[ordinals]);
    }
    let rows = scalar_block_value(programs, spans, outputs, pure_calls, "events")?;
    Ok(minijinja::context! { rows => rows, indices => indices, count => events.actions.len() })
}

/// The root programs a lane evaluates, and the dense root count: those of
/// function assertions, which no relation memory reads, are left out.
fn lane_roots_value(
    block: &solve::ScalarProgramBlock,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<(Value, usize), CodegenError> {
    let indices = block.output_indices();
    let mut programs = Vec::new();
    let mut spans = Vec::new();
    let mut outputs = Vec::new();
    for (index, program) in block.programs().iter().enumerate() {
        if observes_call_assertion(program) {
            continue;
        }
        let (Some(ordinals), Some(span)) = (
            block.program_output_ordinals(index),
            block.program_span(index),
        ) else {
            return Err(refuse("events", "a root program has no outputs"));
        };
        programs.push(program.clone());
        spans.push(span);
        outputs.extend_from_slice(&indices[ordinals]);
    }
    let value = scalar_block_value(programs, spans, outputs, pure_calls, "events")?;
    Ok((value, block.stored_output_count()))
}

fn delays_value(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Value, CodegenError> {
    let delays = &problem.events.delays;
    let count = delays.value_parameter_indices.len();
    let (source, sources) = dense_rows_value(&delays.source_rhs, pure_calls, "runtime_events")?;
    let (delay_time, times) =
        dense_rows_value(&delays.delay_time_rhs, pure_calls, "runtime_events")?;
    let (delay_max, maxima) =
        dense_rows_value(&delays.delay_max_rhs, pure_calls, "runtime_events")?;
    if sources != count
        || times != count
        || maxima != count
        || delays.source_is_discrete.len() != count
    {
        return Err(refuse(
            "runtime_events",
            "delay rows are not aligned with their slots",
        ));
    }
    let time_groups = delay_time_groups(&delays.delay_time_rhs);
    if time_groups.iter().map(Vec::len).sum::<usize>() != count
        || time_groups
            .iter()
            .flatten()
            .any(|channel| *channel >= count)
    {
        return Err(refuse(
            "runtime_events",
            "delay rows are not aligned with their slots",
        ));
    }
    let time_group_ends = time_groups
        .iter()
        .scan(0, |end, group| {
            *end += group.len();
            Some(*end)
        })
        .collect::<Vec<_>>();
    // The rows that read an algebraic slot read it settled; the others read
    // the lane's coordinate as it is.
    let algebraic: std::collections::BTreeSet<usize> =
        (problem.solve_layout.state_scalar_count()..problem.layout.y_scalars()).collect();
    let reads_algebraic = |block: &solve::ScalarProgramBlock| {
        block
            .programs()
            .iter()
            .any(|program| reads_slot(program, "y", &algebraic))
    };
    Ok(minijinja::context! {
        count => count,
        settle_times => reads_algebraic(&delays.delay_time_rhs) || reads_algebraic(&delays.delay_max_rhs),
        settle_sources => reads_algebraic(&delays.source_rhs),
        // An omitted `delayMax` lowers to the delay-time row itself: when
        // every row does, the maxima are the delay times and no lane
        // evaluates them.
        distinct_maxima => delays.delay_max_rhs.programs() != delays.delay_time_rhs.programs()
            || delays.delay_max_rhs.output_indices() != delays.delay_time_rhs.output_indices(),
        source => source,
        delay_time => delay_time,
        time_members => time_groups.concat(),
        time_group_ends => time_group_ends,
        delay_max => delay_max,
        value_parameters => delays.value_parameter_indices.clone(),
        discrete => delays.source_is_discrete.iter().map(|discrete| u8::from(*discrete)).collect::<Vec<_>>(),
    })
}

/// The delay channels in groups of one delay-time row: channels whose rows
/// are the same program, at the same output of it, read the same delay time.
/// The groups keep the order of their first channels.
fn delay_time_groups(block: &solve::ScalarProgramBlock) -> Vec<Vec<usize>> {
    let indices = block.output_indices();
    let mut leads: Vec<(usize, usize)> = Vec::new();
    let mut groups: Vec<Vec<usize>> = Vec::new();
    let mut by_text: std::collections::HashMap<(String, usize), Vec<usize>> =
        std::collections::HashMap::new();
    for (index, program) in block.programs().iter().enumerate() {
        let Some(ordinals) = block.program_output_ordinals(index) else {
            continue;
        };
        for (offset, ordinal) in ordinals.enumerate() {
            let Some(&channel) = indices.get(ordinal) else {
                continue;
            };
            // The text only buckets the candidates; the programs decide.
            let candidates = by_text.entry((format!("{program:?}"), offset)).or_default();
            let group = candidates.iter().copied().find(|group| {
                let (lead, lead_offset) = leads[*group];
                lead_offset == offset && block.programs()[lead] == *program
            });
            match group {
                Some(group) => groups[group].push(channel),
                None => {
                    candidates.push(groups.len());
                    leads.push((index, offset));
                    groups.push(vec![channel]);
                }
            }
        }
    }
    groups
}

/// Whether `program` reads one of `slots` (`column` `"y"` or `"p"`).
fn reads_slot(
    program: &[solve::LinearOp],
    column: &str,
    slots: &std::collections::BTreeSet<usize>,
) -> bool {
    let reads = |start: usize, count: usize| slots.range(start..start + count).next().is_some();
    program.iter().any(|op| match (column, op) {
        ("y", solve::LinearOp::LoadY { index, .. })
        | ("p", solve::LinearOp::LoadP { index, .. }) => slots.contains(index),
        ("p", solve::LinearOp::LoadIndexedP { base, count, .. }) => reads(*base, *count),
        (
            "y",
            solve::LinearOp::TensorLoad {
                input: solve::TensorInputKind::Y,
                input_start,
                count,
                ..
            },
        )
        | (
            "p",
            solve::LinearOp::TensorLoad {
                input: solve::TensorInputKind::P,
                input_start,
                count,
                ..
            },
        ) => reads(*input_start, *count),
        (
            _,
            solve::LinearOp::FunctionFold { program, .. }
            | solve::LinearOp::GuardedFunctionFold { program, .. }
            | solve::LinearOp::StoreOutputFunctionFold { program, .. },
        ) => program
            .regions()
            .any(|region| reads_slot(region, column, slots)),
        (_, solve::LinearOp::FunctionConditional { program, .. }) => {
            program.arms.iter().any(|arm| {
                reads_slot(&arm.condition, column, slots) || reads_slot(&arm.result, column, slots)
            }) || reads_slot(&program.fallback, column, slots)
        }
        _ => false,
    })
}

/// One parameter or start binding: its program and the slots of one column
/// it writes, in store order.
#[derive(Debug)]
struct Binding {
    program: Vec<solve::LinearOp>,
    span: rumoca_core::Span,
    column: &'static str,
    outputs: Vec<usize>,
}

/// The bindings in dependency order: each runs once, after every binding
/// that writes a slot it reads, so that one pass computes the values the
/// runtime's repeated sweeps settle on (`apply_prepared_update_rows_until_stable`).
/// A binding that reads its own output or a cycle is refused.
fn binding_order(bindings: Vec<Binding>, feature: &str) -> Result<Vec<Binding>, CodegenError> {
    let mut pending = bindings;
    let mut order = Vec::with_capacity(pending.len());
    while !pending.is_empty() {
        let written = |column: &str| {
            pending
                .iter()
                .filter(|binding| binding.column == column)
                .flat_map(|binding| binding.outputs.iter().copied())
                .collect::<std::collections::BTreeSet<_>>()
        };
        let (y, p) = (written("y"), written("p"));
        let (ready, waiting): (Vec<_>, Vec<_>) = pending.into_iter().partition(|binding| {
            !reads_slot(&binding.program, "y", &y) && !reads_slot(&binding.program, "p", &p)
        });
        if ready.is_empty() {
            return Err(refuse(
                feature,
                "the bindings read their own outputs in a cycle",
            ));
        }
        order.extend(ready);
        pending = waiting;
    }
    Ok(order)
}

/// The parameter and start bindings of `init` in dependency order, each
/// storing its outputs at the targets its output indices name.
fn ordered_bindings(
    init: &solve::InitializationSolveSystem,
    feature: &str,
) -> Result<Vec<Binding>, CodegenError> {
    let assignments = init
        .update_assignments()
        .ok_or_else(|| refuse(feature, "bindings and targets are not aligned"))?;
    let mut bindings = Vec::new();
    for assignment in assignments {
        let slots = assignment
            .targets
            .iter()
            .map(|target| slot(*target, feature))
            .collect::<Result<Vec<_>, _>>()?;
        let Some(first) = slots.first() else {
            continue;
        };
        let column = first.column;
        if slots.iter().any(|slot| slot.column != column) {
            return Err(refuse(
                feature,
                "a binding writes a parameter and a start value",
            ));
        }
        bindings.push(Binding {
            program: assignment.program.to_vec(),
            span: assignment.span,
            column,
            outputs: slots.iter().map(|slot| slot.index).collect(),
        });
    }
    binding_order(bindings, feature)
}

fn initialization_value(
    problem: &solve::SolveProblem,
    pure_calls: Option<&solve::SolvePureCallTable>,
) -> Result<Value, CodegenError> {
    const FEATURE: &str = "initialization";
    let init = &problem.initialization;
    if !init.projection_plan().blocks.is_empty() {
        return Err(refuse(
            FEATURE,
            "the initialization retains residual blocks, which only the shared projection kernel (`me_refresh`) solves",
        ));
    }
    let runs = device_binding_runs(ordered_bindings(init, FEATURE)?)
        .into_iter()
        .map(|run| {
            let column = run.column;
            let run = run.bindings;
            let mut programs = Vec::with_capacity(run.len());
            let mut spans = Vec::with_capacity(run.len());
            let mut outputs = Vec::new();
            for binding in run {
                programs.push(binding.program);
                spans.push(binding.span);
                outputs.extend(binding.outputs);
            }
            let rows = scalar_block_value(programs, spans, outputs, pure_calls, FEATURE)?;
            Ok(minijinja::context! { column => column, rows => rows })
        })
        .collect::<Result<Vec<_>, CodegenError>>()?;
    Ok(minijinja::context! { bindings => runs })
}

struct DeviceBindingRun {
    column: &'static str,
    scalar_operations: usize,
    bindings: Vec<Binding>,
}

fn device_binding_runs(bindings: Vec<Binding>) -> Vec<DeviceBindingRun> {
    let mut runs: Vec<DeviceBindingRun> = Vec::new();
    for binding in bindings {
        let cost = super::scalar_program_plan::device_scalar_cost(&binding.program);
        if let Some(run) = runs.last_mut()
            && run.column == binding.column
            && run.scalar_operations.saturating_add(cost)
                <= super::me_projection::DEVICE_CHUNK_MAX_OPS
        {
            run.scalar_operations += cost;
            run.bindings.push(binding);
        } else {
            runs.push(DeviceBindingRun {
                column: binding.column,
                scalar_operations: cost,
                bindings: vec![binding],
            });
        }
    }
    runs
}

fn float_literal(value: f64) -> String {
    if value.is_nan() {
        "NAN".to_string()
    } else if value.is_infinite() {
        if value > 0.0 {
            "INFINITY"
        } else {
            "(-INFINITY)"
        }
        .to_string()
    } else {
        format!("{value:?}")
    }
}

const KEYS: [&str; 8] = [
    "refresh",
    "events",
    "delays",
    "initialization",
    "starts",
    "start_runs",
    "functions",
    "workspace",
];

/// The scalar boundary of the checked typed-call table: input widths,
/// complete output width, the Real format shared by the typed bodies, and
/// the sites at which a lane can report a fault.
fn functions_value(table: Option<&solve::SolvePureCallTable>) -> Value {
    let Some(table) = table else {
        return minijinja::context! {
            shapes => Vec::<Value>::new(),
            real_bits => 64,
            fault_sites => Vec::<Value>::new(),
            argument_fault => solve::SolveLaneWorkspace::ARGUMENT_FAULT,
            site_ids => std::collections::BTreeMap::<String, usize>::new(),
        };
    };
    let shapes = table
        .owners()
        .iter()
        .map(|owner| {
            let inputs = owner
                .inputs()
                .iter()
                .map(|ty| ty.scalar_count() as usize)
                .collect::<Vec<_>>();
            let outputs = owner
                .outputs()
                .iter()
                .map(|output| output.value_type().scalar_count() as usize)
                .sum::<usize>();
            let literal_result =
                rumoca_phase_solve::literal_call_inputs::constant_integer_result(owner)
                    .filter(|cells| !cells.is_empty())
                    .map(|cells| {
                        let cells = cells
                            .iter()
                            .map(|&cell| float_literal(cell as f64))
                            .collect::<Vec<_>>();
                        minijinja::context! {
                            symbol => format!("rmc_lane_literal_result_{}", owner.id().index()),
                            cells => cells,
                        }
                    });
            minijinja::context! { inputs => inputs, outputs => outputs, literal_result => literal_result }
        })
        .collect::<Vec<_>>();
    // The Real format of every typed call: the target's selected call
    // arithmetic, which the printer narrows to at each call boundary.
    let real_bits = match table.arithmetic().real_format() {
        solve::SolveRealFormat::Binary32 => 32,
        solve::SolveRealFormat::Binary64 => 64,
    };
    // A lane reports its first fault as the 1-based position of the site;
    // the printer finds each checked operation's site by its key.
    let fault_sites = table.lane_fault_sites();
    let site_ids = fault_sites
        .iter()
        .enumerate()
        .map(|(index, site)| (site.key.clone(), index + 1))
        .collect::<std::collections::BTreeMap<_, _>>();
    minijinja::context! {
        shapes => shapes,
        real_bits => real_bits,
        fault_sites => Value::from_serialize(&fault_sites),
        argument_fault => solve::SolveLaneWorkspace::ARGUMENT_FAULT,
        site_ids => site_ids,
    }
}

/// Independent CUDA call deployment choices. The local array profile must
/// agree across admission, typed owners and the lazy lane workspace.
#[derive(Clone, Copy, Debug, Default)]
pub struct CudaLaneCalls<'a> {
    pub packed: Option<&'a solve::SolveTargetProfile>,
    pub maps: Option<(&'a solve::SolveTargetProfile, &'a crate::CudaMapLaunch)>,
    pub local_arrays: Option<&'a solve::SolveTargetProfile>,
    /// Also used when the same typed call printer targets a CPU.
    pub differentiation: Option<&'a crate::differentiation::Policy>,
}

impl CudaLaneCalls<'_> {
    pub(super) fn local_budget(self) -> u64 {
        self.local_arrays.map_or(0, |profile| {
            u64::from(profile.select().local_budget_bytes())
        })
    }

    /// Check the lane bound under the same placement as the target renderer.
    pub fn workspace(self, table: &solve::SolvePureCallTable) -> Option<solve::SolveLaneWorkspace> {
        placed_workspace(table, self.local_budget())
    }
}

/// One lane's checked workspace with all owned arrays in the frame.
pub fn lane_workspace(table: &solve::SolvePureCallTable) -> Option<solve::SolveLaneWorkspace> {
    placed_workspace(table, 0)
}

fn placed_workspace(
    table: &solve::SolvePureCallTable,
    local_budget: u64,
) -> Option<solve::SolveLaneWorkspace> {
    for owner in table.owners() {
        rumoca_phase_workspace::prepare_host_program(owner.body(), local_budget)?;
    }
    table.lane_workspace()
}

fn lane_workspace_value(
    table: &solve::SolvePureCallTable,
    local_budget: u64,
) -> Result<Value, CodegenError> {
    placed_workspace(table, local_budget)
        .map(|workspace| Value::from_serialize(&workspace))
        .ok_or_else(|| {
            refuse(
                "typed_owner_workspace",
                "an owner's host workspace has no bound",
            )
        })
}

fn start_values(values: &solve::SolveInitialValues, retain_runs: bool) -> Value {
    if retain_runs {
        Value::from_serialize(values)
    } else {
        Value::from_iter(values.to_vec().into_iter().map(float_literal))
    }
}

fn lane_part(
    handle: &SolveRenderHandle,
    key: &str,
    local_budget: u64,
) -> Result<Value, CodegenError> {
    let problem = handle.problem();
    let pure_calls = handle.inlined_pure_calls();
    match key {
        "refresh" => refresh_value(problem, handle.artifacts(), pure_calls),
        "events" => events_value(problem, pure_calls),
        "delays" => delays_value(problem, pure_calls),
        "initialization" => initialization_value(problem, pure_calls),
        "functions" => Ok(functions_value(pure_calls)),
        "workspace" => pure_calls.map_or(Ok(Value::default()), |table| {
            lane_workspace_value(table, local_budget)
        }),
        _ => Ok(handle.model().map_or_else(
            || Value::from(()),
            |model| {
                let retain_runs = key == "start_runs";
                minijinja::context! {
                    y => start_values(&model.initial_y, retain_runs),
                    p => start_values(&model.parameters, retain_runs),
                    // Reporting only: a layout with an unnamed slot emits
                    // no name table.
                    y_names => problem
                        .solver_named_report(0..problem.solver_scalar_count())
                        .ok(),
                }
            },
        )),
    }
}

/// The lane view, each part built on first read so targets that never read
/// it pay nothing and an unsupported part only fails the template reading it.
pub(super) struct LaneBlocks {
    handle: SolveRenderHandle,
    local_budget: u64,
    parts: [OnceLock<Result<Value, CodegenError>>; KEYS.len()],
}

impl std::fmt::Debug for LaneBlocks {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LaneBlocks")
            .field(
                "ready",
                &self
                    .parts
                    .iter()
                    .map(|part| part.get().is_some())
                    .collect::<Vec<_>>(),
            )
            .finish_non_exhaustive()
    }
}

impl LaneBlocks {
    pub(super) fn value(handle: SolveRenderHandle, local_budget: u64) -> Value {
        Value::from_object(Self {
            handle,
            local_budget,
            parts: Default::default(),
        })
    }
}

impl Object for LaneBlocks {
    fn repr(self: &Arc<Self>) -> ObjectRepr {
        ObjectRepr::Map
    }

    fn enumerate(self: &Arc<Self>) -> Enumerator {
        Enumerator::Str(&KEYS)
    }

    fn get_value(self: &Arc<Self>, key: &Value) -> Option<Value> {
        let key = key.as_str()?;
        let index = KEYS.iter().position(|candidate| *candidate == key)?;
        match self.parts[index].get_or_init(|| lane_part(&self.handle, key, self.local_budget)) {
            Ok(value) => Some(value.clone()),
            Err(error) => Some(Value::from(
                crate::errors::render_err(error.to_string()).with_source(error.clone()),
            )),
        }
    }
}

#[cfg(test)]
mod tests;
