#[cfg(test)]
mod integrator_history_effect_tests;

use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet, HashMap};

use rumoca_core::Span;
use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;

use super::clocks::LoweredClocks;
use super::{
    FunctionConditionalOwnerRegistry, LoweredLayout, ScalarCompiler, ScalarRows,
    delay_value_scalar_slot, variable_scalar_slot,
};
use crate::LowerError;

mod clock_partition;
mod clocked_tuple_groups;
mod compiler_context;
mod condition_memory;
mod integrator_history;
mod messages;
mod observation_refresh;
mod periodic_schedule;
mod pre_mode;
mod quotient_memory;
mod roots;
pub(super) mod structured;

use clock_partition::{
    PendingClockedProducer, PendingClockedStep, SameTickExchange, SameTickExchangeMember,
    guarded_definition_owner, guarded_group_same_tick_reads, issue_clock_partition_order,
};
use compiler_context::EventCompilationContext;
pub(in crate::lower) use condition_memory::condition_memory;
use condition_memory::{condition_clock_owner, lower_condition_memory};
use messages::{MessageActionContext, push_message_action};
use observation_refresh::derive_observation_refresh;
use periodic_schedule::{
    checked_discrete_real_activation_clock, common_periodic_clock, is_ordinary_target,
    ordinary_mixed_clock_targets, ordinary_update_clock_sets, ordinary_update_clocks,
};
use pre_mode::{condition_pre_mode, expression_pre_mode, merge_pre_mode};

use quotient_memory::lower_quotient_memory;
use roots::lower_roots;

use integrator_history::{
    HistoryDependencySlot, apply_integrator_history_effects, collect_linear_op_dependencies,
    history_dependency_slot, integrator_history_effect_for_range,
    integrator_history_sensitive_slots,
};
use structured::lower_discrete_value_owners;

pub(super) fn lower_discrete_and_events<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    clocks: &LoweredClocks<'dae>,
    continuous: &solve::ContinuousSolveSystem,
    derivatives: &super::ContinuousRowIndex<'dae>,
) -> Result<
    (
        solve::DiscreteSolveSystem,
        solve::SolveEventPartition,
        Vec<super::typed_functions::model_events::PendingEventTransaction<'dae>>,
        Vec<crate::SolveLoweringWarning>,
    ),
    LowerError,
> {
    let context = EventCompilationContext {
        layout,
        derivatives,
    };
    let layout = &context;
    let mut discrete = DiscreteRows::new(view, derivatives)?;
    lower_quotient_memory(view, layout, &mut discrete)?;
    lower_discrete_real_equations(view, layout, clocks, &mut discrete)?;
    lower_discrete_value_owners(view, layout, clocks, &mut discrete)?;
    let mut equation_targets = std::mem::take(&mut discrete.guarded_equation_targets);
    lower_guarded_targets(
        view,
        layout,
        clocks,
        &mut discrete,
        &mut equation_targets,
        solve::DiscreteRowRole::Equation,
    )?;
    let mut event_actions = Vec::new();
    let mut action_conditions = ScalarRows::default();
    lower_event_actions(
        view,
        layout,
        clocks,
        &mut discrete,
        &mut event_actions,
        &mut action_conditions,
    )?;
    lower_condition_memory(view, layout, clocks, &mut discrete)?;
    let roots = lower_roots(view, layout, clocks)?;
    let (scheduled_time_events, dynamic_time_event_rhs) = lower_time_events(view, layout)?;
    let delays = lower_delays(view, layout)?;
    let mut event_transactions =
        super::typed_functions::lower_model_event_transactions(view, layout, clocks)?;
    for (program_index, transaction) in event_transactions.iter_mut().enumerate() {
        discrete.claim_event_transaction(view, program_index, transaction)?;
    }
    issue_clock_partition_order(view, layout, clocks, &mut discrete)?;
    let event_iteration_plan = build_event_iteration_plan(view, layout, &discrete)?;
    let warnings = std::mem::take(&mut discrete.warnings);
    let mut discrete = discrete.finish(
        &roots.relation_memory_targets,
        (
            &layout.solve_layout.relation_memory_parameter_indices,
            layout.solve_layout.initial_event_parameter_index,
        ),
        &clocks.partition.activation_parameter_indices,
        continuous,
        layout.solve_layout.state_scalar_count,
    )?;
    discrete.event_iteration_plan = event_iteration_plan;
    let root_relation_refresh_roles = solve::derive_root_relation_refresh_roles(
        &roots.programs,
        &discrete.runtime_assignment_rhs,
        &discrete.runtime_assignment_targets,
        layout.solve_layout.state_scalar_count,
        layout.solve_layout.solver_scalar_count(),
    )?;
    let events = solve::SolveEventPartition {
        root_conditions: roots.programs,
        root_relation_memory_targets: roots.relation_memory_targets,
        root_zero_domains: roots.zero_domains,
        root_relation_refresh_roles,
        condition_memory_parameter_indices: layout.condition_memory.clone(),
        scheduled_time_events,
        dynamic_time_event_rhs,
        action_conditions: action_conditions.into_scalar_block()?,
        actions: event_actions,
        has_terminal_event: view.terminal_count() != 0,
        delays,
        ..solve::SolveEventPartition::default()
    };
    Ok((discrete, events, event_transactions, warnings))
}

fn build_event_iteration_plan<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    discrete: &DiscreteRows<'dae>,
) -> Result<solve::EventIterationPlan, LowerError> {
    let mut runs = Vec::new();
    let mut partitions = Vec::new();
    for (id, variable) in view.variables().filter(|(_, variable)| {
        variable.causality() != dae::VariableCausality::Input
            && matches!(
                variable.role(),
                dae::VariableRole::DiscreteReal | dae::VariableRole::DiscreteValue
            )
    }) {
        let scalar_count = variable.scalar_count();
        if scalar_count == 0 {
            continue;
        }
        let span = variable.declaration().span();
        let current_base = variable_scalar_slot(layout, id.index(), 0, span)?;
        let solve::ScalarSlot::P {
            index: current_p_base,
            ..
        } = current_base
        else {
            return Err(LowerError::contract(
                "event-iteration current lane is not P-backed",
                span,
            ));
        };
        let pre_p_base = layout
            .pre_variables
            .get(id.index() as usize)
            .copied()
            .flatten()
            .ok_or_else(|| {
                LowerError::contract("event-iteration run has no ordinary pre lane", span)
            })?;
        if layout.solve_layout.variable_storage_runs[id.index() as usize]
            .event_iteration_kind()
            .is_none()
        {
            return Err(LowerError::non_computable(
                "discrete event-iteration value is not runtime-representable",
                span,
            ));
        }
        let pre_binding_start = layout
            .pre_binding_starts
            .get(id.index() as usize)
            .copied()
            .flatten()
            .ok_or_else(|| {
                LowerError::contract(
                    "event-iteration run has no exact ordinary pre binding",
                    span,
                )
            })?;
        for scalar in 0..scalar_count {
            let binding = layout
                .solve_layout
                .pre_param_bindings
                .get(pre_binding_start + scalar)
                .ok_or_else(|| {
                    LowerError::contract("event-iteration binding run overflow", span)
                })?;
            if binding.dest_p_index != pre_p_base + scalar
                || binding.clock_schedule.is_some()
                || !matches!(binding.source, solve::PreParamSource::P { index } if index == current_p_base + scalar)
            {
                return Err(LowerError::contract(
                    "event-iteration run does not own one contiguous ordinary pre-binding slice",
                    span,
                ));
            }
        }
        let owner = discrete.selected_iteration_owner(
            id,
            variable.role(),
            current_p_base,
            scalar_count,
            &mut partitions,
            span,
        )?;
        runs.push(solve::EventIterationRun {
            variable: id.index() as usize,
            pre_binding_start,
            owner,
        });
    }
    runs.sort_by_key(|run| run.pre_binding_start);
    Ok(solve::EventIterationPlan::new_partitioned(runs, partitions))
}

fn lower_delays<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
) -> Result<solve::SolveDelayPartition, LowerError> {
    let mut source_rhs = ScalarRows::default();
    let mut delay_time_rhs = ScalarRows::default();
    let mut delay_max_rhs = ScalarRows::default();
    let mut value_parameter_indices = Vec::new();
    let mut source_is_discrete = Vec::new();
    let owners = std::cell::OnceCell::new();
    for index in 0..view.delay_count() {
        let id = view.delay_id(index).expect("dense delay identity resolves");
        let delay = view.delay(id).expect("checked delay identity resolves");
        let span = delay.provenance().span();
        let (delay_time, delay_max) = match delay.operation() {
            dae::DelayOperation::ParameterDelay { delay_time } => {
                (delay_time.expression(), delay_time.expression())
            }
            dae::DelayOperation::BoundedDelay {
                delay_time,
                delay_max,
            } => (delay_time, delay_max.expression()),
        };
        let held = delay.variability() != dae::ExpressionVariability::Continuous
            || match view.expression(delay.source()).map(|node| node.operation()) {
                Some(dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(
                    variable,
                ))) => {
                    let owners = owners.get_or_init(|| rumoca_eval_dae::owner_bindings(view));
                    owners[dae::VariableId::from(variable).index() as usize]
                        .and_then(|binding| view.expression(binding.value))
                        .is_some_and(|node| {
                            node.variability() != dae::ExpressionVariability::Continuous
                        })
                }
                _ => false,
            };
        let scalar_count = delay
            .value_type()
            .scalar_count()
            .expect("checked delay value type has scalar capacity");
        for scalar in 0..scalar_count {
            let channel = value_parameter_indices.len();
            source_rhs.push(
                layout
                    .scalar_compiler(view, None)
                    .program(delay.source(), scalar)?,
                span,
                channel,
            );
            delay_time_rhs.push(
                layout.scalar_compiler(view, None).program(delay_time, 0)?,
                span,
                channel,
            );
            delay_max_rhs.push(
                layout.scalar_compiler(view, None).program(delay_max, 0)?,
                span,
                channel,
            );
            let slot = delay_value_scalar_slot(layout, id.index(), scalar, span)?;
            let solve::ScalarSlot::P { index, .. } = slot else {
                unreachable!("delay values always occupy runtime-managed P slots")
            };
            value_parameter_indices.push(index);
            source_is_discrete.push(held);
        }
    }
    Ok(solve::SolveDelayPartition {
        source_rhs: source_rhs.into_scalar_block()?,
        delay_time_rhs: delay_time_rhs.into_scalar_block()?,
        delay_max_rhs: delay_max_rhs.into_scalar_block()?,
        value_parameter_indices,
        source_is_discrete,
    })
}

#[derive(Default)]
struct DiscreteRows<'dae> {
    runtime_rows: ScalarRows,
    runtime_targets: Vec<solve::ScalarSlot>,
    post_commit_rows: ScalarRows,
    post_commit_targets: Vec<solve::ScalarSlot>,
    root_refresh_candidates: Vec<RootRefreshCandidate>,
    rows: ScalarRows,
    targets: Vec<solve::ScalarSlot>,
    roles: Vec<solve::DiscreteRowRole>,
    pre_modes: Vec<solve::DiscreteEventPreMode>,
    clock_owners: Vec<Option<solve::PeriodicClockId>>,
    structured_rhs: solve::ComputeBlock,
    structured_updates: Vec<solve::StructuredDiscreteUpdate>,
    guarded_assignments: Vec<PendingGuardedAssignment>,
    structured_output_cursor: usize,
    event_iteration_owners: Vec<Option<EventIterationOwnerClaim>>,
    transaction_owners: Vec<Option<dae::ModelEventTransactionId<'dae>>>,
    selected_event_variables: BTreeSet<u32>,
    selected_event_owners: HashMap<u32, Vec<SelectedEventOwner>>,
    /// Exact same-tick definitions (SOLVE-C57), derived once per DAE. Program
    /// granularity consults it while lowering, and the issued order replays it.
    same_tick_definitions: std::rc::Rc<rumoca_phase_structural::SameTickDefinitions<'dae>>,
    /// Issued ordinary guarded branches consume rising edges even when a
    /// branch's Boolean condition selects a periodic task (MLS §8.3.5.1).
    ordinary_trigger_edges: BTreeSet<dae::ConditionId<'dae>>,
    /// Every guarded equation target, retained until B.1b and B.1c have both
    /// contributed their owners. SOLVE-C58 order spans source value kinds.
    guarded_equation_targets: Vec<GuardedTarget<'dae>>,
    /// Constructions accepted with a known deviation, reported to the user.
    warnings: Vec<crate::SolveLoweringWarning>,
    /// Clock-owned producers pending SOLVE-C57 same-tick order issuance.
    clocked_producers: Vec<PendingClockedProducer<'dae>>,
    /// The issued clock-partition schedule (SOLVE-C57), filled by
    /// [`issue_clock_partition_order`] before [`DiscreteRows::finish`].
    clock_partition_order: Vec<solve::ClockPartitionStep>,
    clock_partition_intermediates: ScalarRows,
    clock_partition_intermediate_targets: Vec<solve::ScalarSlot>,
    clock_partition_intermediate_clocks: Vec<Vec<solve::PeriodicClockId>>,
    /// Rows of observed B.1c owners (SPEC_0022 EXPR-012): unread
    /// observations refreshed at every output point.
    observed_rows: Vec<usize>,
}

#[derive(Clone, Copy)]
struct SelectedEventOwner {
    base: solve::ScalarSlot,
    width: usize,
    owner: solve::EventIterationOwner,
}

struct PendingGuardedAssignment {
    program: Vec<solve::LinearOp>,
    provenance: rumoca_core::ProvenanceSpan,
    target_ranges: Vec<(solve::ScalarSlot, usize)>,
    role: solve::DiscreteRowRole,
    pre_mode: solve::DiscreteEventPreMode,
    clock_owners: Vec<solve::PeriodicClockId>,
}

/// The post-commit plan under construction and the runtime targets it copies.
struct PostCommitIssue<'rows> {
    rows: &'rows mut ScalarRows,
    targets: &'rows mut Vec<solve::ScalarSlot>,
    runtime_targets: &'rows [solve::ScalarSlot],
}

/// Copy every relation-free, root-reachable runtime row into the post-commit
/// plan, returning the copied runtime row of each post-commit row.
fn issue_post_commit_rows(
    issue: PostCommitIssue<'_>,
    runtime_assignment_rhs: &solve::ScalarProgramBlock,
    runtime_assignment_roles: &[solve::RuntimeAssignmentRole],
    root_reachable: Vec<bool>,
) -> Vec<usize> {
    let mut runtime_rows = Vec::new();
    for (runtime_row, (role, reachable)) in runtime_assignment_roles
        .iter()
        .zip(root_reachable)
        .enumerate()
    {
        if *role != solve::RuntimeAssignmentRole::RelationFree || !reachable {
            continue;
        }
        let output = issue.targets.len();
        issue.rows.push(
            runtime_assignment_rhs
                .program(runtime_row)
                .expect("runtime assignment certificate is row-aligned")
                .to_vec(),
            runtime_assignment_rhs
                .program_span(runtime_row)
                .expect("runtime assignment provenance is checked"),
            output,
        );
        issue.targets.push(issue.runtime_targets[runtime_row]);
        runtime_rows.push(runtime_row);
    }
    runtime_rows
}

/// Join the integrator-history effect across every target range of one pending
/// guarded assignment.
///
/// Absent sensitivity information is not evidence, so it yields `Restart`.
fn pending_integrator_history_effect(
    target_ranges: &[(solve::ScalarSlot, usize)],
    history_sensitive: Option<&BTreeSet<integrator_history::HistoryDependencySlot>>,
    state_scalar_count: usize,
) -> solve::IntegratorHistoryEffect {
    let Some(sensitive) = history_sensitive else {
        return solve::IntegratorHistoryEffect::Restart;
    };
    target_ranges
        .iter()
        .map(|(base, count)| {
            integrator_history_effect_for_range(*base, *count, sensitive, state_scalar_count)
        })
        .fold(
            solve::IntegratorHistoryEffect::Preserve,
            integrator_history::join_integrator_history_effect,
        )
}

#[derive(Clone, Copy)]
enum EventIterationOwnerClaim {
    ScalarRows {
        start_row: usize,
        base: solve::ScalarSlot,
        claimed: usize,
    },
    StructuredUpdate {
        update_index: usize,
    },
    GuardedAssignment {
        program_index: usize,
        target_range_index: usize,
    },
    EventTransaction {
        program_index: usize,
        target_index: usize,
    },
}

fn selected_event_variables<'dae>(
    view: dae::DaeView<'dae>,
    plan: &rumoca_phase_structural::CausalDiscretePlan<'dae>,
) -> BTreeSet<u32> {
    let mut selected = (0..view.discrete_real_equation_count())
        .filter_map(|equation| plan.discrete_real_definition(equation))
        .filter_map(|definition| definition.element().map(|_| definition.target().index()))
        .collect::<BTreeSet<_>>();
    selected.extend(
        view.discrete_value_targets()
            .iter()
            .filter(|target| target.scalar_selection().is_some())
            .map(|target| target.index()),
    );
    selected
}

impl<'dae> DiscreteRows<'dae> {
    fn new(
        view: dae::DaeView<'dae>,
        derivatives: &super::ContinuousRowIndex<'dae>,
    ) -> Result<Self, LowerError> {
        let plan = causal_discrete_plan(view)?;
        let mut transaction_owners = vec![None; view.variable_count()];
        for (id, transaction) in view.model_event_transactions() {
            for target in transaction.targets() {
                transaction_owners[target.variable() as usize] = Some(id);
            }
        }
        Ok(Self {
            transaction_owners,
            same_tick_definitions: std::rc::Rc::new(
                rumoca_phase_structural::SameTickDefinitions::derive_with_matched_sources(
                    view,
                    &plan,
                    derivatives.derivative_sources(),
                    derivatives.algebraic_sources(),
                )?,
            ),
            event_iteration_owners: vec![None; view.variable_count()],
            selected_event_variables: selected_event_variables(view, &plan),
            ..Self::default()
        })
    }

    fn claim_scalar_event_owner(
        &mut self,
        variable: dae::VariableId<'dae>,
        target: solve::ScalarSlot,
        span: Span,
    ) -> Result<(), LowerError> {
        let variable_index = variable.index() as usize;
        let row = self.targets.len();
        if self.selected_event_variables.contains(&variable.index()) {
            return self.claim_selected_event_owner(
                variable,
                SelectedEventOwner {
                    base: target,
                    width: 1,
                    owner: solve::EventIterationOwner::ScalarRows { start_row: row },
                },
                span,
            );
        }
        let claim = self
            .event_iteration_owners
            .get_mut(variable_index)
            .ok_or_else(|| LowerError::contract("event owner variable is out of bounds", span))?;
        match claim {
            None => {
                *claim = Some(EventIterationOwnerClaim::ScalarRows {
                    start_row: row,
                    base: target,
                    claimed: 1,
                });
            }
            Some(EventIterationOwnerClaim::ScalarRows {
                start_row,
                base,
                claimed,
            }) => {
                let expected_row = start_row.checked_add(*claimed).ok_or_else(|| {
                    LowerError::contract("event owner scalar-row range overflow", span)
                })?;
                let expected_target = offset_runtime_slot(*base, *claimed, span)?;
                if row != expected_row || target != expected_target {
                    return Err(LowerError::contract(
                        "event owner scalar rows are not one contiguous target run",
                        span,
                    ));
                }
                *claimed += 1;
            }
            Some(EventIterationOwnerClaim::StructuredUpdate { .. }) => {
                return Err(LowerError::contract(
                    "event coordinate has both scalar and structured owners",
                    span,
                ));
            }
            Some(EventIterationOwnerClaim::GuardedAssignment { .. }) => {
                return Err(LowerError::contract(
                    "event coordinate has both scalar and guarded owners",
                    span,
                ));
            }
            Some(EventIterationOwnerClaim::EventTransaction { .. }) => {
                return Err(LowerError::contract(
                    "event coordinate has both scalar and transaction owners",
                    span,
                ));
            }
        }
        Ok(())
    }

    fn claim_structured_event_owner(
        &mut self,
        variable: dae::VariableId<'dae>,
        update_index: usize,
        span: Span,
    ) -> Result<(), LowerError> {
        if self.selected_event_owners.contains_key(&variable.index()) {
            return Err(LowerError::contract(
                "event coordinate has both selected and structured producer owners",
                span,
            ));
        }
        let claim = self
            .event_iteration_owners
            .get_mut(variable.index() as usize)
            .ok_or_else(|| LowerError::contract("event owner variable is out of bounds", span))?;
        if claim.is_some() {
            return Err(LowerError::contract(
                "event coordinate has more than one producer owner",
                span,
            ));
        }
        *claim = Some(EventIterationOwnerClaim::StructuredUpdate { update_index });
        Ok(())
    }

    fn claim_guarded_event_owner(
        &mut self,
        variable: dae::VariableId<'dae>,
        program_index: usize,
        target_range_index: usize,
        base: solve::ScalarSlot,
        width: usize,
        span: Span,
    ) -> Result<(), LowerError> {
        if self.selected_event_variables.contains(&variable.index()) {
            return self.claim_selected_event_owner(
                variable,
                SelectedEventOwner {
                    base,
                    width,
                    owner: solve::EventIterationOwner::GuardedAssignment {
                        program_index,
                        target_range_index,
                    },
                },
                span,
            );
        }
        let claim = self
            .event_iteration_owners
            .get_mut(variable.index() as usize)
            .ok_or_else(|| LowerError::contract("event owner variable is out of bounds", span))?;
        if claim.is_some() {
            return Err(LowerError::contract(
                "event coordinate has more than one producer owner",
                span,
            ));
        }
        *claim = Some(EventIterationOwnerClaim::GuardedAssignment {
            program_index,
            target_range_index,
        });
        Ok(())
    }

    fn claim_event_transaction(
        &mut self,
        view: dae::DaeView<'dae>,
        program_index: usize,
        transaction: &mut super::typed_functions::model_events::PendingEventTransaction<'dae>,
    ) -> Result<(), LowerError> {
        let transaction_span = transaction.provenance();
        let targets = transaction
            .target_projections()
            .map(|(variable, base, value_type)| {
                (variable, base, value_type.scalar_count() as usize)
            })
            .collect::<Vec<_>>();
        let transaction_targets = targets
            .iter()
            .map(|(variable, _, _)| *variable)
            .collect::<Vec<_>>();
        for (target_index, (variable, base, scalar_count)) in targets.into_iter().enumerate() {
            let span = view
                .variable(variable)
                .map(|variable| variable.declaration().span())
                .ok_or_else(|| {
                    LowerError::contract(
                        "checked transaction target variable no longer resolves",
                        transaction_span,
                    )
                })?;
            let claim = self
                .event_iteration_owners
                .get_mut(variable.index() as usize)
                .ok_or_else(|| {
                    LowerError::contract("transaction target variable is out of bounds", span)
                })?;
            let producer = match claim.take() {
                Some(EventIterationOwnerClaim::ScalarRows {
                    start_row,
                    base: producer_base,
                    claimed,
                }) if producer_base == base && claimed == scalar_count => {
                    solve::EventTransactionProducerOwner::ScalarRows { start_row }
                }
                Some(EventIterationOwnerClaim::StructuredUpdate { update_index }) => {
                    solve::EventTransactionProducerOwner::StructuredUpdate { update_index }
                }
                Some(EventIterationOwnerClaim::GuardedAssignment {
                    program_index,
                    target_range_index,
                }) => solve::EventTransactionProducerOwner::GuardedAssignment {
                    program_index,
                    target_range_index,
                },
                Some(EventIterationOwnerClaim::ScalarRows { .. }) => {
                    return Err(LowerError::contract(
                        "transaction target does not exactly cover its scalar producer",
                        span,
                    ));
                }
                Some(EventIterationOwnerClaim::EventTransaction { .. }) => {
                    return Err(LowerError::contract(
                        "transaction target is already owned by another transaction",
                        span,
                    ));
                }
                None => {
                    return Err(LowerError::contract(
                        "transaction target has no exact event producer",
                        span,
                    ));
                }
            };
            transaction.push_producer_owner(producer);
            *claim = Some(EventIterationOwnerClaim::EventTransaction {
                program_index,
                target_index,
            });
        }
        self.clocked_producers.push(PendingClockedProducer {
            read_context: rumoca_phase_structural::SameTickReadContext::ClockPartition,
            step: PendingClockedStep::EventTransaction { program_index },
            clock_owners: transaction.clock_owners().to_vec(),
            targets: transaction_targets,
            value_reads: transaction.same_tick_value_reads().to_vec(),
            condition_reads: Vec::new(),
            span: transaction_span,
        });
        Ok(())
    }

    fn claim_selected_event_owner(
        &mut self,
        variable: dae::VariableId<'dae>,
        owner: SelectedEventOwner,
        span: Span,
    ) -> Result<(), LowerError> {
        if self.event_iteration_owners[variable.index() as usize].is_some() {
            return Err(LowerError::contract(
                "selected producer overlaps a whole-declaration owner",
                span,
            ));
        }
        self.selected_event_owners
            .entry(variable.index())
            .or_default()
            .push(owner);
        Ok(())
    }

    fn selected_iteration_owner(
        &self,
        variable: dae::VariableId<'dae>,
        role: dae::VariableRole,
        current_base: usize,
        scalar_count: usize,
        partitions: &mut Vec<solve::EventIterationPartition>,
        span: Span,
    ) -> Result<solve::EventIterationOwner, LowerError> {
        let Some(owners) = self.selected_event_owners.get(&variable.index()) else {
            return self.event_iteration_owner(variable, scalar_count, span);
        };
        let first_partition = partitions.len();
        let mut ordered = owners.clone();
        ordered.sort_by_key(|owner| match owner.base {
            solve::ScalarSlot::P { index, .. } => index,
            _ => usize::MAX,
        });
        let mut cursor = 0usize;
        for owner in ordered {
            let solve::ScalarSlot::P { index, .. } = owner.base else {
                return Err(LowerError::contract(
                    "selected event target is not P-backed",
                    span,
                ));
            };
            let start = index.checked_sub(current_base).ok_or_else(|| {
                LowerError::contract("selected event target precedes its declaration", span)
            })?;
            if start < cursor
                || start
                    .checked_add(owner.width)
                    .is_none_or(|end| end > scalar_count)
            {
                return Err(LowerError::contract(
                    "selected event producer ranges overlap or leave storage",
                    span,
                ));
            }
            if start > cursor && role != dae::VariableRole::DiscreteReal {
                return Err(LowerError::contract(
                    "selected m lacks a held definition",
                    span,
                ));
            }
            if start > cursor {
                partitions.push(solve::EventIterationPartition {
                    scalar_start: cursor,
                    scalar_count: start - cursor,
                    owner: solve::EventIterationOwner::Hold,
                });
            }
            partitions.push(solve::EventIterationPartition {
                scalar_start: start,
                scalar_count: owner.width,
                owner: owner.owner,
            });
            cursor = start + owner.width;
        }
        if cursor < scalar_count && role != dae::VariableRole::DiscreteReal {
            return Err(LowerError::contract(
                "selected m lacks complete definition coverage",
                span,
            ));
        }
        if cursor < scalar_count {
            partitions.push(solve::EventIterationPartition {
                scalar_start: cursor,
                scalar_count: scalar_count - cursor,
                owner: solve::EventIterationOwner::Hold,
            });
        }
        Ok(solve::EventIterationOwner::Partitioned {
            first_partition,
            partition_count: partitions.len() - first_partition,
        })
    }

    fn event_iteration_owner(
        &self,
        variable: dae::VariableId<'dae>,
        scalar_count: usize,
        span: Span,
    ) -> Result<solve::EventIterationOwner, LowerError> {
        match self
            .event_iteration_owners
            .get(variable.index() as usize)
            .copied()
            .flatten()
        {
            None => Ok(solve::EventIterationOwner::Hold),
            Some(EventIterationOwnerClaim::ScalarRows {
                start_row, claimed, ..
            }) if claimed == scalar_count => {
                Ok(solve::EventIterationOwner::ScalarRows { start_row })
            }
            Some(EventIterationOwnerClaim::ScalarRows { .. }) => Err(LowerError::contract(
                "event owner does not cover the complete variable",
                span,
            )),
            Some(EventIterationOwnerClaim::StructuredUpdate { update_index }) => {
                Ok(solve::EventIterationOwner::StructuredUpdate { update_index })
            }
            Some(EventIterationOwnerClaim::GuardedAssignment {
                program_index,
                target_range_index,
            }) => Ok(solve::EventIterationOwner::GuardedAssignment {
                program_index,
                target_range_index,
            }),
            Some(EventIterationOwnerClaim::EventTransaction {
                program_index,
                target_index,
            }) => Ok(solve::EventIterationOwner::EventTransaction {
                program_index,
                target_index,
            }),
        }
    }

    fn push(
        &mut self,
        program: Vec<solve::LinearOp>,
        span: Span,
        target: solve::ScalarSlot,
        role: solve::DiscreteRowRole,
        pre_mode: solve::DiscreteEventPreMode,
        clock_owner: Option<solve::PeriodicClockId>,
    ) {
        let output = self.targets.len();
        self.rows.push(program, span, output);
        self.targets.push(target);
        self.roles.push(role);
        self.pre_modes.push(pre_mode);
        self.clock_owners.push(clock_owner);
    }

    fn push_contiguous_group(
        &mut self,
        program: Vec<solve::LinearOp>,
        variable: dae::VariableId<'dae>,
        targets: &[solve::ScalarSlot],
        metadata: ContiguousGroupMetadata,
    ) -> Result<(), LowerError> {
        let ContiguousGroupMetadata {
            span,
            role,
            pre_mode,
            clock_owner,
        } = metadata;
        let first_output = self.targets.len();
        for &target in targets {
            self.claim_scalar_event_owner(variable, target, span)?;
            self.targets.push(target);
            self.roles.push(role);
            self.pre_modes.push(pre_mode);
            self.clock_owners.push(clock_owner);
        }
        self.rows
            .push_outputs(program, span, first_output..first_output + targets.len());
        Ok(())
    }

    fn push_owner_group(
        &mut self,
        program: Vec<solve::LinearOp>,
        outputs: &[(
            dae::VariableId<'dae>,
            solve::ScalarSlot,
            solve::DiscreteEventPreMode,
        )],
        span: Span,
        role: solve::DiscreteRowRole,
        clock_owner: Option<solve::PeriodicClockId>,
    ) -> Result<(), LowerError> {
        let first_output = self.targets.len();
        for &(variable, target, pre_mode) in outputs {
            self.claim_scalar_event_owner(variable, target, span)?;
            self.targets.push(target);
            self.roles.push(role);
            self.pre_modes.push(pre_mode);
            self.clock_owners.push(clock_owner);
        }
        self.rows
            .push_outputs(program, span, first_output..first_output + outputs.len());
        Ok(())
    }

    fn push_group(
        &mut self,
        program: Vec<solve::LinearOp>,
        targets: &[GuardedTarget<'dae>],
        role: solve::DiscreteRowRole,
    ) -> Result<(), LowerError> {
        let first = targets
            .first()
            .expect("guarded-target partition is always nonempty");
        let program_index = self.guarded_assignments.len();
        let provenance = first
            .span
            .require_provenance("guarded assignment group")
            .map_err(|_| {
                LowerError::contract(
                    "guarded assignment group has no source provenance",
                    first.span,
                )
            })?;
        let owner = PendingGuardedAssignment {
            program,
            provenance,
            target_ranges: targets
                .iter()
                .map(|target| (target.target_base, target.width))
                .collect(),
            role,
            pre_mode: first.pre_mode,
            clock_owners: first.clock_owners.clone(),
        };
        if role == solve::DiscreteRowRole::Equation {
            for (target_range_index, target) in targets.iter().enumerate() {
                self.claim_guarded_event_owner(
                    target.variable,
                    program_index,
                    target_range_index,
                    target.target_base,
                    target.width,
                    target.span,
                )?;
            }
        }
        self.guarded_assignments.push(owner);
        Ok(())
    }

    fn push_root_refresh_candidate(
        &mut self,
        program: Vec<solve::LinearOp>,
        span: Span,
        target: solve::ScalarSlot,
    ) {
        self.root_refresh_candidates.push(RootRefreshCandidate {
            program,
            span,
            target,
        });
    }

    /// Record one clock-owned producer for SOLVE-C57 same-tick order issuance.
    fn record_clocked_producer(
        &mut self,
        step: PendingClockedStep,
        clock_owner: solve::PeriodicClockId,
        targets: Vec<dae::VariableId<'dae>>,
        value_reads: Vec<dae::ExprId<'dae>>,
        condition_reads: Vec<dae::ConditionId<'dae>>,
        span: Span,
    ) {
        self.clocked_producers.push(PendingClockedProducer {
            read_context: rumoca_phase_structural::SameTickReadContext::ClockPartition,
            step,
            clock_owners: vec![clock_owner],
            targets,
            value_reads,
            condition_reads,
            span,
        });
    }

    /// Whether any of the producer's targets is owned by an event transaction.
    ///
    /// A DAE-C21/SOLVE-C55 transaction target's equation-shaped projection is
    /// excluded from C57 admission. The transaction itself replaces those
    /// projections as one opaque outer producer in the issued order.
    fn producer_owned_by_transaction(&self, producer: &PendingClockedProducer<'dae>) -> bool {
        producer.targets.iter().any(|target| {
            matches!(
                self.event_iteration_owners
                    .get(target.index() as usize)
                    .copied()
                    .flatten(),
                Some(EventIterationOwnerClaim::EventTransaction { .. })
            )
        })
    }

    fn finish(
        mut self,
        root_relation_targets: &[Option<solve::ScalarSlot>],
        (relation_memory_parameter_indices, initial_mode): (&[usize], Option<usize>),
        clock_activation_parameter_indices: &[usize],
        continuous: &solve::ContinuousSolveSystem,
        state_scalar_count: usize,
    ) -> Result<solve::DiscreteSolveSystem, LowerError> {
        self.partition_root_relation_refresh(root_relation_targets);
        let observed_rows = std::mem::take(&mut self.observed_rows);
        let runtime_assignment_rhs = self.runtime_rows.into_scalar_block()?;
        let runtime_assignment_roles = solve::derive_runtime_assignment_roles(
            &runtime_assignment_rhs,
            &self.runtime_targets,
            relation_memory_parameter_indices,
            initial_mode,
        )?;
        let history_sensitive = integrator_history_sensitive_slots(
            continuous,
            &runtime_assignment_rhs,
            &self.runtime_targets,
            state_scalar_count,
        );
        let root_reachable = solve::derive_root_reachable_runtime_rows(
            &runtime_assignment_rhs,
            &self.runtime_targets,
            root_relation_targets,
            &runtime_assignment_roles,
        )?;
        let post_commit_assignment_runtime_rows = issue_post_commit_rows(
            PostCommitIssue {
                rows: &mut self.post_commit_rows,
                targets: &mut self.post_commit_targets,
                runtime_targets: &self.runtime_targets,
            },
            &runtime_assignment_rhs,
            &runtime_assignment_roles,
            root_reachable,
        );
        let post_commit_assignment_rhs = self.post_commit_rows.into_scalar_block()?;
        let clock_partition_intermediates =
            self.clock_partition_intermediates.into_scalar_block()?;
        let rhs = self.rows.into_scalar_block()?;
        // `SolveProblemShapeContractError` is a construction-time contract report,
        // not a hot-path value: boxing it would add an allocation to every
        // rejection to save moving 128 bytes on a path that then aborts.
        #[allow(clippy::result_large_err)]
        let guarded_assignments = self
            .guarded_assignments
            .into_iter()
            .map(|pending| {
                let effect = pending_integrator_history_effect(
                    &pending.target_ranges,
                    history_sensitive.as_ref(),
                    state_scalar_count,
                );
                solve::GuardedAssignmentProgram::checked(
                    pending.program,
                    pending.provenance,
                    pending.target_ranges,
                    pending.role,
                    pending.pre_mode,
                    false,
                    effect,
                    pending.clock_owners,
                )
            })
            .collect::<Result<Vec<_>, _>>()?;
        let mut discrete = solve::DiscreteSolveSystem {
            event_iteration_plan: solve::EventIterationPlan::default(),
            runtime_assignment_rhs,
            runtime_assignment_targets: self.runtime_targets,
            runtime_assignment_roles,
            post_commit_assignment_rhs,
            post_commit_assignment_targets: self.post_commit_targets,
            post_commit_assignment_runtime_rows,
            update_targets: self.targets,
            row_roles: self.roles,
            pre_modes: self.pre_modes,
            observation_refresh: vec![false; rhs.len()],
            observation_refresh_reads_y: false,
            integrator_history_effects: vec![solve::IntegratorHistoryEffect::Restart; rhs.len()],
            clock_owners: self.clock_owners,
            guarded_assignments,
            event_transactions: Vec::new(),
            structured_rhs: self.structured_rhs,
            structured_updates: self.structured_updates,
            clock_partition_order: self.clock_partition_order,
            clock_partition_intermediates,
            clock_partition_intermediate_targets: self.clock_partition_intermediate_targets,
            clock_partition_intermediate_clocks: self.clock_partition_intermediate_clocks,
            rhs,
        };
        if let Some(sensitive) = history_sensitive.as_ref() {
            apply_integrator_history_effects(&mut discrete, sensitive, state_scalar_count);
        }
        derive_observation_refresh(
            &mut discrete,
            clock_activation_parameter_indices,
            &observed_rows,
        )?;
        Ok(discrete)
    }

    /// Derive the runtime refresh plan for combinational owners fed by root
    /// relation memory.
    ///
    /// The source event rows remain authoritative and retain their original
    /// order. The event-iteration plan admits every unconditional, unclocked
    /// `FollowCurrent` owner in the transitive scalar dependency closure of an
    /// aligned root-memory target. The post-commit plan is constructed from the
    /// same typed candidates. The checked post-commit projection is derived
    /// later from the finalized runtime plan and its certified relation roles.
    /// Dependency forms that the compact proof cannot read remain event-only.
    fn partition_root_relation_refresh(
        &mut self,
        root_relation_targets: &[Option<solve::ScalarSlot>],
    ) {
        let candidates = std::mem::take(&mut self.root_refresh_candidates);
        let root_reachable = root_relation_targets
            .iter()
            .flatten()
            .copied()
            .filter_map(history_dependency_slot)
            .collect::<BTreeSet<_>>();
        let selected = select_root_refresh_candidates(&candidates, root_reachable);
        for (candidate, selected) in candidates.into_iter().zip(selected) {
            if selected {
                let output = self.runtime_targets.len();
                self.runtime_rows
                    .push(candidate.program, candidate.span, output);
                self.runtime_targets.push(candidate.target);
            }
        }
    }
}

#[derive(Clone, Copy)]
struct ContiguousGroupMetadata {
    span: Span,
    role: solve::DiscreteRowRole,
    pre_mode: solve::DiscreteEventPreMode,
    clock_owner: Option<solve::PeriodicClockId>,
}

fn offset_runtime_slot(
    base: solve::ScalarSlot,
    offset: usize,
    span: Span,
) -> Result<solve::ScalarSlot, LowerError> {
    match base {
        solve::ScalarSlot::P { index, .. } => index
            .checked_add(offset)
            .map(solve::scalar_slot_p)
            .ok_or_else(|| LowerError::contract("event owner P range overflow", span)),
        solve::ScalarSlot::Y { index, .. } => index
            .checked_add(offset)
            .map(solve::scalar_slot_y)
            .ok_or_else(|| LowerError::contract("event owner Y range overflow", span)),
        solve::ScalarSlot::Time | solve::ScalarSlot::Constant(_) => Err(LowerError::contract(
            "event owner is not runtime-backed",
            span,
        )),
    }
}

fn select_root_refresh_candidates(
    candidates: &[RootRefreshCandidate],
    mut reachable: BTreeSet<HistoryDependencySlot>,
) -> Vec<bool> {
    let mut selected = vec![false; candidates.len()];
    loop {
        let mut progress = false;
        for (index, candidate) in candidates.iter().enumerate() {
            if selected[index] {
                continue;
            }
            let mut dependencies = BTreeSet::new();
            if collect_linear_op_dependencies(&candidate.program, &mut dependencies).is_none()
                || dependencies.is_disjoint(&reachable)
            {
                continue;
            }
            let Some(target) = history_dependency_slot(candidate.target) else {
                continue;
            };
            selected[index] = true;
            progress |= reachable.insert(target);
        }
        if !progress {
            break;
        }
    }
    selected
}

struct RootRefreshCandidate {
    program: Vec<solve::LinearOp>,
    span: Span,
    target: solve::ScalarSlot,
}

fn lower_discrete_real_equations<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &mut DiscreteRows<'dae>,
) -> Result<(), LowerError> {
    let definitions = resolve_discrete_real_definitions(view)?;
    let mut conditional = Vec::new();
    let mut event_clocked = Vec::new();
    let mut element_units = BTreeMap::<u32, (dae::VariableId<'dae>, Span, Vec<_>)>::new();
    for (definition, equation) in definitions.into_iter().zip(view.discrete_real_equations()) {
        let Some(definition) = definition else {
            continue;
        };
        let (value, element) = (definition.value(), definition.element());
        let span = equation.provenance().span();
        let variable = dae::VariableId::from(definition.target());
        // MLS §16.3: an event clock's partition is active only on its ticks,
        // so its rows, unconditional or under `when c`, are guarded updates on
        // the clock's tick condition.
        if let Some((event_clock, tick)) = clocks.variable_trigger(variable) {
            if let dae::DiscreteRealActivation::When { trigger, guard } = equation.activation()
                && (condition_clock_owner(view, trigger).is_none()
                    || condition_clock_owner(view, guard).is_none())
            {
                return Err(LowerError::non_computable(
                    "an event-clock row is activated by a condition other than its clock",
                    span,
                ));
            }
            event_clocked.push(EventUpdate {
                trigger: tick,
                guard: tick,
                variable,
                element,
                value,
                span,
                clock: None,
                event_clock: Some(event_clock),
            });
            continue;
        }
        match equation.activation() {
            dae::DiscreteRealActivation::Always if element.is_some() => {
                element_units
                    .entry(variable.index())
                    .or_insert_with(|| (variable, span, Vec::new()))
                    .2
                    .push((element, value));
            }
            dae::DiscreteRealActivation::Always => {
                lower_unconditional_discrete_real(
                    view,
                    layout,
                    clocks,
                    rows,
                    variable,
                    &[(None, value)],
                    span,
                )?;
            }
            dae::DiscreteRealActivation::When { trigger, guard } => {
                conditional.push(EventUpdate {
                    trigger,
                    guard,
                    variable,
                    element,
                    value,
                    span,
                    clock: checked_discrete_real_activation_clock(
                        view, clocks, variable, guard, span,
                    )?,
                    event_clock: None,
                });
            }
        }
    }
    for (variable, span, units) in element_units.into_values() {
        lower_unconditional_discrete_real(view, layout, clocks, rows, variable, &units, span)?;
    }
    let event_clock_targets = guarded_targets_of(view, layout, clocks, &event_clocked)?;
    rows.guarded_equation_targets.extend(event_clock_targets);
    let conditional_targets = guarded_targets_of(view, layout, clocks, &conditional)?;
    rows.guarded_equation_targets.extend(conditional_targets);
    Ok(())
}

/// One unconditional discrete Real definition unit: the whole coordinate
/// (`None`) or one row-major scalar element of an array coordinate.
type DefinitionUnit<'dae> = (Option<u32>, dae::ExprId<'dae>);

/// Lower every unconditional definition of one discrete Real coordinate. The
/// element definitions of one array coordinate are issued as consecutive rows
/// of a single producer, so the same-tick schedule still sees one writer per
/// coordinate (SOLVE-C57).
fn lower_unconditional_discrete_real<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &mut DiscreteRows<'dae>,
    variable: dae::VariableId<'dae>,
    units: &[DefinitionUnit<'dae>],
    span: Span,
) -> Result<(), LowerError> {
    let clock = clocks.variable_owner(variable);
    let sampled = clocks.variable_is_sampled(variable);
    let value_reads = if sampled {
        Vec::new()
    } else {
        units.iter().map(|(_, value)| *value).collect()
    };
    if let (Some((clock_id, solve_clock)), [(None, value)]) = (clock, units)
        && scalar_count(view, *value) > 1
    {
        let compiler = layout.scalar_compiler(view, None);
        let program = if sampled {
            compiler.sampled_aggregate_program(clock_id, *value)?
        } else {
            compiler.clocked_aggregate_program(clock_id, *value)?
        };
        let targets = (0..scalar_count(view, *value))
            .map(|scalar| variable_scalar_slot(layout, variable.index(), scalar, span))
            .collect::<Result<Vec<_>, _>>()?;
        let start_row = rows.targets.len();
        rows.record_clocked_producer(
            PendingClockedStep::ScalarRows {
                start_row,
                count: targets.len(),
            },
            solve_clock,
            vec![variable],
            value_reads,
            Vec::new(),
            span,
        );
        return rows.push_contiguous_group(
            program,
            variable,
            &targets,
            ContiguousGroupMetadata {
                span,
                role: solve::DiscreteRowRole::Equation,
                pre_mode: expression_pre_mode(view, *value, sampled),
                clock_owner: Some(solve_clock),
            },
        );
    }
    let first_row = rows.targets.len();
    for &(element, value) in units {
        for scalar in 0..scalar_count(view, value) {
            let compiler = layout.scalar_compiler(view, None);
            let program = match clock {
                Some((clock, _)) if sampled => compiler.sampled_program(clock, value, scalar)?,
                Some((clock, _)) => compiler.clocked_program(clock, value, scalar)?,
                None => compiler.program(value, scalar)?,
            };
            let offset = element.map_or(scalar, |element| element as usize);
            let target = variable_scalar_slot(layout, variable.index(), offset, span)?;
            rows.claim_scalar_event_owner(variable, target, span)?;
            rows.push(
                program,
                span,
                target,
                solve::DiscreteRowRole::Equation,
                expression_pre_mode(view, value, sampled),
                clock.map(|(_, solve)| solve),
            );
        }
    }
    if let Some((_, clock_owner)) = clock {
        rows.record_clocked_producer(
            PendingClockedStep::ScalarRows {
                start_row: first_row,
                count: rows.targets.len() - first_row,
            },
            clock_owner,
            vec![variable],
            value_reads,
            Vec::new(),
            span,
        );
    }
    Ok(())
}

fn scalar_count<'dae>(view: dae::DaeView<'dae>, value: dae::ExprId<'dae>) -> usize {
    view.expression(value)
        .expect("checked discrete definition value resolves")
        .value_type()
        .scalar_count()
        .expect("checked expression scalar capacity")
}

/// Orients every discrete `Real` row toward the coordinate that row defines.
///
/// A row that names a whole discrete `Real` coordinate on exactly one side
/// states its own causality. A row that names one on *each* side states only
/// that the two are equal: MLS §9.1 connection equations between clocked
/// signals — `connect(sample.y, assignClock.u)` in the `Modelica.Clocked`
/// examples — have that shape, and their target is whichever coordinate the
/// rest of the partition leaves undefined.
///
/// A two-sided row is therefore oriented by forced elimination: it takes the one
/// candidate that no other row already defines. The one-sided rows state the
/// initial set of defined coordinates — several `when` branches may define the
/// same coordinate, so that set is a union and never an exclusive claim — and
/// each forced two-sided orientation extends it until no further row is forced.
/// A row that never becomes forced admits more than one causality and is
/// reported at its own span, never guessed.
pub(super) fn resolve_discrete_real_definitions<'dae>(
    view: dae::DaeView<'dae>,
) -> Result<Vec<Option<rumoca_phase_structural::DiscreteRealDefinition<'dae>>>, LowerError> {
    let plan = causal_discrete_plan(view)?;
    Ok((0..view.discrete_real_equation_count())
        .map(|index| plan.discrete_real_definition(index))
        .collect())
}

/// The causal orientation of every discrete Real row, or the row it cannot
/// orient reported at its own span.
fn causal_discrete_plan<'dae>(
    view: dae::DaeView<'dae>,
) -> Result<rumoca_phase_structural::CausalDiscretePlan<'dae>, LowerError> {
    rumoca_phase_structural::CausalDiscretePlan::derive(view).map_err(|error| {
        let rumoca_phase_structural::CausalDiscreteError::NonComputable { span } = error;
        LowerError::non_computable(
            "coupled discrete Real residual is not an explicit computable definition",
            span,
        )
    })
}

fn lower_event_actions<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    discrete: &mut DiscreteRows<'dae>,
    actions: &mut Vec<solve::SolveEventAction>,
    action_conditions: &mut ScalarRows,
) -> Result<(), LowerError> {
    let mut updates = Vec::new();
    for (_, action) in view.event_actions() {
        match action.operation() {
            dae::EventActionOperation::Assert { message } => {
                push_message_action(
                    MessageActionContext {
                        view,
                        layout,
                        clocks,
                    },
                    action,
                    message,
                    solve::SolveEventActionKind::Assert,
                    None,
                    actions,
                    action_conditions,
                )?;
            }
            dae::EventActionOperation::Warning { message, condition } => {
                push_message_action(
                    MessageActionContext {
                        view,
                        layout,
                        clocks,
                    },
                    action,
                    message,
                    solve::SolveEventActionKind::Warning,
                    Some(condition),
                    actions,
                    action_conditions,
                )?;
            }
            dae::EventActionOperation::Terminate { message } => {
                push_message_action(
                    MessageActionContext {
                        view,
                        layout,
                        clocks,
                    },
                    action,
                    message,
                    solve::SolveEventActionKind::Terminate,
                    None,
                    actions,
                    action_conditions,
                )?;
            }
            dae::EventActionOperation::Print { message } => {
                push_message_action(
                    MessageActionContext {
                        view,
                        layout,
                        clocks,
                    },
                    action,
                    message,
                    solve::SolveEventActionKind::Print,
                    None,
                    actions,
                    action_conditions,
                )?;
            }
            dae::EventActionOperation::Procedure { function, .. } => {
                let span = action.provenance().span();
                return Err(
                    crate::CallLoweringError::unsupported_procedure(view, function, span)
                        .into_lower_error(span),
                );
            }
            dae::EventActionOperation::Invoke { call } => {
                let clock = condition_clock_owner(view, action.guard());
                let memory =
                    condition_memory(layout, action.trigger(), action.provenance().span())?;
                layout
                    .discrete_scalar_compiler(view, None)
                    .schedule_event_call(clock, (action.trigger(), action.guard(), call, memory))?;
            }
            dae::EventActionOperation::Reinitialize { state, value } => {
                updates.push(EventUpdate {
                    trigger: action.trigger(),
                    guard: action.guard(),
                    variable: dae::VariableId::from(state),
                    element: None,
                    value,
                    span: action.provenance().span(),
                    clock: condition_clock_owner(view, action.guard()),
                    event_clock: None,
                });
            }
        }
    }
    lower_guarded_updates(
        view,
        layout,
        clocks,
        discrete,
        &updates,
        solve::DiscreteRowRole::EventAction,
    )
}

#[derive(Clone, Copy)]
struct EventUpdate<'dae> {
    trigger: dae::ConditionId<'dae>,
    guard: dae::ConditionId<'dae>,
    variable: dae::VariableId<'dae>,
    element: Option<u32>,
    value: dae::ExprId<'dae>,
    span: Span,
    clock: Option<dae::ClockId<'dae>>,
    /// The MLS §16.3 event clock whose tick guards this update, if any.
    event_clock: Option<dae::ClockId<'dae>>,
}

pub(in crate::lower) type GuardedAssignment<'dae> = (
    dae::ConditionId<'dae>,
    dae::ConditionId<'dae>,
    dae::ExprId<'dae>,
    usize,
);

pub(in crate::lower) struct GuardedTarget<'dae> {
    pub(in crate::lower) variable: dae::VariableId<'dae>,
    pub(in crate::lower) target_base: solve::ScalarSlot,
    pub(in crate::lower) width: usize,
    pub(in crate::lower) span: Span,
    pub(in crate::lower) branches: Vec<GuardedAssignment<'dae>>,
    pub(in crate::lower) pre_mode: solve::DiscreteEventPreMode,
    pub(in crate::lower) clock: Option<(dae::ClockId<'dae>, solve::PeriodicClockId)>,
    /// The periodic clocks that own the target, sorted and distinct: `clock`'s
    /// alone, or, for an ordinary `when`/`elsewhen` whose branches are each
    /// activated by a periodic clock though not all by one, every branch's
    /// clock (MLS §8.6). Empty when unclocked. The owners issue the target in
    /// the clock-partition schedule, after the same-tick producers it reads.
    pub(in crate::lower) clock_owners: Vec<solve::PeriodicClockId>,
    /// An ordinary target with a branch a periodic clock activates and a
    /// branch none does: accepted as before and reported as a warning
    /// ([`periodic_schedule::ordinary_mixed_clock_targets`]).
    pub(in crate::lower) mixed_clock_branches: bool,
    /// The MLS §16.3 event clock whose tick guards the target: the program is
    /// compiled under it, though it has no periodic schedule.
    pub(in crate::lower) event_clock: Option<dae::ClockId<'dae>>,
    /// The target is a sampled value of its event clock (MLS §16.5.1
    /// `sample(u, c)`), so its value reads every continuous-time operand at
    /// its left limit, the event-entry value, however often the tick's pass
    /// settles.
    pub(in crate::lower) sampled: bool,
    pub(in crate::lower) dynamic_branch_count: usize,
    pub(in crate::lower) fallback_branch: Option<usize>,
}

fn lower_guarded_updates<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &mut DiscreteRows<'dae>,
    updates: &[EventUpdate<'dae>],
    role: solve::DiscreteRowRole,
) -> Result<(), LowerError> {
    let mut targets = guarded_targets_of(view, layout, clocks, updates)?;
    lower_guarded_targets(view, layout, clocks, rows, &mut targets, role)
}

fn guarded_targets_of<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    updates: &[EventUpdate<'dae>],
) -> Result<Vec<GuardedTarget<'dae>>, LowerError> {
    let mut targets = Vec::<GuardedTarget<'dae>>::new();
    let ordinary_clocks = ordinary_update_clocks(view, clocks, updates);
    let ordinary_clock_sets = ordinary_update_clock_sets(view, clocks, updates);
    let mixed_clock_targets = ordinary_mixed_clock_targets(view, clocks, updates);
    for update in updates {
        let expression = view
            .expression(update.value)
            .expect("checked event update expression resolves");
        let sampled = update.event_clock.is_some() && clocks.variable_is_sampled(update.variable);
        let pre_mode = merge_pre_mode(
            expression_pre_mode(view, update.value, sampled),
            merge_pre_mode(
                condition_pre_mode(view, update.trigger),
                condition_pre_mode(view, update.guard),
            ),
        );
        let width = expression
            .value_type()
            .scalar_count()
            .expect("checked event update scalar capacity");
        let offset = update.element.map_or(0, |element| element as usize);
        let target_base =
            variable_scalar_slot(layout, update.variable.index(), offset, update.span)?;
        let mut clock = update
            .clock
            .map(|clock| clocks.clock(clock).map(|solve| (clock, solve)))
            .transpose()?;
        if ordinary_clocks
            .get(&update.variable.index())
            .is_some_and(Option::is_none)
        {
            clock = None;
        }
        let clock_set = match clock {
            Some(_) => &[][..],
            None => ordinary_clock_sets
                .get(&update.variable.index())
                .map_or(&[][..], Vec::as_slice),
        };
        let trigger_memory = condition_memory(layout, update.trigger, update.span)?;
        let branch = (update.trigger, update.guard, update.value, trigger_memory);
        record_guarded_target(
            &mut targets,
            GuardedTargetMetadata {
                variable: update.variable,
                target_base,
                width,
                pre_mode,
                span: update.span,
                event_clock: update.event_clock,
                sampled,
            },
            branch,
            clock,
            clock_set,
        )?;
    }
    for target in &mut targets {
        target.mixed_clock_branches = mixed_clock_targets.contains(&target.variable.index());
    }
    Ok(targets)
}

fn lower_guarded_targets<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
    clocks: &LoweredClocks<'dae>,
    rows: &mut DiscreteRows<'dae>,
    targets: &mut [GuardedTarget<'dae>],
    role: solve::DiscreteRowRole,
) -> Result<(), LowerError> {
    // Reachability and the exact clock-owned unconditional suffix are part of
    // guarded-owner construction, not caller-supplied metadata. Keeping the
    // proof at this single boundary prevents a new DAE owner route from
    // silently constructing a hold-only program with the default plan fields.
    plan_guarded_targets(view, targets)?;
    rows.warnings.extend(
        targets
            .iter()
            .filter(|target| target.mixed_clock_branches)
            .map(|target| {
                let name = view
                    .variable(target.variable)
                    .map_or("", |variable| variable.name().as_str());
                crate::SolveLoweringWarning::mixed_clock_when(name, target.span)
            }),
    );
    // SOLVE-C58 / MLS §8.5: the equations of one event instant are simultaneous, so a
    // producer is issued before every target that reads its current value, and
    // the runtime evaluates the issued programs in that order.
    for target in targets.iter() {
        if is_ordinary_target(clocks, target.variable) {
            rows.ordinary_trigger_edges
                .extend(target.branches.iter().map(|branch| branch.0));
        }
    }
    let exchange =
        SameTickExchange::derive(view, layout, clocks, &rows.same_tick_definitions, targets)?;
    let mut order = exchange.producer_order();
    if role == solve::DiscreteRowRole::Equation {
        clocked_tuple_groups::group_pure_call_projections(
            view, clocks, rows, targets, &exchange, &mut order,
        );
    }
    apply_permutation(targets, &order);
    let definition_owner = guarded_definition_owner(rows, targets);
    let mut first = 0;
    while first < targets.len() {
        let clock = targets[first].clock;
        let event_clock = targets[first].event_clock;
        let mut end = first + 1;
        // Family fusion is restored: a fused program is one entry read, so two
        // clock-owned targets may share it only when neither can observe the
        // other on the tick. SOLVE-C57's same-tick exchange is driven by the
        // issued order over the producers that *do* observe each other, never
        // by splitting every clock-owned family into one program per target.
        // An unclocked family obeys the same rule: its program performs one
        // entry read too, so a member that observes another is issued as its
        // own program after that producer.
        while end < targets.len()
            && same_guarded_group(clocks, rows, &targets[first], &targets[end])
            && exchange.fusable_with_range(&order, first, end)
        {
            end += 1;
        }
        let group = &targets[first..end];
        // A guarded program is one executable block invocation. Its exact
        // function-conditional call frames therefore share one issued owner
        // registry, including call frames discovered in isolated lazy-region
        // compiler forks. This preserves semantic identity before final
        // lowering instead of cloning and rediscovering equal branch bodies.
        let conditional_owners = RefCell::new(FunctionConditionalOwnerRegistry::default());
        let mut compiler = layout
            .scalar_compiler(view, None)
            .with_function_conditional_owners(&conditional_owners);
        if is_ordinary_target(clocks, group[0].variable) {
            compiler = compiler.with_current_definitions(definition_owner.clone());
        }
        let program = compiler.guarded_assignment_group_program(
            clock.map(|(clock, _)| clock).or(event_clock),
            group,
        )?;
        let program_index = rows.guarded_assignments.len();
        rows.push_group(program, group, role)?;
        if !group[0].clock_owners.is_empty() {
            let (value_reads, condition_reads) = guarded_group_same_tick_reads(group);
            let span = group[0].span;
            let group_targets = group.iter().map(|target| target.variable).collect();
            rows.clocked_producers.push(PendingClockedProducer {
                step: PendingClockedStep::GuardedAssignment { program_index },
                read_context: exchange.group_read_context(&order, first, end),
                clock_owners: group[0].clock_owners.clone(),
                targets: group_targets,
                value_reads,
                condition_reads,
                span,
            });
        }
        first = end;
    }
    Ok(())
}

fn record_guarded_target<'dae>(
    targets: &mut Vec<GuardedTarget<'dae>>,
    target: GuardedTargetMetadata<'dae>,
    branch: GuardedAssignment<'dae>,
    clock: Option<(dae::ClockId<'dae>, solve::PeriodicClockId)>,
    clock_set: &[solve::PeriodicClockId],
) -> Result<(), LowerError> {
    // `clock` (one periodic clock, also the compile context) and
    // `clock_owners` are set together here only, so `clock_owners` is
    // `[clock]` whenever `clock` is set, and a multi-clock set otherwise.
    let clock_owners = match clock {
        Some((_, clock)) => vec![clock],
        None => clock_set.to_vec(),
    };
    let GuardedTargetMetadata {
        variable,
        target_base,
        width,
        pre_mode,
        span,
        event_clock,
        sampled,
    } = target;
    let Some(group) = targets
        .iter_mut()
        .find(|group| group.variable == variable && group.target_base == target_base)
    else {
        targets.push(GuardedTarget {
            variable,
            target_base,
            width,
            span,
            branches: vec![branch],
            pre_mode,
            clock,
            clock_owners,
            mixed_clock_branches: false,
            event_clock,
            sampled,
            dynamic_branch_count: 0,
            fallback_branch: None,
        });
        return Ok(());
    };
    if group.variable != variable {
        return Err(LowerError::contract(
            "one guarded storage target has multiple variable identities",
            span,
        ));
    }
    if group.target_base != target_base || group.width != width {
        return Err(LowerError::contract(
            "one guarded variable has incompatible aggregate target ranges",
            span,
        ));
    }
    if group.clock != clock
        || group.clock_owners != clock_owners
        || group.event_clock != event_clock
        || group.sampled != sampled
    {
        return Err(LowerError::non_computable(
            "one event target has incompatible clock activation owners",
            span,
        ));
    }
    group.branches.push(branch);
    group.pre_mode = merge_pre_mode(group.pre_mode, pre_mode);
    Ok(())
}

#[derive(Clone, Copy)]
struct GuardedTargetMetadata<'dae> {
    variable: dae::VariableId<'dae>,
    target_base: solve::ScalarSlot,
    width: usize,
    pre_mode: solve::DiscreteEventPreMode,
    span: Span,
    event_clock: Option<dae::ClockId<'dae>>,
    sampled: bool,
}

fn same_guarded_control<'dae>(lhs: &GuardedTarget<'dae>, rhs: &GuardedTarget<'dae>) -> bool {
    let lhs = &lhs.branches[..lhs.dynamic_branch_count];
    let rhs = &rhs.branches[..rhs.dynamic_branch_count];
    lhs.len() == rhs.len()
        && lhs
            .iter()
            .zip(rhs)
            .all(|(lhs, rhs)| lhs.0 == rhs.0 && lhs.1 == rhs.1 && lhs.3 == rhs.3)
}

fn same_guarded_group<'dae>(
    clocks: &LoweredClocks<'dae>,
    rows: &DiscreteRows<'dae>,
    lhs: &GuardedTarget<'dae>,
    rhs: &GuardedTarget<'dae>,
) -> bool {
    lhs.clock == rhs.clock
        && lhs.clock_owners == rhs.clock_owners
        && lhs.event_clock == rhs.event_clock
        && lhs.pre_mode == rhs.pre_mode
        && is_ordinary_target(clocks, lhs.variable) == is_ordinary_target(clocks, rhs.variable)
        // A transaction claims one complete guarded producer program.
        && rows.transaction_owners[lhs.variable.index() as usize]
            == rows.transaction_owners[rhs.variable.index() as usize]
        && same_guarded_control(lhs, rhs)
}

/// Reorder `items` so position `k` holds the element formerly at `order[k]`.
fn apply_permutation<T>(items: &mut [T], order: &[usize]) {
    let mut position = (0..items.len()).collect::<Vec<_>>();
    let mut holder = position.clone();
    for (slot, &source) in order.iter().enumerate() {
        let current = position[source];
        items.swap(slot, current);
        let displaced = holder[slot];
        position[displaced] = current;
        holder[current] = displaced;
        position[source] = slot;
        holder[slot] = source;
    }
}

fn plan_guarded_targets<'dae>(
    view: dae::DaeView<'dae>,
    targets: &mut [GuardedTarget<'dae>],
) -> Result<(), LowerError> {
    for target in targets {
        let unconditional = target.clock.and_then(|(owner_clock, _)| {
            target.branches.iter().position(|&(_, guard, ..)| {
                match view
                    .condition(guard)
                    .expect("checked guarded-assignment condition resolves")
                    .operation()
                {
                    dae::ConditionOperation::Always => true,
                    dae::ConditionOperation::Clock(clock) => clock == owner_clock,
                    _ => false,
                }
            })
        });
        // A definition unconditional in its activation (the clock fallback, or
        // a guard equal to its trigger) hides every later definition under the
        // same trigger, which first-wins would never evaluate. DAE
        // construction issues one definition per target and activation
        // (MLS §11.1.2); anything else is refused rather than silently lost.
        let hidden = target.branches.iter().enumerate().any(|(index, earlier)| {
            (Some(index) == unconditional || earlier.1 == earlier.0)
                && target.branches[index + 1..]
                    .iter()
                    .any(|later| later.0 == earlier.0)
        });
        if hidden {
            return Err(LowerError::contract(
                "an event target has a later definition in the same activation that would never be evaluated",
                target.span,
            ));
        }
        target.dynamic_branch_count = unconditional.unwrap_or(target.branches.len());
        target.fallback_branch = unconditional;
    }
    Ok(())
}

fn lower_time_events<'dae>(
    view: dae::DaeView<'dae>,
    layout: &EventCompilationContext<'_, 'dae>,
) -> Result<(Vec<f64>, solve::ScalarProgramBlock), LowerError> {
    let mut scheduled = Vec::new();
    let mut dynamic = ScalarRows::default();
    for (_, event) in view.time_events() {
        match event.operation() {
            dae::TimeEventOperation::Static(instant) => scheduled.push(instant.to_f64()),
            dae::TimeEventOperation::Dynamic(deadline) => dynamic.push(
                layout.scalar_compiler(view, None).program(deadline, 0)?,
                event.provenance().span(),
                dynamic.len(),
            ),
        }
    }
    Ok((scheduled, dynamic.into_scalar_block()?))
}
