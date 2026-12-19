//! Admission proof for state events in generated C (SPEC_0044 ME-EVENT-002).
//!
//! The scalar event profile executes Appendix B event iteration over scalar
//! discrete rows: root relations with relation memory, discrete equations and
//! condition memories that read `pre` values following the current pass, and
//! unscheduled assertions. Everything the component decides comes from Solve
//! IR facts: the searched roots and their indicator table, the relation-memory
//! targets and zero domains, the event iteration schedule, and the pre-binding
//! lanes of each iteration run. Runtime, post-commit, and unclocked guarded
//! assignments run as their row blocks; a guarded assignment under a periodic
//! clock runs on that clock's ticks. The static instants and the periodic
//! clock schedules are the component's time events. The FMI C executor also
//! admits structured equations that copy a checked parameter range.

mod clock_assertions;
mod entry;
mod guarded_settle;
mod parameter_copies;
mod surface;
#[cfg(test)]
mod tests;
pub(super) mod workspace;

use serde::Serialize;

use crate::{
    BinaryOp, DiscreteEventPreMode, DiscreteRowRole, LinearOp, PreParamSource, RootSearchPlan,
    RootSearchRole, RootZeroDomain, ScalarSlot, SolveEventActionKind, SolveModel, SolveProblem,
    UnaryOp,
};

/// The Solve IR facts the generated component reads to execute events.
#[derive(Debug, Serialize)]
pub struct ScalarEventProfile {
    /// Per root output: whether and how it is evaluated in Event Mode.
    roots: Vec<ScalarEventRoot>,
    has_quotient_memory: bool,
    #[serde(flatten)]
    initial_seeds: InitialSeeds,
    /// Literals to restore when a host can write the entire parameter vector.
    seeded_clock_literals: Vec<crate::SeededClockLiteral>,
    /// Destination and source of every pre binding, in binding order.
    pre_bindings: Vec<PreLane>,
    /// Event-entry storage for the C projection of this profile.
    entry: entry::EventEntryStorage,
    /// Bitwise parameter history used to recognize repeats during event iteration.
    surface: surface::SurfaceParameters,
    /// The pre bindings (indices into `pre_bindings`) an event pass advances
    /// and whose settlement ends the iteration.
    iteration_lanes: Vec<usize>,
    /// Parameter-backed pre reads that alias a destination require the
    /// pre-commit snapshot to preserve simultaneous history assignment.
    pre_commit_needs_snapshot: bool,
    /// Per discrete output: its parameter target.
    discrete_targets: Vec<usize>,
    parameter_copies: parameter_copies::ParameterCopies,
    /// Per discrete output: whether it is a condition memory, the rows
    /// initialization seeds with `pre` following the current value.
    condition_memory_rows: Vec<bool>,
    /// Per discrete output: whether its `pre` reads the event-entry value in
    /// every pass (`DiscreteEventPreMode::EventEntry`). Every other row, a
    /// `Fixed` one included, reads the event entry in the first pass and the
    /// previous pass after it, as the pre lanes advance.
    entry_pre_rows: Vec<bool>,
    /// Pulse-memory outputs and their checked producing programs. Only these
    /// programs are evaluated when the event releases its clock pulses.
    pulse_rows: Vec<usize>,
    pulse_programs: Vec<usize>,
    /// Per discrete output: whether a public observation recomputes it from
    /// the observed coordinate (an unread B.1c owner, SPEC_0022 EXPR-012).
    observation_rows: Vec<bool>,
    /// Whether an observation row reads a solver coordinate, so the algebraic
    /// refresh and the rows alternate until they agree.
    observation_reads_y: bool,
    /// Targets of the runtime assignments and of the post-commit
    /// assignments, in output order.
    runtime_targets: Vec<Slot>,
    /// Per guarded-assignment output, in program order: its target.
    guarded_targets: Vec<Slot>,
    /// Per guarded-assignment output: the periodic clocks that own it (empty
    /// when unclocked), which gate it to a tick of any of them and to the
    /// first pass of an event.
    guarded_clocks: Vec<Vec<usize>>,
    guarded_clock_runs: Vec<(usize, Vec<usize>)>,
    /// The guarded results' commit as contiguous runs, in program order: each
    /// copies consecutive staged values to consecutive slots of one column
    /// within one clock run.
    guarded_commit_runs: Vec<GuardedCommitRun>,
    /// The time events the component announces and stops at.
    /// The activation parameter of each clock-owned assertion program.
    action_clock_lanes: Vec<Option<usize>>,
    time_events: super::time_events::TimeEvents,
    /// Source storage runs of discrete-valued external inputs. A
    /// discrete-time input changes only at events (MLS §4.5), so a
    /// change the importer makes between Co-Simulation steps is an event at
    /// the next step's first instant.
    discrete_input_runs: DiscreteInputRuns,
    post_commit_targets: Vec<Slot>,
    /// The parameters actions read at their event-entry value.
    condition_memories: Vec<usize>,
    /// Per root output: the outputs reading a coordinate it reads, itself
    /// included (ME-EVENT-008 mode search).
    root_neighborhoods: Vec<Vec<usize>>,
    /// The event iteration schedule the component walks (ME-EVENT-006).
    schedule: crate::EventIterationSchedule,
    /// Compiler certificate that one ordered clocked pass is the complete
    /// event iteration for this model. False keeps the standard fixed point.
    single_pass: bool,
    /// The compact input snapshot for a clock whose inner settle can reuse a
    /// successful guarded pass at identical coordinates.
    guarded_settle_replay: Option<guarded_settle::GuardedSettleReplay>,
    /// The clocked RHS reads the same coordinate on each inner settle pass.
    /// Keep settling derived equations without reevaluating the guarded RHS.
    repeatable_guarded_rhs: bool,
    /// Error observations owned by an exact checked, scheduled RHS call.
    covered_clock_assertion_programs: Vec<usize>,
}

impl ScalarEventProfile {
    pub(super) fn workspace_request(
        &self,
        problem: &SolveProblem,
        outlined_extent: usize,
    ) -> workspace::EventWorkspaceRequest {
        workspace::EventWorkspaceRequest::new(
            self.discrete_targets.len(),
            self.guarded_targets.len(),
            self.iteration_lanes.len(),
            self.initial_seeds.seed_history_count,
            problem,
            workspace::EventSnapshots {
                commit: self.pre_commit_needs_snapshot,
                surface: self.surface_history_width(problem),
            },
            outlined_extent,
        )
    }

    /// Doubles in one surface history: a window of coordinate and packed
    /// parameter snapshots.
    fn surface_history_width(&self, problem: &SolveProblem) -> usize {
        let snapshot = problem
            .layout
            .y_scalars()
            .max(1)
            .saturating_add(self.surface.count());
        self.schedule
            .relation_surface_window()
            .saturating_mul(snapshot)
    }

    /// The exact rows recomputed by this profile's public getter.
    pub(super) fn public_observation_rows(&self) -> &[bool] {
        &self.observation_rows
    }
}

#[derive(Debug, Serialize)]
struct ScalarEventRoot {
    /// `search`, `announced_time`, or `static`.
    role: &'static str,
    /// The relation-memory parameter this root writes, if any.
    memory: Option<usize>,
    /// `positive`, `non_positive`, or `previous`.
    zero: &'static str,
    /// Whether the relation memory is refreshed from the algebraic
    /// coordinate after the event commit.
    algebraic_dependent: bool,
}

#[derive(Debug, Serialize)]
struct Slot {
    /// `y` or `p`.
    column: &'static str,
    index: usize,
}

/// `count` guarded results from staged value `staged` onward, committed to
/// consecutive slots of `column` from `index` onward, gated by clock run
/// `clock_run` of [`ScalarEventProfile::guarded_clock_runs`].
#[derive(Debug, PartialEq, Serialize)]
struct GuardedCommitRun {
    clock_run: usize,
    staged: usize,
    column: &'static str,
    index: usize,
    count: usize,
}

/// Merge program-ordered guarded targets into commit runs. A run never
/// crosses a clock run, so each keeps one gate; writes stay in program order
/// and a run's slots are distinct, so a run's compare and copy observe what
/// the element-wise commit would.
fn guarded_commit_runs(
    targets: &[Slot],
    clock_runs: &[(usize, Vec<usize>)],
) -> Vec<GuardedCommitRun> {
    let mut runs: Vec<GuardedCommitRun> = Vec::new();
    for (clock_run, (begin, _)) in clock_runs.iter().enumerate() {
        let end = clock_runs
            .get(clock_run + 1)
            .map_or(targets.len(), |next| next.0);
        for (staged, slot) in targets.iter().enumerate().take(end).skip(*begin) {
            match runs.last_mut() {
                Some(run)
                    if run.clock_run == clock_run
                        && run.column == slot.column
                        && run.index + run.count == slot.index =>
                {
                    run.count += 1;
                }
                _ => runs.push(GuardedCommitRun {
                    clock_run,
                    staged,
                    column: slot.column,
                    index: slot.index,
                    count: 1,
                }),
            }
        }
    }
    runs
}

fn slots(targets: &[ScalarSlot]) -> Result<Vec<Slot>, &'static str> {
    targets
        .iter()
        .map(|slot| match slot {
            ScalarSlot::Y { index, .. } => Ok(Slot {
                column: "y",
                index: *index,
            }),
            ScalarSlot::P { index, .. } => Ok(Slot {
                column: "p",
                index: *index,
            }),
            _ => Err("an assignment writes neither a solver coordinate nor a parameter"),
        })
        .collect()
}

#[derive(Debug, Serialize)]
struct PreLane {
    dest: usize,
    /// `y` or `p`.
    column: &'static str,
    source: usize,
}

#[derive(Debug, Serialize)]
struct InitialSeeds {
    /// Initial equations in the dependency order issued by Solve.
    seed_rows: Vec<SeedRow>,
    /// Scalar and structured declaration-start values saved before publication.
    seed_history_count: usize,
}

#[derive(Debug, Serialize)]
struct SeedRow {
    #[serde(flatten)]
    row: crate::InitialSeedRow,
    history_index: usize,
}

fn initial_seeds(
    problem: &SolveProblem,
    copies: &parameter_copies::ParameterCopies,
) -> Result<InitialSeeds, &'static str> {
    let rows = problem.initial_seed_rows_after_copies(copies.target_slots());
    if rows.iter().any(|seed| {
        let targets = match seed.source {
            crate::InitialSeedSource::InitializationUpdate => {
                problem.initialization.update_targets()
            }
            crate::InitialSeedSource::DiscreteEquation => &problem.discrete.update_targets,
        };
        !matches!(targets.get(seed.row),
            Some(ScalarSlot::P { index, .. }) if *index == seed.target)
    }) {
        return Err("an initial seed row must target a parameter slot");
    }
    let first = copies.initial_history_count();
    let end = first
        .checked_add(rows.len())
        .ok_or("initial event seed history exceeds the scalar layout")?;
    Ok(InitialSeeds {
        seed_rows: rows
            .into_iter()
            .zip(first..end)
            .map(|(row, history_index)| SeedRow { row, history_index })
            .collect(),
        seed_history_count: end.max(1),
    })
}

pub(super) fn validate(model: &SolveModel) -> Result<ScalarEventProfile, &'static str> {
    if model
        .problem
        .discrete
        .pre_modes
        .iter()
        .any(|mode| *mode != DiscreteEventPreMode::FollowCurrent)
    {
        return Err("the C profile executes only discrete rows whose pre follows the current pass");
    }
    // The FMI event initializer executes the issued seed rows before any tick.
    let parameter_copies = parameter_copies::ParameterCopies::derive(&model.problem)?;
    scalar_event_profile_inner(&model.problem, true, parameter_copies)
}

/// Admit the scalar event profile of a lowered problem, or say why it needs
/// more.
pub fn scalar_event_profile(problem: &SolveProblem) -> Result<ScalarEventProfile, &'static str> {
    scalar_event_profile_inner(problem, false, parameter_copies::ParameterCopies::default())
}

/// The executor publishes the issued initial seeds before the first event and
/// preserves the certified clock literals across external writes.
pub fn scalar_event_profile_with_initial_seeds(
    problem: &SolveProblem,
) -> Result<ScalarEventProfile, &'static str> {
    scalar_event_profile_inner(problem, true, parameter_copies::ParameterCopies::default())
}

fn scalar_event_profile_inner(
    problem: &SolveProblem,
    seeds_before_initial_event: bool,
    parameter_copies: parameter_copies::ParameterCopies,
) -> Result<ScalarEventProfile, &'static str> {
    refuse_unsupported_owners(problem, &parameter_copies)?;
    let seeded_clock_literals = admitted_clock_literals(problem, seeds_before_initial_event)?;
    let events = &problem.events;
    let discrete = &problem.discrete;
    let search = RootSearchPlan::derive(problem);
    let count = events.root_conditions.output_count();
    if search.len() != count
        || events.root_zero_domains.len() != count
        || events.root_relation_memory_targets.len() != count
        || events.root_relation_refresh_roles.len() != count
    {
        return Err("the root tables disagree on the root count");
    }
    let roots = (0..count)
        .map(|index| scalar_event_root(problem, &search, index))
        .collect::<Result<Vec<_>, _>>()?;
    let discrete_targets = discrete
        .update_targets
        .iter()
        .map(|slot| match slot {
            ScalarSlot::P { index, .. } => Ok(*index),
            _ => Err("a discrete row writes outside the parameters"),
        })
        .collect::<Result<Vec<_>, _>>()?;
    validate_scalar_discrete_rows(discrete, problem.initialization.update_targets())?;
    let layout = &problem.solve_layout;
    let pre_bindings = pre_lanes(layout);
    let pre_destinations: std::collections::HashSet<_> =
        pre_bindings.iter().map(|lane| lane.dest).collect();
    let pre_commit_needs_snapshot = pre_bindings
        .iter()
        .any(|lane| lane.column == "p" && pre_destinations.contains(&lane.source));
    let iteration_lanes = iteration_lanes(discrete, layout, pre_bindings.len())?;
    let guarded_targets = guarded_targets(discrete)?;
    let initial_seeds = initial_seeds(problem, &parameter_copies)?;
    let (pulse_rows, pulse_programs) = pulse_producers(discrete)?;
    let guarded_clocks = guarded_clocks(discrete, problem.clocks.periodic_event_schedules.len())?;
    let repeatable_guarded_rhs = repeatable_guarded_rhs(problem);
    let guarded_clock_runs: Vec<_> = guarded_clocks
        .iter()
        .enumerate()
        .filter(|&(i, clocks)| i == 0 || &guarded_clocks[i - 1] != clocks)
        .map(|(i, clocks)| (i, clocks.clone()))
        .collect();
    Ok(ScalarEventProfile {
        has_quotient_memory: discrete
            .row_roles
            .iter()
            .any(|role| matches!(role, DiscreteRowRole::QuotientMemory { .. })),
        initial_seeds,
        seeded_clock_literals,
        surface: surface::SurfaceParameters::new(problem, &roots)?,
        roots,
        entry: entry::EventEntryStorage::new(
            &pre_bindings,
            &events.condition_memory_parameter_indices,
            !events.scheduled_time_events.is_empty(),
        ),
        pre_bindings,
        pre_commit_needs_snapshot,
        iteration_lanes,
        entry_pre_rows: (0..discrete.row_roles.len())
            .map(|row| discrete.pre_modes.get(row) == Some(&DiscreteEventPreMode::EventEntry))
            .collect(),
        condition_memory_rows: discrete
            .row_roles
            .iter()
            .map(|role| role.is_condition_memory())
            .collect(),
        pulse_rows,
        pulse_programs,
        discrete_targets,
        parameter_copies,
        observation_rows: discrete.observation_refresh.clone(),
        observation_reads_y: discrete.observation_refresh_reads_y,
        runtime_targets: slots(&discrete.runtime_assignment_targets)?,
        guarded_commit_runs: guarded_commit_runs(&guarded_targets, &guarded_clock_runs),
        guarded_targets,
        guarded_clock_runs,
        guarded_clocks,
        action_clock_lanes: action_clock_lanes(problem)?,
        time_events: super::time_events::derive(problem)?,
        discrete_input_runs: discrete_inputs(problem)?,
        post_commit_targets: slots(&discrete.post_commit_assignment_targets)?,
        condition_memories: events.condition_memory_parameter_indices.clone(),
        schedule: discrete.event_iteration_plan.schedule.clone(),
        single_pass: problem.single_pass_clock_partition(),
        guarded_settle_replay: if repeatable_guarded_rhs {
            None
        } else {
            guarded_settle::GuardedSettleReplay::derive(problem)
        },
        repeatable_guarded_rhs,
        covered_clock_assertion_programs: clock_assertions::covered_programs(problem),
        root_neighborhoods: crate::root_neighborhoods(&events.root_conditions)
            .map_err(|_| "a root condition's coordinate reads cannot be derived")?,
    })
}

fn pre_lanes(layout: &crate::SolveLayout) -> Vec<PreLane> {
    layout
        .pre_param_bindings
        .iter()
        .map(|binding| {
            let (column, source) = match binding.source {
                PreParamSource::Y { index } => ("y", index),
                PreParamSource::P { index } => ("p", index),
            };
            PreLane {
                dest: binding.dest_p_index,
                column,
                source,
            }
        })
        .collect()
}

/// Within the settle loop, time, clock activation and `pre` are held fixed.
/// A single checked partition has no unclocked assignment or relation owner.
/// Its scalar guards can share their first result across repeated passes when
/// they cannot read a parameter that any guarded owner writes or the solver
/// coordinates that algebraic projection refreshes.
fn repeatable_guarded_rhs(problem: &SolveProblem) -> bool {
    let guards = &problem.discrete.guarded_assignments;
    if guards.is_empty() || !problem.single_pass_clock_partition() {
        return false;
    }
    let Some(writes) = guarded_settle::disjoint_guarded_parameter_writes(guards) else {
        return false;
    };
    if problem
        .clocks
        .activation_parameter_indices
        .iter()
        .any(|lane| writes.iter().any(|range| range.contains(lane)))
    {
        return false;
    }

    let Some(reads) = guarded_settle::GuardedReads::derive(guards) else {
        return false;
    };
    reads.y.is_empty()
        && reads.p.iter().all(|read| {
            !writes
                .iter()
                .any(|write| read.start < write.end && write.start < read.end)
        })
}

/// A literal Boolean condition in its own register frame. Other operators,
/// inputs, or captures leave the branch decision to the runtime.
fn constant_boolean(operations: &[LinearOp]) -> Option<bool> {
    let (LinearOp::StoreOutput { src }, calculation) = operations.split_last()? else {
        return None;
    };
    let [inactive, active] = guard_truth_table(calculation, *src, None)?;
    (inactive == active).then_some(inactive)
}

/// Construct the complete Boolean function of one clock lane. Each register
/// holds the guard's truth values for an inactive and an active clock.
fn guard_truth_table(
    calculation: &[LinearOp],
    output: crate::Reg,
    clock_lane: Option<usize>,
) -> Option<[bool; 2]> {
    let mut registers: Vec<[bool; 2]> = Vec::with_capacity(calculation.len());
    for op in calculation {
        let (dst, value) = match *op {
            LinearOp::Const { dst, value } => (dst, [value != 0.0; 2]),
            LinearOp::LoadP { dst, index } if Some(index) == clock_lane => (dst, [false, true]),
            LinearOp::Unary {
                dst,
                op: UnaryOp::Not,
                arg,
            } => (dst, registers.get(arg as usize)?.map(|value| !value)),
            LinearOp::Binary {
                dst,
                op: op @ (BinaryOp::And | BinaryOp::Or),
                lhs,
                rhs,
            } => {
                let lhs = registers.get(lhs as usize)?;
                let rhs = registers.get(rhs as usize)?;
                let table = std::array::from_fn(|i| match op {
                    BinaryOp::And => lhs[i] && rhs[i],
                    _ => lhs[i] || rhs[i],
                });
                (dst, table)
            }
            _ => return None,
        };
        if dst as usize != registers.len() {
            return None;
        }
        registers.push(value);
    }
    registers.get(output as usize).copied()
}

fn validate_scalar_discrete_rows(
    discrete: &crate::DiscreteSolveSystem,
    initialized: &[ScalarSlot],
) -> Result<(), &'static str> {
    if discrete.row_roles.iter().enumerate().any(|(index, role)| {
        if matches!(role, DiscreteRowRole::QuotientMemory { .. })
            && initialized.contains(&discrete.update_targets[index])
        {
            return false;
        }
        !matches!(
            role,
            DiscreteRowRole::Equation
                | DiscreteRowRole::ConditionMemory
                | DiscreteRowRole::PulseConditionMemory
        )
    }) {
        return Err("the C profile executes only discrete equations and condition memories");
    }
    Ok(())
}

/// The pre-binding lanes the event iteration compares pass to pass. A run
/// whose `pre` binding holds MLS §16 `previous()` history advances it on its
/// clock tick when the event commits and takes no part in the pass-to-pass
/// fixed point. A run that a `when sample(...)` gates has a clock owner for
/// scheduling only: its history is ordinary `pre()` (MLS §3.7.5) and iterates.
fn iteration_lanes(
    discrete: &crate::DiscreteSolveSystem,
    layout: &crate::SolveLayout,
    pre_binding_count: usize,
) -> Result<Vec<usize>, &'static str> {
    let mut iteration_lanes = Vec::new();
    for run in &discrete.event_iteration_plan.runs {
        if !discrete.event_iteration_run_clocks(run)?.is_empty()
            && layout
                .pre_param_bindings
                .get(run.pre_binding_start)
                .ok_or("an event iteration run names a pre binding outside the layout")?
                .clock_schedule
                .is_some()
        {
            continue;
        }
        let storage = layout
            .variable_storage_runs
            .get(run.variable)
            .ok_or("an event iteration run names no storage")?;
        let lanes = run.pre_binding_start..run.pre_binding_start + storage.scalar_count;
        if lanes.end > pre_binding_count {
            return Err("an event iteration run names a pre binding outside the layout");
        }
        iteration_lanes.extend(lanes);
    }
    Ok(iteration_lanes)
}

fn pulse_producers(
    discrete: &crate::DiscreteSolveSystem,
) -> Result<(Vec<usize>, Vec<usize>), &'static str> {
    let pulse_rows = discrete
        .row_roles
        .iter()
        .enumerate()
        .filter_map(|(row, role)| (*role == DiscreteRowRole::PulseConditionMemory).then_some(row))
        .collect::<Vec<_>>();
    let pulse_programs = pulse_rows
        .iter()
        .map(|row| {
            discrete
                .rhs
                .program_index_for_output(*row)
                .ok_or("a pulse condition memory has no checked producing program")
        })
        .collect::<Result<std::collections::BTreeSet<_>, _>>()?
        .into_iter()
        .collect();
    Ok((pulse_rows, pulse_programs))
}

fn action_clock_lanes(problem: &crate::SolveProblem) -> Result<Vec<Option<usize>>, &'static str> {
    let events = &problem.events;
    let mut owners = vec![None; events.action_conditions.programs().len()];
    for binding in events.action_conditions.output_bindings() {
        let action = events
            .actions
            .get(binding.logical_index)
            .ok_or("missing event action")?;
        let lane = action
            .clock_owner
            .map(|clock| {
                problem
                    .clocks
                    .activation_parameter_indices
                    .get(clock.index())
                    .copied()
                    .ok_or("event action has no clock activation lane")
            })
            .transpose()?;
        let program = &mut owners[binding.program];
        if program.is_some_and(|previous| previous != lane) {
            return Err("an assertion program spans different clock domains");
        }
        *program = Some(lane);
    }
    Ok(owners.into_iter().map(Option::flatten).collect())
}

fn admitted_clock_literals(
    problem: &SolveProblem,
    seeds_before_initial_event: bool,
) -> Result<Vec<crate::SeededClockLiteral>, &'static str> {
    if problem.discrete.clock_partition_intermediates.is_empty() {
        return Ok(Vec::new());
    }
    let refusal = "the scalar event profile requires a seeded literal for each clock intermediate";
    if !seeds_before_initial_event {
        return Err(refusal);
    }
    problem
        .seeded_clock_literals()
        .map_err(|_| "the clock partition order is not checked")?
        .ok_or(refusal)
}

fn refuse_unsupported_owners(
    problem: &SolveProblem,
    parameter_copies: &parameter_copies::ParameterCopies,
) -> Result<(), &'static str> {
    let events = &problem.events;
    let discrete = &problem.discrete;
    if crate::solve_has_runtime_events(problem) {
        return Err("the C profile cannot execute delays or terminal events");
    }
    if discrete.clock_owners.iter().any(Option::is_some) {
        return Err("the C profile executes clocks only through guarded assignments");
    }
    if !events.scheduled_root_conditions.is_empty()
        || !events.dynamic_time_event_rhs.is_empty()
        || !events.dynamic_time_event_names.is_empty()
    {
        return Err("the C profile cannot execute dynamic or scheduled-root time events");
    }
    if events.actions.iter().any(|action| {
        !matches!(
            action.kind,
            SolveEventActionKind::Assert | SolveEventActionKind::Warning
        )
    }) {
        return Err("the C profile executes only assertion and warning event actions");
    }
    if discrete
        .guarded_assignments
        .iter()
        .any(crate::GuardedAssignmentProgram::observation_refresh)
    {
        return Err("the C profile cannot observe a guarded assignment through a refresh");
    }
    let structured_without_view = (!discrete.structured_rhs.is_empty()
        || !discrete.structured_updates.is_empty())
        && parameter_copies.is_empty();
    if structured_without_view || !discrete.event_transactions.is_empty() {
        return Err("the C profile cannot execute structured or transactional discrete updates");
    }
    if problem
        .solve_layout
        .pre_param_bindings
        .iter()
        .any(|binding| binding.clock_schedule.is_some())
    {
        return Err("the C profile cannot execute clocked previous() history");
    }
    Ok(())
}

fn scalar_event_root(
    problem: &crate::SolveProblem,
    search: &RootSearchPlan,
    index: usize,
) -> Result<ScalarEventRoot, &'static str> {
    let events = &problem.events;
    let role = match search.roles()[index] {
        RootSearchRole::Search => "search",
        RootSearchRole::AnnouncedTime { .. } => "announced_time",
        RootSearchRole::Static => "static",
    };
    let memory = match events.root_relation_memory_targets[index] {
        None => None,
        Some(ScalarSlot::P { index, .. }) => Some(index),
        Some(_) => return Err("a relation memory lives outside the parameters"),
    };
    let zero = match events.root_zero_domains[index] {
        RootZeroDomain::Positive => "positive",
        RootZeroDomain::NonPositive => "non_positive",
        RootZeroDomain::Previous => "previous",
    };
    Ok(ScalarEventRoot {
        role,
        memory,
        zero,
        algebraic_dependent: events.root_relation_refresh_roles[index]
            == crate::RootRelationRefreshRole::AlgebraicDependent,
    })
}

/// The guarded assignments' targets, expanded from their compact ranges in
/// program and range order.
fn guarded_targets(discrete: &crate::DiscreteSolveSystem) -> Result<Vec<Slot>, &'static str> {
    let mut targets = Vec::new();
    for program in &discrete.guarded_assignments {
        for range in program.target_ranges() {
            let (column, base) = match range.base() {
                ScalarSlot::Y { index, .. } => ("y", index),
                ScalarSlot::P { index, .. } => ("p", index),
                _ => {
                    return Err(
                        "a guarded assignment writes neither a solver coordinate nor a parameter",
                    );
                }
            };
            targets.extend((0..range.count()).map(|offset| Slot {
                column,
                index: base + offset,
            }));
        }
    }
    Ok(targets)
}

/// The periodic clocks of every guarded-assignment output, in the order of
/// [`guarded_targets`].
fn guarded_clocks(
    discrete: &crate::DiscreteSolveSystem,
    clock_count: usize,
) -> Result<Vec<Vec<usize>>, &'static str> {
    let mut clocks = Vec::new();
    for program in &discrete.guarded_assignments {
        let clock = program
            .clock_owners()
            .iter()
            .map(|clock| clock.index())
            .collect::<Vec<_>>();
        if clock.iter().any(|&clock| clock >= clock_count) {
            return Err("a guarded assignment names a clock outside the clock partition");
        }
        let outputs: usize = program
            .target_ranges()
            .iter()
            .map(|range| range.count())
            .sum();
        clocks.extend(std::iter::repeat_n(clock, outputs));
    }
    Ok(clocks)
}

/// A checked projection of the same problem's discrete input storage runs.
#[derive(Debug, Serialize)]
struct DiscreteInputRuns {
    runs: Vec<DiscreteInputRun>,
    scalar_count: usize,
}

#[derive(Debug, Serialize)]
struct DiscreteInputRun {
    p_base: usize,
    count: usize,
    seen_offset: usize,
}

/// Preserve storage order and repeated mappings; each owns its seen lanes.
fn discrete_inputs(problem: &crate::SolveProblem) -> Result<DiscreteInputRuns, &'static str> {
    let mut inputs = DiscreteInputRuns {
        runs: Vec::new(),
        scalar_count: 0,
    };
    for run in &problem.solve_layout.variable_storage_runs {
        let discrete = matches!(
            run.value_kind,
            crate::SolveVariableValueKind::Integer
                | crate::SolveVariableValueKind::Boolean
                | crate::SolveVariableValueKind::Enumeration
        );
        if run.role != crate::SolveVariableStorageRole::ExternalInput || !discrete {
            continue;
        }
        let ScalarSlot::P { index, .. } = run.base else {
            return Err("a discrete input lives outside the parameters");
        };
        let end = index
            .checked_add(run.scalar_count)
            .ok_or("a discrete input parameter range overflowed")?;
        if end > problem.layout.p_scalars() {
            return Err("a discrete input parameter range exceeds its storage");
        }
        let seen_end = inputs
            .scalar_count
            .checked_add(run.scalar_count)
            .ok_or("the discrete input history size overflowed")?;
        inputs.runs.push(DiscreteInputRun {
            p_base: index,
            count: run.scalar_count,
            seen_offset: inputs.scalar_count,
        });
        inputs.scalar_count = seen_end;
    }
    Ok(inputs)
}
