//! Checked C execution view of the Model-Exchange algebraic refresh.
//!
//! Generated FMI 2/3 components settle their algebraic coordinates with the
//! same refresh plans and the same block projection algorithms as the linked
//! ME kernel (`rumoca-solver` `runtime::projection`). This module reads each
//! construction-issued refresh plan once, through
//! [`solve::ContinuousRefreshOwners::staged_refresh_steps`], and exposes every
//! step with the executable programs the shared C kernel
//! (`templates/fmi3/me_projection.jinja`) consumes, together with the one
//! numerical policy (`rumoca_eval_solve::projection_policy`) both executors
//! read. It derives execution views only; it never records canonical IR.

mod admission;
mod assign;
mod block;
mod chart;
mod initial;
#[cfg(test)]
mod lane_render_tests;
mod manifold;
mod source;
mod stored;
mod table;
#[cfg(test)]
mod tests;

use std::collections::BTreeMap;

use minijinja::Value;
use rumoca_eval_solve::{
    PreparedScalarProgramBlock, projection_policy as policy, to_scalar_program_projection,
};
use rumoca_ir_solve as solve;

use super::scalar_program_plan::{RegisterNumbering, ScalarProgramPlan};
use crate::errors::CodegenError;
#[cfg(test)]
pub(super) use admission::BlockAdmission;
pub(super) use admission::{
    CompleteEntry, InitAdmission, PlanAdmission, RefreshAdmission, StepAdmission,
};
use assign::AssignmentCatalog;
use block::{BlockRecord, BlockSources, block_record};
pub(super) use manifold::StateManifoldBlocks;
pub(crate) use source::{AdmittedSolveModel, RefreshSource};
use table::ProgramTable;

/// The largest projection program, in operations, that the C kernel leaves
/// to the compiler's inlining choice; a larger dispatched, assignment or
/// causal program stays out of line (`RMC_NOINLINE`).
pub(super) const INLINE_PROGRAM_MAX_OPS: usize = 32;

/// The largest run of whole programs, in operations, that a device build
/// keeps in one out-of-line function where the host kernel runs them in one
/// function (parameter bindings, delay rows, complete residuals); a single
/// larger program forms a run of its own.
pub(super) const DEVICE_CHUNK_MAX_OPS: usize = 1024;

fn refusal(label: &str, refusal: solve::StagedRefreshRefusal) -> String {
    let reason = match refusal {
        solve::StagedRefreshRefusal::NonExactStage => {
            "selects rows that no exact-assignment schedule replays"
        }
        solve::StagedRefreshRefusal::IncompleteCoverage => "leaves a coordinate unsettled",
    };
    format!("the {label} refresh {reason}")
}

/// The plans a generated component executes: the derivative refresh ahead of
/// every derivative evaluation and the complete algebraic refresh ahead of
/// every observation, exactly as the linked component uses them.
fn component_plans(
    owners: &solve::ContinuousRefreshOwners,
) -> [(&'static str, &solve::RefreshPlan); 2] {
    [
        ("derivative", owners.derivative()),
        ("algebraic", owners.algebraic()),
    ]
}

/// Whether every algebraic coordinate is settled by the algebraic refresh.
fn algebraic_refresh_covers(
    problem: &solve::SolveProblem,
    plan: &solve::RefreshPlan,
    steps: &[solve::StagedRefreshStep<'_>],
) -> bool {
    let owners = &problem.continuous.refresh_owners;
    let mut settled = std::collections::BTreeSet::new();
    for step in steps {
        match step {
            solve::StagedRefreshStep::ProjectComplete => settled.extend(
                plan.simultaneous_plan
                    .blocks
                    .scalar_blocks()
                    .iter()
                    .flat_map(|block| block.y_indices.iter().copied()),
            ),
            solve::StagedRefreshStep::Assignments(schedule) => {
                let Some(programs) = schedule
                    .program_ids()
                    .iter()
                    .map(|id| owners.exact_assignment_program(*id))
                    .collect::<Option<Vec<_>>>()
                else {
                    return false;
                };
                settled.extend(
                    programs
                        .iter()
                        .flat_map(|program| program.target_indices().iter().copied()),
                );
            }
            solve::StagedRefreshStep::Project { block_index, .. } => {
                let Some(block) = problem
                    .continuous
                    .algebraic_projection_plan
                    .blocks
                    .scalar_blocks()
                    .get(*block_index)
                else {
                    return false;
                };
                settled.extend(block.y_indices.iter().copied());
            }
        }
    }
    let state_count = problem.solve_layout.state_scalar_count();
    let algebraic_count = problem.solve_layout.algebraic_scalar_count();
    (state_count..state_count + algebraic_count).all(|index| settled.contains(&index))
}

/// The runtime projection shapes the shared refresh does not execute: a block
/// with alternate reduced charts (the first-integral mirrors the linked kernel
/// selects per block) and, unless the target projects onto it itself, a
/// retained state-manifold projection (the linked kernel projects accepted
/// states onto lower-order constraints). A model carrying either is refused
/// rather than integrated on one chart or without the manifold correction. A
/// target that runs `manifold_kernel` after each accepted step
/// (`state_manifold`) carries that correction; the C FMI components never do,
/// since FMI 3 Model Exchange has no call that moves the continuous states at
/// an accepted point. A reduced chart set with executable alternates is
/// executed: the generated kernel switches among its charts exactly as the
/// linked kernel does (SPEC_0040 STRUCT-T07 constraint-fold chart rows).
fn unsupported_runtime_shape(
    problem: &solve::SolveProblem,
    state_manifold: bool,
) -> Option<&'static str> {
    let continuous = &problem.continuous;
    if continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
        .iter()
        .any(|block| !block.alternate_charts.is_empty())
    {
        return Some("a projection block carries alternate reduced charts");
    }
    if !state_manifold && !continuous.manifold_projection_plan.is_empty() {
        return Some("the model retains a state-manifold projection");
    }
    None
}

/// Whether every dispatch of one chart's refresh plans is executable.
fn refresh_plans_admissible(problem: &solve::SolveProblem) -> bool {
    let owners = &problem.continuous.refresh_owners;
    component_plans(owners).into_iter().all(|(label, plan)| {
        plan.possible_stage_schedules().iter().all(|&schedule| {
            owners
                .staged_refresh_steps(plan, schedule)
                .is_ok_and(|steps| {
                    label != "algebraic" || algebraic_refresh_covers(problem, plan, &steps)
                })
        })
    })
}

/// Solve-only admissibility of the staged ME refresh for a target that
/// executes algebraic projection stages: the primary's plans and those of
/// every executable alternate chart.
#[must_use]
pub fn me_refresh_admissible(problem: &solve::SolveProblem) -> bool {
    refresh_admissible(problem, false)
}

/// [`me_refresh_admissible`] for a target that also projects its accepted
/// states onto the retained state manifold with `manifold_kernel`, as the
/// linked kernel does: a retained manifold no longer refuses the refresh.
#[must_use]
pub fn me_refresh_admissible_with_state_manifold(problem: &solve::SolveProblem) -> bool {
    refresh_admissible(problem, true)
}

fn refresh_admissible(problem: &solve::SolveProblem, state_manifold: bool) -> bool {
    if problem.validate().is_err() {
        return false;
    }
    if unsupported_runtime_shape(problem, state_manifold).is_some() {
        return false;
    }
    refresh_plans_admissible(problem)
        && problem
            .continuous
            .reduced_chart_set
            .charts
            .iter()
            .filter_map(|chart| chart.plan.as_ref())
            .all(|plan| refresh_plans_admissible(&chart::alternate_problem(problem, plan)))
}

/// Solve-only admissibility of the staged refresh for a target that runs
/// each lane on its own without a projection kernel
/// (`solve_blocks.lanes.refresh`): every dispatch of the derivative and
/// algebraic plans is made of exact-assignment stages only, and the algebraic
/// plan settles every algebraic coordinate.
#[must_use]
pub fn lane_refresh_admissible(problem: &solve::SolveProblem) -> bool {
    if problem.validate().is_err() {
        return false;
    }
    let owners = &problem.continuous.refresh_owners;
    component_plans(owners).into_iter().all(|(label, plan)| {
        plan.possible_stage_schedules().iter().all(|&schedule| {
            owners
                .staged_refresh_steps(plan, schedule)
                .is_ok_and(|steps| {
                    steps
                        .iter()
                        .all(|step| matches!(step, solve::StagedRefreshStep::Assignments(_)))
                        && (label != "algebraic" || algebraic_refresh_covers(problem, plan, &steps))
                })
        })
    })
}

/// Canonical blocks of one chart referenced by any step or complete-plan
/// fallback, each described once over the shared program table.
struct BlockCatalog<'a> {
    sources: BlockSources<'a>,
    table: &'a mut ProgramTable,
    ids: BTreeMap<usize, usize>,
    records: &'a mut Vec<BlockRecord>,
}

impl BlockCatalog<'_> {
    fn intern(&mut self, canonical: usize) -> Result<usize, CodegenError> {
        if let Some(&id) = self.ids.get(&canonical) {
            return Ok(id);
        }
        let record = block_record(&self.sources, self.table, canonical)?;
        let id = self.records.len();
        self.records.push(record);
        self.ids.insert(canonical, id);
        Ok(id)
    }

    /// The pool range of coordinates a failed seed restores before its
    /// stage projects its own block.
    fn rescue_targets(
        &mut self,
        plan: &solve::RefreshPlan,
        seed_rows: &solve::RefreshRowSelection,
        block_index: usize,
        rollback: &solve::RefreshRollback,
    ) -> Result<(usize, usize), CodegenError> {
        let block = self
            .sources
            .problem
            .continuous
            .algebraic_projection_plan
            .blocks
            .scalar_blocks()
            .get(block_index)
            .ok_or_else(|| {
                block::refuse(block_index, "is outside the canonical projection plan")
            })?;
        let targets = solve::projection_seed_rescue_targets(plan.selected_rows(seed_rows), block);
        let count = targets.len();
        let mut entries = Vec::with_capacity(2 * count);
        for coordinate in targets {
            let snapshot = rollback.snapshot_index(coordinate).ok_or_else(|| {
                block::refuse(
                    block_index,
                    "has a seed rescue outside its rollback snapshot",
                )
            })?;
            entries.extend([coordinate, snapshot]);
        }
        Ok((self.table.push(entries), count))
    }

    /// The complete simultaneous plan a failed seed or exact-assignment stage
    /// falls back to, as pool pairs of (block id, invalidates-earlier flag).
    fn complete_plan(
        &mut self,
        plan: &solve::RefreshPlan,
    ) -> Result<(usize, Vec<CompleteEntry>), CodegenError> {
        let structural = &self.sources.artifacts.continuous.structural;
        let mut entries = Vec::with_capacity(plan.simultaneous_block_indices.len());
        for &canonical in &plan.simultaneous_block_indices {
            entries.push(CompleteEntry {
                block: self.intern(canonical)?,
                invalidates_earlier: structural
                    .algebraic_invalidates_earlier(canonical)
                    .unwrap_or(true),
            });
        }
        let pooled = entries
            .iter()
            .flat_map(|entry| [entry.block, usize::from(entry.invalidates_earlier)]);
        Ok((self.table.push(pooled.collect::<Vec<_>>()), entries))
    }
}

/// Step kinds of the C step table.
const STEP_ASSIGN: usize = 0;
const STEP_COMPLETE: usize = 1;
const STEP_PROJECT: usize = 2;

/// The executable steps of one plan as rows of the C step table (kind,
/// assignment range, block, seed range, rescue range) plus, for a staged plan,
/// the complete simultaneous projection the linked kernel falls back to when a
/// seed or an exact-assignment stage yields a non-finite coordinate.
fn plan_value(
    plan: &solve::RefreshPlan,
    steps: &[solve::StagedRefreshStep<'_>],
    catalog: &mut BlockCatalog<'_>,
    assignments: &mut AssignmentCatalog,
) -> Result<(Value, PlanAdmission), CodegenError> {
    let rollback = catalog
        .sources
        .problem
        .refresh_rollback(plan, &catalog.sources.artifacts.continuous.structural)
        .ok_or_else(|| {
            let chart = catalog.sources.chart;
            CodegenError::dae_preparation_failed(
                format!("unsupported-feature:algebraic_projection: cannot establish the refresh write footprint for chart {chart}"),
                None,
            )
        })?;
    let mut rows = Vec::with_capacity(steps.len());
    let mut admitted = PlanAdmission::default();
    let mut fallback = false;
    for step in steps {
        rows.push(match step {
            solve::StagedRefreshStep::ProjectComplete => {
                admitted.steps.push(StepAdmission::ProjectComplete);
                [STEP_COMPLETE, 0, 0, 0, 0, 0, 0, 0]
            }
            solve::StagedRefreshStep::Assignments(schedule) => {
                admitted.steps.push(StepAdmission::Assignments);
                fallback = true;
                let (first, count) = assignments
                    .schedule((catalog.sources.chart, catalog.sources.problem), schedule)?;
                [STEP_ASSIGN, first, count, 0, 0, 0, 0, 0]
            }
            solve::StagedRefreshStep::Project {
                block_index,
                seeds,
                seed_rows,
            } => {
                let block = catalog.intern(*block_index)?;
                let (rescue, nrescue) =
                    catalog.rescue_targets(plan, seed_rows, *block_index, &rollback)?;
                let (seed_first, seed_count) = match seeds {
                    Some(schedule) => {
                        fallback = true;
                        assignments
                            .schedule((catalog.sources.chart, catalog.sources.problem), schedule)?
                    }
                    None => (0, 0),
                };
                admitted.steps.push(StepAdmission::Project {
                    block,
                    seeded: seed_count > 0,
                });
                [
                    STEP_PROJECT,
                    0,
                    0,
                    block,
                    seed_first,
                    seed_count,
                    rescue,
                    nrescue,
                ]
            }
        });
    }
    let staged = !steps.is_empty() && !plan.causal_solution_certified;
    let complete = if staged {
        let (offset, entries) = catalog.complete_plan(plan)?;
        let count = entries.len();
        admitted.complete = Some(entries);
        Some((offset, count))
    } else {
        None
    };
    let value = minijinja::context! {
        steps => rows,
        backup_runs => rollback.runs(),
        backup_size => rollback.scalar_count(),
        complete => complete,
        fallback => fallback && complete.is_some(),
    };
    Ok((value, admitted))
}

fn float_literal(value: f64) -> String {
    format!("{value:?}")
}

/// The runtime settles the bindings with at most this many simultaneous sweeps
/// and fails beyond it (`eval_and_apply_update_rows`); a component that would
/// succeed where the linked kernel fails is refused instead.
fn require_settleable_bindings(component: &impl RefreshSource) -> Result<(), CodegenError> {
    let levels = component.parameter_binding_levels();
    if levels < policy::ALGEBRAIC_REFRESH_MAX_ITERS {
        return Ok(());
    }
    Err(CodegenError::dae_preparation_failed(
        format!(
            "unsupported-feature:initialization: parameter bindings form a dependency chain \
             {levels} levels deep; the runtime settles at most {} levels",
            policy::ALGEBRAIC_REFRESH_MAX_ITERS - 1
        ),
        None,
    ))
}

/// One chart's staged refresh plans (derivative, then algebraic), with the
/// algebraic plan's coverage of every algebraic coordinate proved.
fn chart_plans<'a>(
    problem: &'a solve::SolveProblem,
    artifacts: &solve::SolveArtifacts,
) -> Result<Vec<(&'a solve::RefreshPlan, Vec<solve::StagedRefreshStep<'a>>)>, CodegenError> {
    let owners = &problem.continuous.refresh_owners;
    let structural = &artifacts.continuous.structural;
    let mut plans = Vec::with_capacity(2);
    for (label, plan) in component_plans(owners) {
        let steps = owners
            .staged_refresh_steps(plan, plan.stage_schedule(structural))
            .map_err(|error| {
                CodegenError::dae_preparation_failed(
                    format!(
                        "unsupported-feature:algebraic_projection: {}",
                        refusal(label, error)
                    ),
                    None,
                )
            })?;
        plans.push((plan, steps));
    }
    if !algebraic_refresh_covers(problem, plans[1].0, &plans[1].1) {
        return Err(CodegenError::dae_preparation_failed(
            "unsupported-feature:algebraic_projection: the algebraic refresh leaves an \
             algebraic coordinate unsettled",
            None,
        ));
    }
    Ok(plans)
}

/// The implicit-residual block one chart's projection blocks read.
fn prepared_implicit(
    problem: &solve::SolveProblem,
) -> Result<PreparedScalarProgramBlock, CodegenError> {
    PreparedScalarProgramBlock::new(
        to_scalar_program_projection(&problem.continuous.implicit_rhs)?.into_block(),
    )
    .map_err(|error| CodegenError::template(error.to_string()))
}

/// The derivative kernel of an alternate chart, which the component evaluates
/// in place of the primary's while that chart is active.
fn alternate_derivative(
    problem: &solve::SolveProblem,
    numbering: RegisterNumbering,
) -> Result<Value, CodegenError> {
    super::solve_renderer::require_builtin_fmi_template_domain(problem)?;
    let scalar = rumoca_eval_solve::to_scalar_program_block(&problem.continuous.derivative_rhs)?;
    Ok(Value::from_object(ScalarProgramPlan::new(
        std::sync::Arc::new(scalar),
        numbering,
    )?))
}

/// Shared tables every chart's view is interned into.
#[derive(Default)]
struct ComponentTables {
    table: ProgramTable,
    assignments: AssignmentCatalog,
    records: Vec<BlockRecord>,
}

/// The step tables, blocks, and (for an alternate) derivative kernel of one
/// chart. With `seed_blocks`, the blocks of the chart's complete algebraic
/// plan, the ones the settled initialization tangent linearizes, are interned
/// and recorded there as (block id, canonical block) in plan order.
fn chart_value(
    system: &chart::ChartSystem<'_>,
    (chart, implicit, seed_len): (usize, &PreparedScalarProgramBlock, usize),
    tables: &mut ComponentTables,
    seed_blocks: Option<&mut Vec<(usize, usize)>>,
    (endpoint_derivative, numbering): (bool, RegisterNumbering),
) -> Result<(Value, [PlanAdmission; 2]), CodegenError> {
    let plans = chart_plans(&system.problem, &system.artifacts)?;
    let tangent_jvp = rumoca_eval_solve::to_scalar_program_block(
        &system.artifacts.continuous.implicit_jacobian_v,
    )?;
    let mut catalog = BlockCatalog {
        sources: BlockSources {
            problem: &system.problem,
            artifacts: &system.artifacts,
            implicit,
            seed_len,
            chart,
            tangent_jvp: &tangent_jvp,
        },
        table: &mut tables.table,
        ids: BTreeMap::new(),
        records: &mut tables.records,
    };
    let assignments = &mut tables.assignments;
    let (derivative, derivative_admission) =
        plan_value(plans[0].0, &plans[0].1, &mut catalog, assignments)?;
    let (algebraic, algebraic_admission) =
        plan_value(plans[1].0, &plans[1].1, &mut catalog, assignments)?;
    let owners = &system.problem.continuous.refresh_owners;
    let remainder = if endpoint_derivative
        && let Some(steps) = system
            .problem
            .accepted_endpoint_remainder(&system.artifacts.continuous.structural)
    {
        let relation = owners
            .algebraic_after_derivative()
            .expect("checked remainder");
        Some(plan_value(relation.remainder(), &steps, &mut catalog, assignments)?.0)
    } else {
        None
    };
    if let Some(seed_blocks) = seed_blocks {
        for &canonical in &plans[1].0.simultaneous_block_indices {
            seed_blocks.push((catalog.intern(canonical)?, canonical));
        }
    }
    let rhs = if chart == 0 {
        None
    } else {
        Some(alternate_derivative(&system.problem, numbering)?)
    };
    let value = minijinja::context! {
        derivative => derivative,
        algebraic => algebraic,
        rhs => rhs,
        derivative_remainder => remainder,
    };
    Ok((value, [derivative_admission, algebraic_admission]))
}

/// The switching descriptors of every chart, in chart order; none for a
/// component with one chart.
fn chart_records(
    component: &impl RefreshSource,
    systems: &[chart::ChartSystem<'_>],
    (implicits, seed_len): (&[PreparedScalarProgramBlock], usize),
    table: &mut ProgramTable,
) -> Result<Vec<chart::ChartRecord>, CodegenError> {
    if systems.len() <= 1 {
        return Ok(Vec::new());
    }
    let problem = component.problem();
    let (y, p) = component.instantiation_point();
    let point = chart::BindingPoint {
        y,
        p,
        pure_calls: component.pure_calls(),
        state_count: problem.solve_layout.state_scalar_count(),
        seed_len,
    };
    let mut records = systems
        .iter()
        .zip(implicits)
        .enumerate()
        .map(|(chart, (system, implicit))| {
            let sources = chart::ChartSources {
                chart,
                system,
                implicit,
                set: &problem.continuous.reduced_chart_set,
            };
            chart::chart_record(&sources, &point, table)
        })
        .collect::<Result<Vec<_>, _>>()?;
    chart::assign_nominals(&mut records, |index| component.solver_variable_scale(index));
    Ok(records)
}

/// The refresh view and the fact an explicit-RHS target is admitted on.
pub(super) struct MeRefreshView {
    pub(super) value: Value,
    pub(super) assignment_registers: usize,
    pub(super) emits_directional: bool,
    /// Retention is issued only for reconstructible coupled affine factors.
    pub(super) retains_affine_factors: bool,
    /// The typed facts of the same view.
    pub(super) admission: RefreshAdmission,
}

/// The component's bindings settle and the linked runtime runs its shape.
fn require_runtime_shape(component: &impl RefreshSource) -> Result<(), CodegenError> {
    require_settleable_bindings(component)?;
    match unsupported_runtime_shape(component.problem(), component.projects_state_manifold()) {
        Some(reason) => Err(CodegenError::dae_preparation_failed(
            format!("unsupported-feature:algebraic_projection: {reason}"),
            None,
        )),
        None => Ok(()),
    }
}

/// The view and plan admissions of every chart, in chart order. A settled
/// initialization linearizes the primary chart's complete algebraic plan,
/// whose blocks are recorded in `seed_blocks`.
fn chart_values(
    component: &impl RefreshSource,
    (systems, implicits, seed_len): (
        &[chart::ChartSystem<'_>],
        &[PreparedScalarProgramBlock],
        usize,
    ),
    tables: &mut ComponentTables,
    seed_blocks: &mut Vec<(usize, usize)>,
) -> Result<(Vec<Value>, Vec<[PlanAdmission; 2]>), CodegenError> {
    let settled_init = has_initialization_residual(component.problem());
    let flags = (
        systems.len() <= 1 && component.uses_endpoint_derivative(),
        component.register_numbering(),
    );
    let mut charts = Vec::with_capacity(systems.len());
    let mut admissions = Vec::with_capacity(systems.len());
    for (chart, (system, implicit)) in systems.iter().zip(implicits).enumerate() {
        let seeds = (chart == 0 && settled_init).then_some(&mut *seed_blocks);
        let (value, admission) =
            chart_value(system, (chart, implicit, seed_len), tables, seeds, flags)?;
        charts.push(value);
        admissions.push(admission);
    }
    Ok((charts, admissions))
}

pub(super) fn me_refresh_view(
    component: &impl RefreshSource,
) -> Result<MeRefreshView, CodegenError> {
    let (problem, artifacts) = (component.problem(), component.artifacts());
    let numbering = component.register_numbering();
    require_runtime_shape(component)?;
    let systems = chart::chart_systems(problem, artifacts);
    let switching = systems.len() > 1;
    let implicits = systems
        .iter()
        .map(|system| prepared_implicit(&system.problem))
        .collect::<Result<Vec<_>, _>>()?;
    let y_len = problem.solve_layout.solver_scalar_count();
    let seed_len = y_len + problem.layout.p_scalars();
    let mut tables = ComponentTables::default();
    if switching {
        tables.table.share_contents();
    }
    let mut seed_blocks = Vec::new();
    let (charts, mut plan_admissions) = chart_values(
        component,
        (&systems, &implicits, seed_len),
        &mut tables,
        &mut seed_blocks,
    )?;
    let trial_step = trial_step(component, &mut tables.assignments)?;
    let table = &mut tables.table;
    let switch_records = chart_records(component, &systems, (&implicits, seed_len), table)?;
    let variable_scales = scale_literals(component, y_len);
    let ComponentTables {
        mut table,
        assignments,
        mut records,
    } = tables;
    let blocks = records.iter().map(BlockRecord::admission).collect();
    let keep = place_retained(&mut records, &table);
    let lane_max = records.iter().map(BlockRecord::lane_max).max().unwrap_or(0);
    let (block_doubles, block_sizes) = block_workspace(&records, seed_len);
    let (init, init_doubles, init_admission) = initial::initialization_value(
        (problem, artifacts, numbering),
        (&mut table, &seed_blocks, seed_len),
    )?;
    let init_sizes = init.get_attr("sizes")?.as_usize().unwrap_or(0);
    let kernel = !records.is_empty() || init_doubles > 0;
    let emits_directional = !records.is_empty() || !table.jvp.is_empty();
    let lane_seed = table.lane_seed_storage(seed_len, lane_max)?;
    let (table, table_single_lane) = table.into_value(&implicits, numbering)?;
    let iso_doubles = table.get_attr("iso_max_outputs")?.as_usize().unwrap_or(1);
    let doubles = arena_doubles(
        problem.layout.y_scalars(),
        (block_doubles, iso_doubles),
        init_doubles,
        switching.then_some(&switch_records),
    );
    let (doubles, sizes) = with_manifold_arena(component, (doubles, block_sizes + init_sizes))?;
    let admission = RefreshAdmission {
        blocks,
        switching,
        state_manifold: certifies_state_manifold(component),
        init: init_admission,
        plans: plan_admissions.swap_remove(0),
        single_lane_loads: table_single_lane && assignments.tensor_loads_are_single_lane(),
    };
    let (assign, assignment_registers) = assignments.into_value(numbering)?;
    let retains_affine_factors = !keep.1.is_empty();
    let value = minijinja::context! {
        derivative => charts[0].get_attr("derivative")?,
        algebraic => charts[0].get_attr("algebraic")?,
        derivative_remainder => charts[0].get_attr("derivative_remainder")?,
        trial_step => trial_step,
        charts => charts,
        switching => switching.then(|| Value::from_serialize(&switch_records)),
        blocks => Value::from_serialize(&records),
        block_folds => block_folds(&records),
        table => table,
        kernel => kernel,
        assign => assign,
        init => init,
        work => minijinja::context! { doubles => doubles, sizes => sizes },
        keep => minijinja::context! { doubles => keep.0.0, sizes => keep.0.1, flags => keep.1 },
        seed_len => seed_len,
        lane_max => lane_max,
        stored => records.iter().any(BlockRecord::stored),
        lane_seed => lane_seed,
        variable_scales => variable_scales,
        policy => policy_value(),
        seed_rule => seed_rule(component),
        state_manifold => admission.state_manifold,
    };
    Ok(MeRefreshView {
        value,
        admission,
        assignment_registers,
        emits_directional,
        retains_affine_factors,
    })
}

/// The assignment step a derivative trial runs: the dynamic causal schedule's
/// remainder after the rows a trial holds, when Solve issues both.
fn trial_step(
    component: &impl RefreshSource,
    assignments: &mut AssignmentCatalog,
) -> Result<Option<[usize; 8]>, CodegenError> {
    let owners = &component.problem().continuous.refresh_owners;
    Ok(
        match (
            owners.exact_assignment_schedule(owners.derivative().dynamic_causal_sequence),
            component.derivative_trial_remainder(),
        ) {
            (Some(full), Some(trial)) => assignments
                .trial_schedule(full, trial)?
                .map(|(first, count)| [STEP_ASSIGN, first, count, 0, 0, 0, 0, 0]),
            _ => None,
        },
    )
}

fn scale_literals(component: &impl RefreshSource, solver_scalars: usize) -> Vec<String> {
    (0..solver_scalars)
        .map(|index| float_literal(component.solver_variable_scale(index)))
        .collect()
}

fn block_workspace(records: &[BlockRecord], seed_len: usize) -> (usize, usize) {
    records
        .iter()
        .map(|record| record.workspace(seed_len))
        .fold((1, 1), |(doubles, sizes), (d, s)| {
            (doubles.max(d), sizes.max(s))
        })
}

fn has_initialization_residual(problem: &solve::SolveProblem) -> bool {
    problem
        .initialization
        .residual()
        .len()
        .is_ok_and(|rows| rows > 0)
}

/// Whether the target's `rmc_initialize` certifies the settled states on the
/// retained manifold (`manifold_kernel`).
fn certifies_state_manifold(component: &impl RefreshSource) -> bool {
    component.projects_state_manifold()
        && !component
            .problem()
            .continuous
            .manifold_projection_plan
            .is_empty()
}

/// The arena `(doubles, sizes)` of a refresh view: the refresh's own, or for a
/// source whose target also projects onto the retained state manifold, the
/// larger of the two, since that projection runs after an accepted step,
/// outside every refresh frame.
fn with_manifold_arena(
    component: &impl RefreshSource,
    (doubles, sizes): (usize, usize),
) -> Result<(usize, usize), CodegenError> {
    if !component.projects_state_manifold() {
        return Ok((doubles, sizes));
    }
    let (manifold_doubles, manifold_sizes) = manifold::manifold_work(component.problem())?;
    Ok((doubles.max(manifold_doubles), sizes.max(manifold_sizes)))
}

/// The projection arena's doubles. The algebraic refresh takes its incoming
/// coordinate (the `Y_LEN` doubles the C allocates), its deepest block frame
/// and its isolator outputs. It nests inside the initialization frames and,
/// for a switching component, inside the chart frames: a completed-step
/// decision and a chart transfer keep the coordinate (`Y_LEN` again) below
/// the refresh they run, and above it the conditioning frame or the
/// transfer's row outputs the chart workspace bounds.
fn arena_doubles(
    y_scalars: usize,
    (block_doubles, iso_doubles): (usize, usize),
    init_doubles: usize,
    charts: Option<&Vec<chart::ChartRecord>>,
) -> usize {
    let y_doubles = y_scalars.max(1);
    let refresh_doubles = y_doubles + block_doubles + iso_doubles;
    let chart_frame = charts.map_or(0, |charts| {
        let workspace = charts.iter().map(chart::ChartRecord::workspace).max();
        y_doubles + workspace.unwrap_or(0)
    });
    refresh_doubles + init_doubles.max(chart_frame)
}

/// Lay the retained factorizations of the affine blocks end to end in the
/// retained storage of an instance, within its budget
/// (`block::grant_retention`): the total (doubles, size indices), zero when
/// no block keeps one, and the cache key offset of each retaining block.
/// Only blocks with the Solve degree proof can supply retained storage.
///
/// A block of the same factor class as an earlier one
/// (`BlockRecord::factor_class`) keeps that block's storage instead of its
/// own: blocks such as the right-hand-side columns of `A * X = B`, solved one
/// after another, then factor once while the key bits agree.
fn place_retained(
    records: &mut [BlockRecord],
    table: &ProgramTable,
) -> (block::Retained, Vec<usize>) {
    let mut leaders: BTreeMap<Vec<usize>, usize> = BTreeMap::new();
    let shares: Vec<Option<usize>> = records
        .iter()
        .enumerate()
        .map(|(index, record)| {
            let class = record.factor_class(table)?;
            let leader = *leaders.entry(class).or_insert(index);
            (leader != index).then_some(leader)
        })
        .collect();
    let storage: Vec<_> = records
        .iter()
        .zip(&shares)
        .map(|(record, share)| share.is_none().then(|| record.retained()).flatten())
        .collect();
    let (offsets, total) = block::grant_retention(&storage);
    let mut flags = Vec::new();
    for (index, record) in records.iter_mut().enumerate() {
        let own = offsets[index];
        if let Some(offset) = shares[index].map_or(own, |leader| offsets[leader]) {
            record.keep_at(offset);
            if own.is_some() {
                flags.push(offset.1);
            }
        }
    }
    (total, flags)
}

/// The one numerical policy both executors read.
fn policy_value() -> Value {
    minijinja::context! {
        tolerance => float_literal(policy::ALGEBRAIC_REFRESH_TOLERANCE),
        fallback_rate => float_literal(policy::PROJECTION_FALLBACK_REPORT_RATE),
        fallback_min_calls => policy::PROJECTION_FALLBACK_REPORT_MIN_CALLS,
        refresh_iters => policy::ALGEBRAIC_REFRESH_MAX_ITERS
            * policy::ALGEBRAIC_PROJECTION_ITER_FACTOR,
        refine_iters => policy::ALGEBRAIC_PROJECTION_MAX_ITERS,
        update_iters => policy::ALGEBRAIC_REFRESH_MAX_ITERS,
        trust_fraction => float_literal(policy::ALGEBRAIC_PROJECTION_TRUST_FRACTION),
        torn_iters => policy::TORN_OUTER_MAX_ITERS,
        torn_backtracks => policy::TORN_BACKTRACK_STEPS,
        torn_decrease => float_literal(policy::TORN_SUFFICIENT_DECREASE),
        correction_floor => float_literal(policy::CONVERGED_CORRECTION_FLOOR),
        chart_regular_multiple => float_literal(policy::CHART_REGULAR_MULTIPLE),
        chart_switch_keep => float_literal(policy::CHART_SWITCH_KEEP),
        chart_switch_improvement => float_literal(policy::CHART_SWITCH_IMPROVEMENT),
    }
}

/// Each recorded block's ES016 fold message, read from its own chart's
/// problem when the block was recorded. The distinct messages form one pool
/// (`texts`, each followed by a NUL), and each block holds its message's byte
/// offset in that pool, or `None`.
fn block_folds(records: &[BlockRecord]) -> Value {
    let mut texts: Vec<Vec<u8>> = Vec::new();
    let mut offset_of: BTreeMap<Vec<u8>, usize> = BTreeMap::new();
    let mut end = 0usize;
    let offsets: Vec<Option<usize>> = records
        .iter()
        .map(|record| {
            let text = record.fold()?.to_vec();
            Some(*offset_of.entry(text.clone()).or_insert_with(|| {
                let offset = end;
                end += text.len() + 1;
                texts.push(text);
                offset
            }))
        })
        .collect();
    // The messages one after the other, each closed by a NUL, as the
    // elements of a character array (a byte past ASCII cast, so a signed
    // `char` takes it without an overflow warning); an empty pool keeps one
    // NUL so the array is never empty.
    let mut pool: Vec<String> = texts
        .iter()
        .flat_map(|text| text.iter().copied().chain([0]))
        .map(|byte| {
            if byte.is_ascii() {
                byte.to_string()
            } else {
                format!("(char)0x{byte:02X}")
            }
        })
        .collect();
    if pool.is_empty() {
        pool.push("0".to_owned());
    }
    minijinja::context! { pool => pool, offsets => offsets }
}

/// The warm-start rule the generated C translates: the rule the refresh
/// owners state for whoever orders the source's evaluations (SPEC_0044
/// ME-PROJ-005).
fn seed_rule(source: &impl RefreshSource) -> String {
    format!(
        "{:?}",
        source
            .problem()
            .continuous
            .refresh_owners
            .seed_rule(source.executor())
    )
}

/// Replay the issued exact algebraic schedule for an explicit-assignment target.
/// No residual inspection or assignment-shape derivation happens in codegen.
pub(super) fn exact_algebraic_assignments_value(
    problem: &solve::SolveProblem,
    numbering: RegisterNumbering,
) -> Result<minijinja::Value, crate::errors::CodegenError> {
    if !super::solve_lazy::explicit_algebraic_assignment_complete(problem)
        || unsupported_runtime_shape(problem, false).is_some()
    {
        return Ok(minijinja::Value::from(()));
    }
    let owners = &problem.continuous.refresh_owners;
    let mut catalog = AssignmentCatalog::default();
    for stage in &owners.algebraic().value_stages {
        let solve::RefreshStage::ExactAssignments {
            static_sequence,
            dynamic_sequence,
            ..
        } = stage
        else {
            continue;
        };
        for sequence in [*static_sequence, *dynamic_sequence] {
            let Some(schedule) = owners.exact_assignment_schedule(sequence) else {
                continue;
            };
            catalog.schedule((0, problem), schedule)?;
        }
    }
    catalog.into_value(numbering).map(|(value, _)| value)
}
