//! Algebraic/derivative/root refresh-plan construction.
//!
//! The plans built here are consumed by `rumoca_solver::runtime::solve_runtime`
//! (the runtime state machine) and by this crate's prepared-block batching. The
//! module is `pub` only for that cross-crate consumer; nothing outside
//! `rumoca-solver`'s runtime should construct or mutate a [`RefreshPlan`].

mod capacity;
#[cfg(test)]
mod causal_dependency_tests;
mod causal_proofs;
mod dependency_domain;
mod event_dependencies;
mod execution;
mod input_event_reach;
mod output_inventory;
mod parameter_static;
mod ready_queue;
mod row_analysis;
mod row_candidates;
mod schedule;
mod source_catalog;
mod target_catalog;
use output_inventory::{OutputRowPosition, first_block_span, output_row_positions};
use rumoca_ir_solve::RefreshProfile;
#[cfg(test)]
mod tests;
#[cfg(test)]
pub(crate) use causal_dependency_tests::record_input_range_walk;

use std::collections::{BTreeMap, BTreeSet};
#[cfg(test)]
use std::sync::Arc;

use indexmap::{IndexMap, IndexSet};
use rumoca_ir_solve as solve;

use crate::prepared::row_y_input_ranges;
use crate::{EvalSolveError, PreparedScalarProgramBlock};
use causal_proofs::causal_step_certifies_exact_assignment;
pub use causal_proofs::{causal_step_coefficient_proof, causal_step_is_proven};

use capacity::{
    reserve_refresh_index_map_capacity, reserve_refresh_index_set_capacity,
    reserve_refresh_vec_capacity,
};
use dependency_domain::{CompactYDependencyError, CompactYDependencySet};
use event_dependencies::{accepted_step_assertion_dependencies, event_consumer_dependencies};
pub use input_event_reach::{InputEventReach, derive_input_event_reach};
use row_analysis::{PriorRowAnalysis, RowAnalysisCache, analyze_refresh_row};
use row_candidates::refresh_row_candidates;

#[cfg(test)]
use parameter_static::parameter_static_refresh_program;
use parameter_static::parameter_static_refresh_targets;
use ready_queue::SourceBatchedQueue;
use rumoca_ir_solve::{
    AlgebraicRefreshRow, ContinuousStaticParameters, RefreshPlan, RefreshRowOwnerId,
    RefreshRowSelection, RefreshRows, RefreshStage,
};
use schedule::build_refresh_stages;
use source_catalog::CanonicalScalarProgramCatalog;
use target_catalog::{ExactAssignmentAccess, TargetAssignmentCatalog};

pub fn trace_refresh_plan(model: &solve::SolveModel, name: &str, plan: &RefreshPlan) {
    if !trace_algebraic_refresh() {
        return;
    }
    let preview = plan
        .rows
        .iter()
        .take(64)
        .map(|row| {
            let target = model
                .problem
                .solver_name(row.target_index())
                .unwrap_or_else(|| "<unnamed>".to_owned());
            format!(
                "{target}@source{}:{}",
                row.source().node(),
                row.source().program()
            )
        })
        .collect::<Vec<_>>()
        .join(", ");
    let dynamic_preview = plan
        .dynamic_causal_rows()
        .iter()
        .map(|row| {
            let target = model
                .problem
                .solver_name(row.target_index())
                .unwrap_or_else(|| "<unnamed>".to_owned());
            format!(
                "{target}@source{}:{}",
                row.source().node(),
                row.source().program()
            )
        })
        .collect::<Vec<_>>()
        .join(", ");
    let duplicate_targets = plan.rows.len()
        - plan
            .rows
            .iter()
            .map(|row| row.target_index())
            .collect::<IndexSet<_>>()
            .len();
    let projection_unknowns = plan
        .simultaneous_plan
        .blocks
        .stages()
        .iter()
        .map(|stage| match stage {
            solve::ProjectionStage::Explicit(block) => block.y_indices.len(),
            solve::ProjectionStage::SingletonDeclarationRun { storage, .. } => storage.scalar_count,
        })
        .sum::<usize>();
    let coupled_blocks = plan
        .simultaneous_plan
        .blocks
        .explicit_blocks()
        .filter(|block| block.y_indices.len() > 1)
        .count();
    let max_block = plan
        .simultaneous_plan
        .blocks
        .stages()
        .iter()
        .map(|stage| match stage {
            solve::ProjectionStage::Explicit(block) => block.y_indices.len(),
            solve::ProjectionStage::SingletonDeclarationRun { .. } => 1,
        })
        .max()
        .unwrap_or(0);
    let direct_rows = plan
        .rows
        .iter()
        .filter(|row| row.direct_assignment_certified())
        .count();
    let exact_rows = plan
        .rows
        .iter()
        .filter(|row| row.exact_assignment_certified())
        .count();
    tracing::debug!(
        target: "rumoca_eval_solve::refresh",
        "{name} refresh plan: rows={} seed_rows={} static_seed_rows={} direct_rows={} exact_rows={} duplicate_targets={} projection_blocks={} value_projection_blocks={} projection_unknowns={} coupled_blocks={} max_block={} causal_certified={} rows=[{}] dynamic=[{}]",
        plan.rows.len(),
        plan.causal_seed_rows.len(),
        plan.static_causal_seed_rows.len(),
        direct_rows,
        exact_rows,
        duplicate_targets,
        plan.simultaneous_plan.blocks.len(),
        plan.value_projection_plan.blocks.len(),
        projection_unknowns,
        coupled_blocks,
        max_block,
        plan.causal_solution_certified,
        preview,
        dynamic_preview
    );
}

fn trace_algebraic_refresh() -> bool {
    tracing::enabled!(target: "rumoca_eval_solve::refresh", tracing::Level::DEBUG)
}

fn construct_refresh_row(
    draft: solve::AlgebraicRefreshRowDraft,
    span: Option<rumoca_core::Span>,
) -> Result<AlgebraicRefreshRow, EvalSolveError> {
    AlgebraicRefreshRow::checked(draft).map_err(|error| EvalSolveError::InvalidRow {
        message: error.to_string(),
        span,
    })
}

fn construct_refresh_selection(
    row_count: usize,
    indices: impl IntoIterator<Item = usize>,
    span: Option<rumoca_core::Span>,
) -> Result<RefreshRowSelection, EvalSolveError> {
    RefreshRowSelection::checked(row_count, indices).map_err(|error| EvalSolveError::InvalidRow {
        message: error.to_string(),
        span,
    })
}

fn build_canonical_algebraic_refresh_plan(
    problem: &solve::SolveProblem,
    catalog: &CanonicalScalarProgramCatalog<'_>,
    prior: Option<&PriorRowAnalysis<'_>>,
) -> Result<RefreshPlan, EvalSolveError> {
    validate_canonical_implicit_output_inventory(problem, catalog)?;
    let state_count = problem.solve_layout.state_scalar_count();
    let span = catalog.first_span();
    let mut rows = Vec::new();
    reserve_refresh_vec_capacity(
        &mut rows,
        catalog.len(),
        "canonical refresh assignment owners",
        span,
    )?;
    let mut claimed_targets = IndexSet::new();
    reserve_refresh_index_set_capacity(
        &mut claimed_targets,
        catalog.len(),
        "canonical refresh target owners",
        span,
    )?;
    let mut cache = RowAnalysisCache::with_last_candidates(
        catalog.len(),
        refresh_row_candidates(problem, catalog)
            .map(|candidate| (candidate.position.program_index, candidate.equation)),
        span,
    )?;
    for candidate in refresh_row_candidates(problem, catalog) {
        let equation_index = candidate.equation;
        let target_index = candidate.target;
        let position = candidate.position;
        let program = candidate.program;
        let analysis = analyze_refresh_row(
            program,
            (
                position.program_index,
                equation_index,
                position.output_offset,
                target_index,
            ),
            prior,
            &mut cache,
        );
        cache.finish_candidate(position.program_index, equation_index);
        let Some(analysis) = analysis? else {
            continue;
        };
        if !claimed_targets.insert(target_index) {
            continue;
        }
        rows.push(construct_refresh_row(
            solve::AlgebraicRefreshRowDraft {
                owner_id: RefreshRowOwnerId::checked(target_index).ok_or_else(|| {
                    EvalSolveError::InvalidRow {
                        message: "continuous refresh row owner index exceeds u32".to_string(),
                        span: Some(program.span),
                    }
                })?,
                source: program.source,
                equation_index,
                output_offset: position.output_offset,
                target_index,
                assignment_target: Some(target_index),
                assignment_shape: analysis.shape,
                direct_assignment_certified: analysis.direct,
                exact_assignment_certified: analysis.exact,
            },
            Some(program.span),
        )?);
    }
    drop(cache);
    drop(claimed_targets);
    let causal_solution_certified =
        complete_causal_projection_is_certified(problem, catalog, &rows);
    let mut plan = order_refresh_rows(rows, catalog, state_count, causal_solution_certified)?;
    plan.simultaneous_plan = problem.continuous.algebraic_projection_plan.clone();
    plan.simultaneous_block_indices = (0..plan.simultaneous_plan.blocks.len()).collect();
    configure_causal_seed_rows(
        &mut plan,
        catalog,
        state_count,
        ContinuousStaticParameters::from_layout(&problem.solve_layout),
    )?;
    Ok(plan)
}

fn validate_canonical_implicit_output_inventory(
    problem: &solve::SolveProblem,
    catalog: &CanonicalScalarProgramCatalog<'_>,
) -> Result<(), EvalSolveError> {
    let state_count = problem.solve_layout.state_scalar_count();
    let solver_count = problem.solve_layout.solver_scalar_count();
    let mut produced = vec![false; solver_count];
    for equation in 0..problem.continuous.implicit_row_targets.len() {
        let target = problem.continuous.implicit_row_targets.target_at(equation);
        let Some(solve::ScalarSlot::Y { index, .. }) = target else {
            continue;
        };
        if index >= solver_count {
            return Err(EvalSolveError::InvalidRow {
                message: format!(
                    "implicit residual output row {equation} targets Y index {index}, but the solver layout has {solver_count} rows"
                ),
                span: catalog.first_span(),
            });
        }
        if index < state_count {
            continue;
        }
        if !catalog.produces_output(equation) {
            return Err(EvalSolveError::InvalidRow {
                message: format!(
                    "implicit algebraic system is missing residual output row {equation}"
                ),
                span: catalog.first_span(),
            });
        }
        produced[index] = true;
    }
    for projection in problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
    {
        if projection
            .rows
            .iter()
            .all(|row| catalog.produces_output(*row))
        {
            mark_projection_outputs(&mut produced, solver_count, projection);
        }
    }
    if let Some(index) = (state_count..solver_count).find(|index| !produced[*index]) {
        return Err(EvalSolveError::InvalidRow {
            message: format!("implicit algebraic system is missing a producer for Y index {index}"),
            span: catalog.first_span(),
        });
    }
    Ok(())
}

pub fn build_algebraic_refresh_plan(
    problem: &solve::SolveProblem,
    block: &PreparedScalarProgramBlock,
) -> Result<RefreshPlan, EvalSolveError> {
    let state_count = problem.solve_layout.state_scalar_count();
    validate_implicit_output_inventory(problem, block.block())?;
    let row_target_rows = algebraic_refresh_rows_from_row_targets(problem, block, state_count)?;
    let mut rows_by_target = IndexMap::new();
    reserve_refresh_index_map_capacity(
        &mut rows_by_target,
        row_target_rows.len(),
        "row-target map",
        first_block_span(block.block()),
    )?;
    for row in row_target_rows {
        rows_by_target.insert(row.target_index(), row);
    }
    let mut rows = Vec::new();
    reserve_refresh_vec_capacity(
        &mut rows,
        rows_by_target.len(),
        "ordered target rows",
        first_block_span(block.block()),
    )?;
    rows.extend(rows_by_target.into_values());
    if trace_algebraic_refresh() {
        let owned = rows
            .iter()
            .map(|row| row.target_index())
            .collect::<BTreeSet<_>>();
        let missing = problem
            .continuous
            .algebraic_projection_plan
            .blocks
            .scalar_blocks()
            .iter()
            .flat_map(|block| block.y_indices.iter().copied())
            .filter(|target| !owned.contains(target))
            .filter_map(|target| {
                problem
                    .solver_name(target)
                    .map(|name| format!("{name}@{target}"))
            })
            .collect::<Vec<_>>();
        tracing::debug!(target: "rumoca_eval_solve::refresh", ?missing, "algebraic targets without exact refresh owners");
    }
    let causal_solution_certified =
        complete_causal_projection_is_certified(problem, block.block(), &rows);
    tracing::debug!(
        target: "rumoca_eval_solve::refresh",
        candidate = causal_solution_certified,
        rows = rows.len(),
        "complete algebraic causal-certificate candidate"
    );
    let mut plan = order_refresh_rows(rows, block.block(), state_count, causal_solution_certified)?;
    plan.simultaneous_plan = problem.continuous.algebraic_projection_plan.clone();
    plan.simultaneous_block_indices = (0..plan.simultaneous_plan.blocks.len()).collect();
    configure_causal_seed_rows(
        &mut plan,
        block.block(),
        state_count,
        ContinuousStaticParameters::from_layout(&problem.solve_layout),
    )?;
    Ok(plan)
}

fn validate_implicit_output_inventory(
    problem: &solve::SolveProblem,
    block: &solve::ScalarProgramBlock,
) -> Result<(), EvalSolveError> {
    let positions = output_row_positions(block)?;
    let state_count = problem.solve_layout.state_scalar_count();
    let solver_count = problem.solve_layout.solver_scalar_count();
    let targets = &problem.continuous.implicit_row_targets;
    let mut produced = vec![false; solver_count];
    for row in 0..targets.len() {
        let target = targets.target_at(row);
        let Some(solve::ScalarSlot::Y { index, .. }) = target else {
            continue;
        };
        if index >= solver_count {
            return Err(EvalSolveError::InvalidRow {
                message: format!(
                    "implicit residual output row {row} targets Y index {index}, but the solver layout has {solver_count} rows"
                ),
                span: first_block_span(block),
            });
        }
        // State-owned implicit rows are part of the residual inventory, but
        // algebraic refresh neither evaluates nor owns them.  In particular,
        // an explicit derivative row is allowed to have no residual program
        // in this block.  Validate only the algebraic suffix that this plan
        // is responsible for constructing.
        if index < state_count {
            continue;
        }
        if !positions.contains_key(&row) {
            return Err(EvalSolveError::InvalidRow {
                message: format!("implicit algebraic system is missing residual output row {row}"),
                span: first_block_span(block),
            });
        }
        produced[index] = true;
    }
    // A coupled or otherwise non-isolatable residual legitimately has no
    // direct row target. Its compiler-owned projection block is the producer.
    for projection in problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
    {
        if projection
            .rows
            .iter()
            .all(|row| positions.contains_key(row))
        {
            mark_projection_outputs(&mut produced, solver_count, projection);
        }
    }
    if let Some(index) = (state_count..solver_count).find(|index| !produced[*index]) {
        return Err(EvalSolveError::InvalidRow {
            message: format!("implicit algebraic system is missing a producer for Y index {index}"),
            span: first_block_span(block),
        });
    }
    Ok(())
}

fn mark_projection_outputs(
    produced: &mut [bool],
    solver_count: usize,
    projection: &solve::AlgebraicProjectionBlock,
) {
    for &index in &projection.y_indices {
        if index < solver_count {
            produced[index] = true;
        }
    }
}

fn algebraic_refresh_rows_from_row_targets(
    problem: &solve::SolveProblem,
    block: &PreparedScalarProgramBlock,
    state_count: usize,
) -> Result<Vec<AlgebraicRefreshRow>, EvalSolveError> {
    let solver_count = problem.solve_layout.solver_scalar_count();
    let span = first_block_span(block.block());
    let output_row_positions = output_row_positions(block.block())?;
    let mut rows = Vec::new();
    reserve_refresh_vec_capacity(
        &mut rows,
        problem.continuous.implicit_row_targets.len(),
        "row-target refresh rows",
        span,
    )?;
    let mut claimed_targets = IndexSet::new();
    reserve_refresh_index_set_capacity(
        &mut claimed_targets,
        problem.continuous.implicit_row_targets.len(),
        "claimed row targets",
        span,
    )?;
    for row_idx in 0..problem.continuous.implicit_row_targets.len() {
        let target = problem.continuous.implicit_row_targets.target_at(row_idx);
        let Some(solve::ScalarSlot::Y { index, .. }) = target else {
            continue;
        };
        let target_index = index;
        if target_index < state_count || target_index >= solver_count {
            continue;
        }
        let Some(position) = output_row_positions.get(&row_idx).copied() else {
            continue;
        };
        if !block.can_evaluate_declared_target_assignment(
            position.program_index,
            position.output_offset,
            target_index,
        ) {
            continue;
        }
        reserve_refresh_index_set_capacity(&mut claimed_targets, 1, "claimed row targets", span)?;
        if !claimed_targets.insert(target_index) {
            continue;
        }
        rows.push(construct_refresh_row(
            solve::AlgebraicRefreshRowDraft {
                owner_id: RefreshRowOwnerId::checked(target_index).ok_or_else(|| {
                    EvalSolveError::InvalidRow {
                        message: "continuous refresh row owner index exceeds u32".to_string(),
                        span,
                    }
                })?,
                source: solve::RefreshScalarProgramSource::checked(0, position.program_index)
                    .ok_or_else(|| EvalSolveError::InvalidRow {
                        message: "continuous refresh source identity exceeds u32".to_string(),
                        span,
                    })?,
                equation_index: row_idx,
                output_offset: position.output_offset,
                target_index,
                assignment_target: Some(target_index),
                assignment_shape: block
                    .assignment_shape_for_output(
                        position.program_index,
                        position.output_offset,
                        target_index,
                    )
                    .cloned(),
                direct_assignment_certified: block.certifies_direct_target_assignment(
                    position.program_index,
                    position.output_offset,
                    target_index,
                ),
                exact_assignment_certified: block.certifies_exact_target_assignment_output(
                    position.program_index,
                    position.output_offset,
                    target_index,
                ),
            },
            span,
        )?);
    }
    Ok(rows)
}

pub fn build_derivative_refresh_plan(
    problem: &solve::SolveProblem,
    derivative_block: &solve::ScalarProgramBlock,
    implicit_block: &PreparedScalarProgramBlock,
    full_plan: &RefreshPlan,
) -> Result<RefreshPlan, EvalSolveError> {
    let state_count = problem.solve_layout.state_scalar_count();
    let initial_deps = derivative_row_dependencies(derivative_block, state_count)?;
    build_dependency_refresh_plan(problem, implicit_block, full_plan, initial_deps)
}

/// Construct the complete checked refresh inventory while Solve lowering owns
/// the canonical continuous and event projections. Runtime adapters consume
/// this aggregate and never rerun dependency or assignment discovery.
pub fn build_continuous_refresh_owners(
    problem: &mut solve::SolveProblem,
) -> Result<solve::ContinuousRefreshOwners, EvalSolveError> {
    build_refresh_owners(problem, None)
}

/// The execution family a model's refresh owners are issued for.
/// Construct refresh owners from the finalized problem and actual call table.
pub fn build_continuous_refresh_owners_with_calls(
    problem: &mut solve::SolveProblem,
    calls: &solve::SolvePureCallTable,
    profile: RefreshProfile,
) -> Result<solve::ContinuousRefreshOwners, EvalSolveError> {
    normalize_algebraic_projection_tearing(problem)?;
    if profile == RefreshProfile::NativeCompact
        && let Some(owners) = solve::ContinuousRefreshOwners::try_compact_with_calls(problem, calls)
            .map_err(compact_refresh_error)?
    {
        return Ok(owners);
    }
    build_scalar_refresh_owners(problem, None)
}

/// Reuse only the primary row analysis; the actual current table owns calls.
pub fn build_continuous_refresh_owners_from_with_calls(
    problem: &mut solve::SolveProblem,
    primary: &solve::SolveProblem,
    calls: &solve::SolvePureCallTable,
    profile: RefreshProfile,
) -> Result<solve::ContinuousRefreshOwners, EvalSolveError> {
    if profile == RefreshProfile::NativeCompact && prefers_compact_refresh(problem, primary) {
        return build_continuous_refresh_owners_with_calls(problem, calls, profile);
    }
    let prior = PriorRowAnalysis::new(primary)?;
    normalize_algebraic_projection_tearing(problem)?;
    build_scalar_refresh_owners(problem, Some(&prior))
}

fn prefers_compact_refresh(problem: &solve::SolveProblem, primary: &solve::SolveProblem) -> bool {
    primary
        .continuous
        .refresh_owners
        .has_compact_source_recipe()
        || problem
            .continuous
            .algebraic_projection_plan
            .blocks
            .stages()
            .iter()
            .any(|stage| {
                matches!(
                    stage,
                    solve::ProjectionStage::SingletonDeclarationRun { .. }
                )
            })
}

fn build_refresh_owners(
    problem: &mut solve::SolveProblem,
    prior: Option<&PriorRowAnalysis<'_>>,
) -> Result<solve::ContinuousRefreshOwners, EvalSolveError> {
    // Make the canonical block tearing exact-only before any refresh plan clones
    // it, so every runtime projection (the refresh owners' `simultaneous_plan`
    // and `value_projection_plan`, the value-stage plans that must replay those
    // blocks, and any direct reader of `algebraic_projection_plan`) sees the
    // same exact-only tearing.
    normalize_algebraic_projection_tearing(problem)?;
    if let Some(owners) = solve::ContinuousRefreshOwners::try_compact_for_problem(problem)
        .map_err(compact_refresh_error)?
    {
        return Ok(owners);
    }
    build_scalar_refresh_owners(problem, prior)
}

fn compact_refresh_error(error: solve::ContinuousRefreshConstructionError) -> EvalSolveError {
    EvalSolveError::InvalidRow {
        message: error.to_string(),
        span: None,
    }
}

fn build_scalar_refresh_owners(
    problem: &mut solve::SolveProblem,
    prior: Option<&PriorRowAnalysis<'_>>,
) -> Result<solve::ContinuousRefreshOwners, EvalSolveError> {
    let catalog = CanonicalScalarProgramCatalog::construct(&problem.continuous.implicit_rhs)?;
    let algebraic = build_canonical_algebraic_refresh_plan(problem, &catalog, prior)?;
    let state_count = problem.solve_layout.state_scalar_count();
    let derivative_dependencies =
        compute_block_dependencies(&problem.continuous.derivative_rhs, state_count)?;
    let derivative = build_dependency_refresh_plan_from_access(
        problem,
        &catalog,
        &algebraic,
        derivative_dependencies,
        catalog.positions(),
    )?;
    let mut root_dependencies =
        scalar_program_block_dependencies(&problem.events.root_conditions, state_count)?;
    root_dependencies.extend(scalar_program_block_dependencies(
        &problem.events.delays.delay_time_rhs,
        state_count,
    )?);
    let root = build_dependency_refresh_plan_from_access(
        problem,
        &catalog,
        &algebraic,
        CompactYDependencySet::from_explicit(root_dependencies),
        catalog.positions(),
    )?;
    let event_dependencies = event_consumer_dependencies(problem, state_count, None)?;
    let event = build_dependency_refresh_plan_from_access(
        problem,
        &catalog,
        &algebraic,
        event_dependencies,
        catalog.positions(),
    )?;
    let accepted_step_assertions = build_dependency_refresh_plan_from_access(
        problem,
        &catalog,
        &algebraic,
        accepted_step_assertion_dependencies(problem, state_count)?,
        catalog.positions(),
    )?;
    let clock_events = (0..problem.clocks.periodic_event_schedules.len())
        .map(|clock_index| {
            let clock = problem
                .clocks
                .periodic_clock_id(clock_index)
                .ok_or_else(|| EvalSolveError::InvalidRow {
                    message: "periodic refresh clock identity is invalid".to_string(),
                    span: catalog.first_span(),
                })?;
            let dependencies = event_consumer_dependencies(problem, state_count, Some(clock))?;
            build_dependency_refresh_plan_from_access(
                problem,
                &catalog,
                &algebraic,
                dependencies,
                catalog.positions(),
            )
        })
        .collect::<Result<Vec<_>, _>>()?;
    let owners = solve::ContinuousRefreshOwners::checked_for_source(
        &problem.continuous.implicit_rhs,
        algebraic,
        derivative,
        root,
        event,
        accepted_step_assertions,
        clock_events,
    )
    .map_err(|error| EvalSolveError::InvalidRow {
        message: error.to_string(),
        span: catalog.first_span(),
    })?;
    Ok(owners)
}

/// Rewrite every algebraic block's tearing so back-substitution is exact-only.
///
/// Structural tearing is incidence-based and cannot know which causal rows are
/// exact explicit assignments, so a greedy causal step may be a genuine
/// implicit constraint. Runtime back-substitution is exact-only by
/// construction, so any causal step that is not a compiler-certified exact
/// target assignment is promoted into the reduced Newton here: its unknown
/// becomes a tear variable and its row a reduced residual. The reduced Newton
/// (with the tangent-plan Jacobian and line search over the tear variables)
/// then carries that nonlinearity, and the remaining causal steps stay exact.
fn normalize_algebraic_projection_tearing(
    problem: &mut solve::SolveProblem,
) -> Result<(), EvalSolveError> {
    let blocks = &problem.continuous.algebraic_projection_plan.blocks;
    if !blocks.explicit_blocks().any(|block| {
        block
            .tearing
            .as_ref()
            .is_some_and(|tearing| !tearing.causal_steps.is_empty())
    }) {
        return Ok(());
    }
    // Coupled tearing executes through the scalar projection used by the
    // runtime; compact independent singleton runs have no tearing to promote.
    let projection = crate::to_scalar_program_projection(&problem.continuous.implicit_rhs)?;
    let implicit_scalar_rhs = TargetAssignmentCatalog::new(projection.block())?;
    let shared_targets = problem
        .continuous
        .implicit_row_targets
        .shares_projection_owner(blocks);
    let rewritten = blocks.map_explicit_blocks(|block| {
        if let Some(tearing) = block.tearing.as_mut() {
            promote_inexact_causal_steps(tearing, &implicit_scalar_rhs)?;
        }
        Ok::<_, EvalSolveError>(())
    })?;
    if shared_targets {
        problem.continuous.implicit_row_targets =
            solve::ImplicitRowTargets::from_projection(&rewritten);
    }
    problem.continuous.algebraic_projection_plan.blocks = rewritten;
    Ok(())
}

/// Promote each causal step that is not an exact explicit assignment into the
/// reduced Newton, preserving `tear_y_indices.len() == residual_rows.len()`.
///
/// A promotion appends the step's unknown to `tear_y_indices` and its row to
/// `residual_rows` (one of each). Retained causal steps keep their original
/// relative order and stay valid, because a promoted unknown is fixed as a tear
/// variable before back-substitution runs. When every step is promoted the
/// block degenerates to a dense reduced Newton over all its unknowns, which is
/// exactly what an empty `causal_steps` drives.
///
/// A retained step also needs a proof that its isolated coefficient is bounded
/// away from zero (SPEC_0043 §4), which it then carries; a step without one is
/// promoted like an inexact one, so no executor divides by a coefficient the
/// construction did not bound.
///
/// A causal step whose row reads its unknown only through a coefficient proven
/// zero is a construction error: the zero-coefficient proof omits that term
/// from structural incidence, so matching could not have chosen the step, and
/// the step can never isolate its unknown.
pub(super) fn promote_inexact_causal_steps(
    tearing: &mut solve::BlockTearing,
    implicit_scalar_rhs: &impl ExactAssignmentAccess,
) -> Result<(), EvalSolveError> {
    let mut retained = Vec::with_capacity(tearing.causal_steps.len());
    for mut step in std::mem::take(&mut tearing.causal_steps) {
        let proof = implicit_scalar_rhs.coefficient_proof(step.row, step.y_index);
        if proof != solve::CausalCoefficient::Unproven
            && causal_step_certifies_exact_assignment(implicit_scalar_rhs, step.row, step.y_index)
        {
            step.coefficient = proof;
            retained.push(step);
            continue;
        }
        if let Some((program, output)) = implicit_scalar_rhs.row_output_position(step.row)
            && implicit_scalar_rhs
                .block()
                .program(program)
                .is_some_and(|ops| {
                    solve::isolates_through_zero_coefficient(ops, output, step.y_index)
                })
        {
            return Err(EvalSolveError::InvalidRow {
                message: format!(
                    "the causal step for solver slot {} reads it only through a coefficient proven zero; the structural incidence omits that term (SPEC_0032), so this step cannot come from matching",
                    step.y_index
                ),
                span: implicit_scalar_rhs.block().program_span(program),
            });
        }
        tearing.tear_y_indices.push(step.y_index);
        tearing.residual_rows.push(step.row);
    }
    tearing.causal_steps = retained;
    Ok(())
}

fn extend_scalar_block_dependencies(
    dependencies: &mut CompactYDependencySet,
    block: &solve::ScalarProgramBlock,
    state_count: usize,
) -> Result<(), EvalSolveError> {
    dependencies
        .extend_explicit(scalar_program_block_dependencies(block, state_count)?)
        .map_err(|error| compact_dependency_error(error, first_block_span(block)))
}

fn compute_block_dependencies(
    block: &solve::ComputeBlock,
    state_count: usize,
) -> Result<CompactYDependencySet, EvalSolveError> {
    block.validate_shape_contract("continuous refresh dependency certificate")?;
    let mut dependencies = CompactYDependencySet::default();
    for node in &block.nodes {
        extend_compute_node_dependencies(&mut dependencies, node, state_count)?;
    }
    Ok(dependencies)
}

fn extend_compute_node_dependencies(
    dependencies: &mut CompactYDependencySet,
    node: &solve::ComputeNode,
    state_count: usize,
) -> Result<(), EvalSolveError> {
    match node {
        solve::ComputeNode::ScalarPrograms(block) => {
            extend_scalar_block_dependencies(dependencies, block, state_count)?;
        }
        solve::ComputeNode::MatMul {
            lhs_ops,
            rhs_ops,
            span,
            ..
        } => {
            extend_program_dependencies(dependencies, lhs_ops, state_count, Some(*span))?;
            extend_program_dependencies(dependencies, rhs_ops, state_count, Some(*span))?;
        }
        solve::ComputeNode::LinSolve {
            setup_ops, span, ..
        } => extend_program_dependencies(dependencies, setup_ops, state_count, Some(*span))?,
        solve::ComputeNode::Map {
            domain,
            base_ops,
            load_strides,
            span,
            ..
        }
        | solve::ComputeNode::AffineStencil {
            domain,
            base_ops,
            load_strides,
            span,
            ..
        } => extend_affine_program_dependencies(
            dependencies,
            domain,
            base_ops,
            load_strides,
            state_count,
            *span,
        )?,
    }
    Ok(())
}

fn extend_affine_program_dependencies(
    dependencies: &mut CompactYDependencySet,
    domain: &rumoca_core::StructuredIndexDomain,
    base_ops: &[solve::LinearOp],
    load_strides: &[solve::AffineStencilLoadStride],
    state_count: usize,
    span: rumoca_core::Span,
) -> Result<(), EvalSolveError> {
    let point_count = domain
        .scalar_count()
        .map_err(|error| EvalSolveError::InvalidRow {
            message: format!("continuous refresh dependency domain is invalid: {error:?}"),
            span: Some(span),
        })?;
    if point_count == 0 {
        return Ok(());
    }
    extend_program_dependencies(dependencies, base_ops, state_count, Some(span))?;
    for (op_position, operation) in base_ops.iter().enumerate() {
        let solve::LinearOp::LoadY { index, .. } = operation else {
            continue;
        };
        let terms = load_strides
            .iter()
            .filter(|stride| stride.op_position == op_position)
            .flat_map(|stride| stride.terms.iter());
        dependencies
            .insert_affine(*index, domain, terms)
            .map_err(|error| compact_dependency_error(error, Some(span)))?;
    }
    Ok(())
}

fn extend_program_dependencies(
    dependencies: &mut CompactYDependencySet,
    program: &[solve::LinearOp],
    state_count: usize,
    span: Option<rumoca_core::Span>,
) -> Result<(), EvalSolveError> {
    for mut range in row_y_input_ranges(program) {
        range.start = range.start.max(state_count);
        dependencies
            .insert_range(range)
            .map_err(|error| compact_dependency_error(error, span))?;
    }
    Ok(())
}

fn compact_dependency_error(
    error: CompactYDependencyError,
    span: Option<rumoca_core::Span>,
) -> EvalSolveError {
    EvalSolveError::InvalidRow {
        message: error.to_string(),
        span,
    }
}

fn build_dependency_refresh_plan(
    problem: &solve::SolveProblem,
    prepared_implicit_block: &PreparedScalarProgramBlock,
    full_plan: &RefreshPlan,
    initial_deps: IndexSet<usize>,
) -> Result<RefreshPlan, EvalSolveError> {
    let implicit_block = prepared_implicit_block.block();
    let output_positions = output_row_positions(implicit_block)?;
    build_dependency_refresh_plan_from_access(
        problem,
        implicit_block,
        full_plan,
        CompactYDependencySet::from_explicit(initial_deps),
        &output_positions,
    )
}

fn build_dependency_refresh_plan_from_access<A: RefreshProgramAccess + ?Sized>(
    problem: &solve::SolveProblem,
    implicit_block: &A,
    full_plan: &RefreshPlan,
    initial_deps: CompactYDependencySet,
    output_positions: &IndexMap<usize, OutputRowPosition>,
) -> Result<RefreshPlan, EvalSolveError> {
    let state_count = problem.solve_layout.state_scalar_count();
    let span = implicit_block.first_span();
    let target_to_row = dependency_target_rows(full_plan, span)?;
    let block_by_target = dependency_blocks_by_target(problem, full_plan, state_count, span)?;
    let (needed, needed_blocks) = collect_dependency_closure(
        full_plan,
        implicit_block,
        initial_deps,
        &target_to_row,
        &block_by_target,
        output_positions,
        state_count,
    )?;
    let mut rows = Vec::new();
    reserve_refresh_vec_capacity(
        &mut rows,
        full_plan.rows.len(),
        "dependency refresh rows",
        span,
    )?;
    rows.extend(
        full_plan
            .rows
            .iter()
            .filter(|row| needed.contains(&row.target_index()))
            .cloned(),
    );
    append_exact_projection_owners(
        implicit_block,
        full_plan,
        &needed,
        &needed_blocks,
        output_positions,
        &mut rows,
    )?;
    let selected_blocks = full_plan
        .simultaneous_plan
        .blocks
        .scalar_blocks()
        .iter()
        .enumerate()
        .filter(|(block_idx, _)| needed_blocks.contains(block_idx))
        .collect::<Vec<_>>();
    let simultaneous_plan = solve::AlgebraicProjectionPlan {
        blocks: (selected_blocks
            .iter()
            .map(|(_, block)| (*block).clone())
            .collect::<Vec<_>>())
        .into(),
    };
    let simultaneous_block_indices = selected_blocks
        .iter()
        .map(|(local_index, _)| full_plan.simultaneous_block_indices[*local_index])
        .collect();
    let causal_solution_certified = dependency_causal_projection_is_certified(
        &rows,
        &needed,
        &simultaneous_plan,
        state_count,
        problem.solve_layout.solver_scalar_count(),
    );
    let mut plan =
        order_refresh_rows(rows, implicit_block, state_count, causal_solution_certified)?;
    plan.simultaneous_plan = simultaneous_plan;
    plan.simultaneous_block_indices = simultaneous_block_indices;
    configure_causal_seed_rows(
        &mut plan,
        implicit_block,
        state_count,
        ContinuousStaticParameters::from_layout(&problem.solve_layout),
    )?;
    Ok(plan)
}

fn append_exact_projection_owners<A: RefreshProgramAccess + ?Sized>(
    block: &A,
    full_plan: &RefreshPlan,
    needed: &IndexSet<usize>,
    needed_blocks: &IndexSet<usize>,
    output_positions: &IndexMap<usize, OutputRowPosition>,
    rows: &mut Vec<AlgebraicRefreshRow>,
) -> Result<(), EvalSolveError> {
    let span = block.first_span();
    let mut analyses = RowAnalysisCache::default();
    let mut claimed_targets = rows
        .iter()
        .map(|row| row.target_index())
        .collect::<IndexSet<_>>();
    reserve_refresh_index_set_capacity(
        &mut claimed_targets,
        needed.len(),
        "dependency exact-owner targets",
        span,
    )?;
    for block_index in needed_blocks {
        let Some(projection_block) = full_plan
            .simultaneous_plan
            .blocks
            .scalar_blocks()
            .get(*block_index)
        else {
            continue;
        };
        let ([equation_index], [target_index]) = (
            projection_block.rows.as_slice(),
            projection_block.y_indices.as_slice(),
        ) else {
            continue;
        };
        if !needed.contains(target_index) || claimed_targets.contains(target_index) {
            continue;
        }
        let Some(position) = output_positions.get(equation_index).copied() else {
            continue;
        };
        let Some(program) = block.program(position.program_index) else {
            continue;
        };
        let (assignment_shape, certificates) = analyses.assignment(
            position.program_index,
            program,
            position.output_offset,
            *target_index,
        );
        if !certificates.exact {
            continue;
        }
        reserve_refresh_vec_capacity(rows, 1, "dependency exact-owner rows", span)?;
        rows.push(construct_refresh_row(
            solve::AlgebraicRefreshRowDraft {
                owner_id: RefreshRowOwnerId::checked(*target_index).ok_or_else(|| {
                    EvalSolveError::InvalidRow {
                        message: "continuous refresh row owner index exceeds u32".to_string(),
                        span,
                    }
                })?,
                source: block.source(position.program_index).ok_or_else(|| {
                    EvalSolveError::InvalidRow {
                        message: "continuous refresh source identity exceeds u32".to_string(),
                        span,
                    }
                })?,
                equation_index: *equation_index,
                output_offset: position.output_offset,
                target_index: *target_index,
                assignment_target: Some(*target_index),
                assignment_shape,
                direct_assignment_certified: certificates.direct,
                exact_assignment_certified: true,
            },
            span,
        )?);
        claimed_targets.insert(*target_index);
    }
    Ok(())
}

fn dependency_target_rows(
    plan: &RefreshPlan,
    span: Option<rumoca_core::Span>,
) -> Result<IndexMap<usize, solve::RefreshScalarProgramSource>, EvalSolveError> {
    let mut target_to_row = IndexMap::new();
    reserve_refresh_index_map_capacity(
        &mut target_to_row,
        plan.rows.len(),
        "dependency target-to-row map",
        span,
    )?;
    target_to_row.extend(
        plan.rows
            .iter()
            .map(|row| (row.target_index(), row.source())),
    );
    Ok(target_to_row)
}

fn dependency_blocks_by_target(
    problem: &solve::SolveProblem,
    plan: &RefreshPlan,
    state_count: usize,
    span: Option<rumoca_core::Span>,
) -> Result<IndexMap<usize, usize>, EvalSolveError> {
    let mut block_by_target = IndexMap::new();
    reserve_refresh_index_map_capacity(
        &mut block_by_target,
        problem
            .solve_layout
            .solver_scalar_count()
            .saturating_sub(state_count),
        "dependency projection-block map",
        span,
    )?;
    for (block_index, block) in plan
        .simultaneous_plan
        .blocks
        .scalar_blocks()
        .iter()
        .enumerate()
    {
        block_by_target.extend(
            block
                .y_indices
                .iter()
                .map(|target_index| (*target_index, block_index)),
        );
    }
    Ok(block_by_target)
}

fn collect_dependency_closure<A: RefreshProgramAccess + ?Sized>(
    plan: &RefreshPlan,
    implicit_block: &A,
    initial_deps: CompactYDependencySet,
    target_to_row: &IndexMap<usize, solve::RefreshScalarProgramSource>,
    block_by_target: &IndexMap<usize, usize>,
    output_positions: &IndexMap<usize, OutputRowPosition>,
    state_count: usize,
) -> Result<(IndexSet<usize>, IndexSet<usize>), EvalSolveError> {
    let span = implicit_block.first_span();
    let exact_rows = issued_exact_assignment_rows(plan);
    let mut execution = BTreeMap::new();
    let mut stack = initial_deps
        .into_seed_stack(target_to_row.keys().chain(block_by_target.keys()).copied())
        .map_err(|error| compact_dependency_error(error, span))?;
    let mut needed = IndexSet::new();
    reserve_refresh_index_set_capacity(&mut needed, stack.len(), "dependency needed set", span)?;
    let mut needed_blocks = IndexSet::new();
    reserve_refresh_index_set_capacity(
        &mut needed_blocks,
        plan.simultaneous_plan.blocks.len(),
        "dependency projection blocks",
        span,
    )?;
    while let Some(index) = stack.pop() {
        if index < state_count || !insert_dependency(&mut needed, index, span)? {
            continue;
        }
        let Some(block_index) = block_by_target.get(&index).copied() else {
            if let Some(source) = target_to_row.get(&index).copied() {
                enqueue_source_dependencies(implicit_block, source, state_count, &mut stack, span)?;
            }
            continue;
        };
        if !insert_projection_block(&mut needed_blocks, block_index, span)? {
            continue;
        }
        if let Some(row) = exact_rows.get(&index) {
            enqueue_exact_assignment_dependencies(
                implicit_block,
                row,
                state_count,
                &mut stack,
                &mut execution,
                span,
            )?;
        } else {
            enqueue_projection_block_dependencies(
                plan,
                implicit_block,
                output_positions,
                block_index,
                state_count,
                &mut stack,
            )?;
        }
    }
    Ok((needed, needed_blocks))
}

fn issued_exact_assignment_rows(plan: &RefreshPlan) -> BTreeMap<usize, &AlgebraicRefreshRow> {
    plan.value_stages
        .iter()
        .filter_map(|stage| match stage {
            RefreshStage::ExactAssignments {
                static_rows,
                dynamic_rows,
                ..
            } => Some((static_rows, dynamic_rows)),
            _ => None,
        })
        .flat_map(|(static_rows, dynamic_rows)| {
            plan.selected_rows(static_rows)
                .iter()
                .chain(plan.selected_rows(dynamic_rows).iter())
        })
        .map(|row| (row.target_index(), row))
        .collect()
}

/// Enqueue what executing one issued exact assignment reads: the value
/// footprint of its expression prefix and the execution obligations (guards
/// without a result included) of that same prefix, proven once per source.
fn enqueue_exact_assignment_dependencies<A: RefreshProgramAccess + ?Sized>(
    block: &A,
    row: &AlgebraicRefreshRow,
    state_count: usize,
    stack: &mut Vec<usize>,
    execution: &mut BTreeMap<
        solve::RefreshScalarProgramSource,
        solve::ScalarProgramExecutionYDependency,
    >,
    span: Option<rumoca_core::Span>,
) -> Result<(), EvalSolveError> {
    let (Some(program), Some(shape)) = (block.source_program(row.source()), row.assignment_shape())
    else {
        return Err(EvalSolveError::InvalidRow {
            message: "issued exact assignment lacks its source or shape".to_string(),
            span,
        });
    };
    // The assignment reads exactly the footprint of its value registers over
    // its expression prefix; a prefix the program does not hold, or an
    // unbounded register, reads every input (fail closed).
    let footprint = program.get(..shape.expr_eval_len()).and_then(|prefix| {
        solve::ScalarProgramYDependency::new(prefix).footprint(shape.value_registers())
    });
    // A prefix whose execution the walk refuses reads every input as well.
    let obligations = execution
        .entry(row.source())
        .or_insert_with(|| solve::ScalarProgramExecutionYDependency::new(program))
        .prefix(shape.expr_eval_len());
    let reads: Box<dyn Iterator<Item = usize>> = match (&footprint, &obligations) {
        (Some(footprint), Some(obligations)) => {
            Box::new(footprint.iter().chain(obligations.iter()))
        }
        _ => Box::new(row_y_input_ranges(program).into_iter().flatten()),
    };
    for dependency in reads {
        if dependency >= state_count {
            reserve_refresh_vec_capacity(stack, 1, "exact assignment dependency stack", span)?;
            stack.push(dependency);
        }
    }
    Ok(())
}

fn insert_dependency(
    needed: &mut IndexSet<usize>,
    index: usize,
    span: Option<rumoca_core::Span>,
) -> Result<bool, EvalSolveError> {
    reserve_refresh_index_set_capacity(needed, 1, "dependency needed set", span)?;
    Ok(needed.insert(index))
}

fn insert_projection_block(
    needed: &mut IndexSet<usize>,
    index: usize,
    span: Option<rumoca_core::Span>,
) -> Result<bool, EvalSolveError> {
    reserve_refresh_index_set_capacity(needed, 1, "dependency projection blocks", span)?;
    Ok(needed.insert(index))
}

fn enqueue_projection_block_dependencies<A: RefreshProgramAccess + ?Sized>(
    plan: &RefreshPlan,
    implicit_block: &A,
    output_positions: &IndexMap<usize, OutputRowPosition>,
    block_index: usize,
    state_count: usize,
    stack: &mut Vec<usize>,
) -> Result<(), EvalSolveError> {
    let span = implicit_block.first_span();
    let block = &plan.simultaneous_plan.blocks.scalar_blocks()[block_index];
    reserve_refresh_vec_capacity(stack, block.y_indices.len(), "dependency stack", span)?;
    stack.extend(block.y_indices.iter().copied());
    for equation_index in &block.rows {
        if let Some(position) = output_positions.get(equation_index) {
            enqueue_row_dependencies(
                implicit_block,
                position.program_index,
                state_count,
                stack,
                span,
            )?;
        }
    }
    Ok(())
}

fn enqueue_row_dependencies<A: RefreshProgramAccess + ?Sized>(
    block: &A,
    row_index: usize,
    state_count: usize,
    stack: &mut Vec<usize>,
    span: Option<rumoca_core::Span>,
) -> Result<(), EvalSolveError> {
    let Some(program) = block.program(row_index) else {
        return Ok(());
    };
    for dependency in row_y_input_ranges(program).into_iter().flatten() {
        if dependency >= state_count {
            reserve_refresh_vec_capacity(stack, 1, "dependency stack", span)?;
            stack.push(dependency);
        }
    }
    Ok(())
}

fn enqueue_source_dependencies<A: RefreshProgramAccess + ?Sized>(
    block: &A,
    source: solve::RefreshScalarProgramSource,
    state_count: usize,
    stack: &mut Vec<usize>,
    span: Option<rumoca_core::Span>,
) -> Result<(), EvalSolveError> {
    let Some(program) = block.source_program(source) else {
        return Ok(());
    };
    for dependency in row_y_input_ranges(program).into_iter().flatten() {
        if dependency >= state_count {
            reserve_refresh_vec_capacity(stack, 1, "dependency stack", span)?;
            stack.push(dependency);
        }
    }
    Ok(())
}

fn configure_causal_seed_rows<A: RefreshProgramAccess + ?Sized>(
    plan: &mut RefreshPlan,
    block: &A,
    state_count: usize,
    continuous_static_parameters: ContinuousStaticParameters,
) -> Result<(), EvalSolveError> {
    let span = block.first_span();
    plan.causal_seed_rows = construct_refresh_selection(plan.rows.len(), 0..plan.rows.len(), span)?;
    let static_targets =
        parameter_static_refresh_targets(plan, block, state_count, continuous_static_parameters);
    plan.static_causal_seed_rows = construct_refresh_selection(
        plan.rows.len(),
        plan.rows
            .iter()
            .enumerate()
            .filter(|(_, row)| static_targets.contains(&row.target_index()))
            .map(|(index, _)| index),
        span,
    )?;
    plan.dynamic_causal_seed_rows = construct_refresh_selection(
        plan.rows.len(),
        plan.rows
            .iter()
            .enumerate()
            .filter(|(_, row)| !static_targets.contains(&row.target_index()))
            .map(|(index, _)| index),
        span,
    )?;
    plan.value_projection_plan = if plan.causal_solution_certified {
        let seeded = exact_seed_assignments(plan.causal_rows());
        solve::AlgebraicProjectionPlan {
            blocks: (plan
                .simultaneous_plan
                .blocks
                .scalar_blocks()
                .iter()
                .filter(|block| !block_is_exactly_seeded(block, &seeded))
                .cloned()
                .collect::<Vec<_>>())
            .into(),
        }
    } else {
        // An uncertified seed order may read an algebraic dependency whose
        // producer is only present in the simultaneous plan. Such a seed is a
        // useful warm start, but it cannot replace its residual block: the
        // producer can change after the seed ran. Retain every block until the
        // complete seed schedule is dependency-certified.
        plan.simultaneous_plan.clone()
    };
    let mut dependencies = RowDependencyCache::default();
    plan.value_stages = build_refresh_stages(
        &plan.simultaneous_plan,
        &plan.simultaneous_block_indices,
        &plan.rows,
        &plan.static_causal_seed_rows,
        plan.causal_solution_certified,
        |row, targets| {
            block.source_program(row.source()).map(|operations| {
                execution::refresh_row_execution_dependency_positions(
                    row,
                    operations,
                    state_count,
                    targets,
                    &mut dependencies,
                )
            })
        },
    )
    .map_err(|error| EvalSolveError::InvalidRow {
        message: error.to_string(),
        span,
    })?;
    plan.check_staged_execution_order(|source| block.source_program(source));
    Ok(())
}

/// `(equation, target)` of every seed row that is a certified exact
/// assignment of its own target.
fn exact_seed_assignments(seed_rows: RefreshRows<'_>) -> BTreeSet<(usize, usize)> {
    seed_rows
        .iter()
        .filter(|seed| {
            seed.assignment_target() == Some(seed.target_index())
                && seed.exact_assignment_certified()
        })
        .map(|seed| (seed.equation_index(), seed.target_index()))
        .collect()
}

fn block_is_exactly_seeded(
    block: &solve::AlgebraicProjectionBlock,
    seeded: &BTreeSet<(usize, usize)>,
) -> bool {
    block.rows.len() == 1
        && block.y_indices.len() == 1
        && block
            .rows
            .iter()
            .zip(&block.y_indices)
            .all(|(&row, &target)| seeded.contains(&(row, target)))
}

fn dependency_causal_projection_is_certified(
    rows: &[AlgebraicRefreshRow],
    needed: &IndexSet<usize>,
    plan: &solve::AlgebraicProjectionPlan,
    state_count: usize,
    solver_count: usize,
) -> bool {
    if rows.len() != needed.len() {
        return false;
    }
    let rows_by_target = rows
        .iter()
        .map(|row| (row.target_index(), row))
        .collect::<IndexMap<_, _>>();
    if rows_by_target.len() != needed.len()
        || rows.iter().any(|row| {
            row.target_index() < state_count
                || row.target_index() >= solver_count
                || row.assignment_target() != Some(row.target_index())
                || !row.exact_assignment_certified()
        })
    {
        return false;
    }
    let mut matched = IndexSet::new();
    for projection_block in plan.blocks.scalar_blocks() {
        let ([equation_index], [target_index]) = (
            projection_block.rows.as_slice(),
            projection_block.y_indices.as_slice(),
        ) else {
            return false;
        };
        let Some(row) = rows_by_target.get(target_index) else {
            return false;
        };
        if row.equation_index() != *equation_index
            || !needed.contains(target_index)
            || !matched.insert(*target_index)
        {
            return false;
        }
    }
    matched.len() == needed.len()
}

trait RefreshProgramAccess {
    fn program(&self, index: usize) -> Option<&[solve::LinearOp]>;
    fn source(&self, index: usize) -> Option<solve::RefreshScalarProgramSource>;
    fn source_index(&self, source: solve::RefreshScalarProgramSource) -> Option<usize>;
    fn program_span(&self, index: usize) -> Option<rumoca_core::Span>;
    fn first_span(&self) -> Option<rumoca_core::Span>;

    fn source_program(
        &self,
        source: solve::RefreshScalarProgramSource,
    ) -> Option<&[solve::LinearOp]> {
        self.source_index(source)
            .and_then(|index| self.program(index))
    }

    fn source_span(&self, source: solve::RefreshScalarProgramSource) -> Option<rumoca_core::Span> {
        self.source_index(source)
            .and_then(|index| self.program_span(index))
    }
}

impl RefreshProgramAccess for solve::ScalarProgramBlock {
    fn program(&self, index: usize) -> Option<&[solve::LinearOp]> {
        self.programs().get(index).map(Vec::as_slice)
    }

    fn source(&self, index: usize) -> Option<solve::RefreshScalarProgramSource> {
        solve::RefreshScalarProgramSource::checked(0, index)
    }

    fn source_index(&self, source: solve::RefreshScalarProgramSource) -> Option<usize> {
        (source.node() == 0)
            .then(|| usize::try_from(source.program()).ok())
            .flatten()
            .filter(|index| *index < self.programs().len())
    }

    fn program_span(&self, index: usize) -> Option<rumoca_core::Span> {
        self.program_span(index)
    }

    fn first_span(&self) -> Option<rumoca_core::Span> {
        first_block_span(self)
    }
}

impl RefreshProgramAccess for CanonicalScalarProgramCatalog<'_> {
    fn program(&self, index: usize) -> Option<&[solve::LinearOp]> {
        self.program(index).map(|program| program.operations)
    }

    fn source(&self, index: usize) -> Option<solve::RefreshScalarProgramSource> {
        self.program(index).map(|program| program.source)
    }

    fn source_index(&self, source: solve::RefreshScalarProgramSource) -> Option<usize> {
        CanonicalScalarProgramCatalog::source_index(self, source)
    }

    fn program_span(&self, index: usize) -> Option<rumoca_core::Span> {
        self.program(index).map(|program| program.span)
    }

    fn first_span(&self) -> Option<rumoca_core::Span> {
        self.first_span()
    }
}

fn order_refresh_rows<A: RefreshProgramAccess + ?Sized>(
    rows: Vec<AlgebraicRefreshRow>,
    block: &A,
    state_count: usize,
    causal_solution_certified: bool,
) -> Result<RefreshPlan, EvalSolveError> {
    let span = block.first_span();
    let mut producer_by_target = BTreeMap::new();
    for (pos, row) in rows.iter().enumerate() {
        producer_by_target.insert(row.target_index(), pos);
    }
    let mut edges = Vec::new();
    reserve_refresh_vec_capacity(&mut edges, rows.len(), "refresh order edges", span)?;
    edges.resize_with(rows.len(), Vec::new);
    let mut indegree = Vec::new();
    reserve_refresh_vec_capacity(&mut indegree, rows.len(), "refresh order indegree", span)?;
    indegree.resize(rows.len(), 0usize);
    let mut dependencies = RowDependencyCache::default();
    for (row_pos, row) in rows.iter().enumerate() {
        let Some(ops) = block.source_program(row.source()) else {
            continue;
        };
        for dep_pos in refresh_row_dependency_positions(
            row,
            ops,
            state_count,
            &producer_by_target,
            &mut dependencies,
        ) {
            // Positions are distinct per row and each row is visited once, so
            // no edge repeats.
            if dep_pos == row_pos {
                continue;
            }
            reserve_refresh_vec_capacity(
                &mut edges[dep_pos],
                1,
                "refresh order edge list",
                block.source_span(row.source()).or(span),
            )?;
            edges[dep_pos].push(row_pos);
            indegree[row_pos] += 1;
        }
    }
    let mut ready = SourceBatchedQueue::default();
    for (idx, degree) in indegree.iter().enumerate() {
        if *degree == 0 {
            ready.push(rows[idx].source(), idx);
        }
    }
    let mut ordered = Vec::new();
    reserve_refresh_vec_capacity(&mut ordered, rows.len(), "ordered refresh rows", span)?;
    let mut emitted = Vec::new();
    reserve_refresh_vec_capacity(&mut emitted, rows.len(), "refresh emitted flags", span)?;
    emitted.resize(rows.len(), false);
    while let Some(row_pos) = ready.pop() {
        ordered.push(rows[row_pos].clone());
        emitted[row_pos] = true;
        for &next in &edges[row_pos] {
            indegree[next] -= 1;
            if indegree[next] == 0 {
                ready.push(rows[next].source(), next);
            }
        }
    }
    tracing::debug!(
        target: "rumoca_eval_solve::refresh",
        candidate = causal_solution_certified,
        ordered = ordered.len(),
        rows = rows.len(),
        "refresh causal ordering result"
    );
    let causal_solution_certified = causal_solution_certified && ordered.len() == rows.len();
    if !causal_solution_certified {
        ordered.extend(
            rows.into_iter()
                .enumerate()
                .filter_map(|(idx, row)| (!emitted[idx]).then_some(row)),
        );
    }
    let mut plan = RefreshPlan {
        static_causal_sequence: Default::default(),
        dynamic_causal_sequence: Default::default(),
        simultaneous_plan: solve::AlgebraicProjectionPlan::default(),
        simultaneous_block_indices: Vec::new(),
        value_projection_plan: solve::AlgebraicProjectionPlan::default(),
        causal_seed_rows: RefreshRowSelection::all(ordered.len()).map_err(|error| {
            EvalSolveError::InvalidRow {
                message: error.to_string(),
                span,
            }
        })?,
        static_causal_seed_rows: RefreshRowSelection::default(),
        dynamic_causal_seed_rows: RefreshRowSelection::default(),
        value_stages: Vec::new(),
        rows: ordered,
        causal_solution_certified,
        execution_order_refusal: None,
    };
    plan.check_causal_execution_order(|source| block.source_program(source));
    Ok(plan)
}

fn refresh_row_dependency_positions<'ops>(
    row: &AlgebraicRefreshRow,
    ops: &'ops [solve::LinearOp],
    state_count: usize,
    producer_by_target: &BTreeMap<usize, usize>,
    dependencies: &mut RowDependencyCache<'ops>,
) -> Vec<usize> {
    let mut positions = BTreeSet::new();
    let mut add = |index: usize| {
        if index >= state_count
            && index != row.target_index()
            && let Some(&position) = producer_by_target.get(&index)
        {
            positions.insert(position);
        }
    };
    // An assignment reads exactly the footprint of its value registers over
    // its expression prefix; the rows of one program share that prefix's
    // dependency table, so a wide program is analyzed once, not once a row.
    let footprint = row.assignment_shape().and_then(|shape| {
        dependencies.footprint(ops, shape.expr_eval_len(), shape.value_registers())
    });
    match footprint {
        // Only indices some row produces matter, so each interval is met
        // with the producers rather than walked index by index.
        Some(footprint) => {
            for interval in footprint.intervals() {
                for (&index, _) in producer_by_target.range(interval) {
                    add(index);
                }
            }
        }
        None => {
            for range in dependencies.input_ranges(ops) {
                for (&index, _) in producer_by_target.range(range.clone()) {
                    add(index);
                }
            }
        }
    }
    positions.into_iter().collect()
}

/// Per-program analyses shared by the rows that refresh from one program:
/// one complete register dependency table or one exact fallback prefix, and
/// the program's solver-Y input ranges. Programs are keyed by their operation slice.
#[derive(Default)]
struct RowDependencyCache<'ops> {
    prefixes: BTreeMap<(usize, usize), solve::ScalarProgramYDependencyQueries<'ops>>,
    inputs: BTreeMap<(usize, usize), Vec<std::ops::Range<usize>>>,
    execution: BTreeMap<(usize, usize), solve::ScalarProgramExecutionYDependency>,
}

impl<'ops> RowDependencyCache<'ops> {
    fn key(ops: &[solve::LinearOp]) -> (usize, usize) {
        (ops.as_ptr() as usize, ops.len())
    }

    fn footprint(
        &mut self,
        ops: &'ops [solve::LinearOp],
        len: usize,
        registers: impl IntoIterator<Item = solve::Reg>,
    ) -> Option<solve::IndexIntervals> {
        self.prefixes
            .entry(Self::key(ops))
            .or_insert_with(|| solve::ScalarProgramYDependencyQueries::new(ops))
            .footprint(len, registers)
    }

    fn input_ranges(&mut self, ops: &[solve::LinearOp]) -> &[std::ops::Range<usize>] {
        self.inputs
            .entry(Self::key(ops))
            .or_insert_with(|| row_y_input_ranges(ops))
    }

    fn solver_inputs_are_in_bounds(&mut self, ops: &[solve::LinearOp], count: usize) -> bool {
        self.input_ranges(ops).iter().all(|range| {
            #[cfg(test)]
            causal_dependency_tests::record_bounds_candidate();
            range.is_empty() || range.end <= count
        })
    }
}

fn complete_causal_projection_is_certified<A: RefreshProgramAccess + ?Sized>(
    problem: &solve::SolveProblem,
    block: &A,
    rows: &[AlgebraicRefreshRow],
) -> bool {
    let state_count = problem.solve_layout.state_scalar_count();
    let solver_count = problem.solve_layout.solver_scalar_count();
    // The projection tail contains both algebraic variables and computed
    // outputs; all are solver-Y unknowns in the compiler-owned BLT plan.
    let Some(projection_count) = solver_count.checked_sub(state_count) else {
        return false;
    };
    if rows.len() != projection_count {
        tracing::debug!(target: "rumoca_eval_solve::refresh", reason = "row count", rows = rows.len(), projection_count, "causal certificate rejected");
        return false;
    }
    let rows_by_equation = rows
        .iter()
        .map(|row| (row.equation_index(), row))
        .collect::<IndexMap<_, _>>();
    if rows_by_equation.len() != projection_count {
        tracing::debug!(target: "rumoca_eval_solve::refresh", reason = "duplicate equation", equations = rows_by_equation.len(), projection_count, "causal certificate rejected");
        return false;
    }
    let implicit_row_targets = &problem.continuous.implicit_row_targets;
    let mut dependencies = RowDependencyCache::default();
    if let Some(row) = rows.iter().find(|row| {
        !matches!(implicit_row_targets.target_at(row.equation_index()),
            Some(solve::ScalarSlot::Y { index, .. }) if index == row.target_index())
            || row.target_index() < state_count
            || row.target_index() >= solver_count
            // Every row reaching this check was issued its exact certificate
            // from this same source program, output offset, and target.
            || !row.exact_assignment_certified()
            || block.source_program(row.source()).is_none_or(|program| {
                !dependencies.solver_inputs_are_in_bounds(program, solver_count)
            })
    }) {
        tracing::debug!(target: "rumoca_eval_solve::refresh", reason = "invalid row", equation = row.equation_index(), source_node = row.source().node(), source_program = row.source().program(), target = row.target_index(), "causal certificate rejected");
        return false;
    }
    let mut matched_rows = IndexSet::new();
    let mut matched_targets = IndexSet::new();
    for projection_block in problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
    {
        let ([equation_index], [target_index]) = (
            projection_block.rows.as_slice(),
            projection_block.y_indices.as_slice(),
        ) else {
            tracing::debug!(target: "rumoca_eval_solve::refresh", reason = "non-singleton projection", "causal certificate rejected");
            return false;
        };
        if *target_index < state_count
            || *target_index >= solver_count
            || !matches!(implicit_row_targets.target_at(*equation_index),
                Some(solve::ScalarSlot::Y { index, .. }) if index == *target_index)
            || rows_by_equation
                .get(equation_index)
                .is_none_or(|row| row.target_index() != *target_index)
            || !matched_rows.insert(*equation_index)
            || !matched_targets.insert(*target_index)
        {
            tracing::debug!(target: "rumoca_eval_solve::refresh", reason = "projection mismatch", equation = *equation_index, target = *target_index, state_count, solver_count, mapped = rows_by_equation.get(equation_index).map(|row| row.target_index()), "causal certificate rejected");
            return false;
        }
    }
    let certified = matched_rows.len() == projection_count
        && matched_targets.len() == projection_count
        && rows_by_equation
            .keys()
            .all(|equation_index| matched_rows.contains(equation_index))
        && (state_count..solver_count).all(|index| matched_targets.contains(&index));
    if !certified {
        tracing::debug!(target: "rumoca_eval_solve::refresh", reason = "incomplete coverage", matched_rows = matched_rows.len(), matched_targets = matched_targets.len(), projection_count, "causal certificate rejected");
    }
    certified
}

fn derivative_row_dependencies(
    block: &solve::ScalarProgramBlock,
    state_count: usize,
) -> Result<IndexSet<usize>, EvalSolveError> {
    let mut deps = IndexSet::new();
    reserve_refresh_index_set_capacity(
        &mut deps,
        state_count.min(block.programs().len()),
        "derivative dependency set",
        first_block_span(block),
    )?;
    for row_idx in 0..state_count.min(block.programs().len()) {
        for index in row_all_y_dependencies(block, row_idx).filter(|index| *index >= state_count) {
            reserve_refresh_index_set_capacity(
                &mut deps,
                1,
                "derivative dependency set",
                first_block_span(block),
            )?;
            deps.insert(index);
        }
    }
    Ok(deps)
}

fn scalar_program_block_dependencies(
    block: &solve::ScalarProgramBlock,
    state_count: usize,
) -> Result<IndexSet<usize>, EvalSolveError> {
    let mut deps = IndexSet::new();
    reserve_refresh_index_set_capacity(
        &mut deps,
        block.programs().len(),
        "scalar block dependency set",
        first_block_span(block),
    )?;
    for row_idx in 0..block.programs().len() {
        for index in row_all_y_dependencies(block, row_idx).filter(|index| *index >= state_count) {
            reserve_refresh_index_set_capacity(
                &mut deps,
                1,
                "scalar block dependency set",
                first_block_span(block),
            )?;
            deps.insert(index);
        }
    }
    Ok(deps)
}

fn row_all_y_dependencies(
    block: &solve::ScalarProgramBlock,
    row_idx: usize,
) -> impl Iterator<Item = usize> + '_ {
    block
        .programs()
        .get(row_idx)
        .into_iter()
        .flat_map(|row| row_y_input_ranges(row).into_iter())
        .flatten()
}
