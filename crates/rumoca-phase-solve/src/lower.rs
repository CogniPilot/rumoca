// SPEC_0021 file-size exception - split plan: extract the lowering context struct with its register allocation and scope bookkeeping into lower/context.rs, leaving the phase entry points here; tracked as RDD2/GALEC cleanup debt (SPEC_0021 follow-up).
use std::cell::RefCell;
use std::collections::{BTreeSet, HashMap};

use rumoca_core::{ComprehensionScalarView, Span};
use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;
use rumoca_phase_structural::{self as structural, BltBlock, EquationRef, UnknownId};

use crate::LowerError;
use crate::layout::{LoweredLayout, StorageClass, lower_layout_with_call_arithmetic};

mod algebraic_family;
pub(crate) mod algorithm_block;
mod clipped_feedback;
mod matched_projection;
mod matching_rows;
use matched_projection::{MatchedBlockView, MatchedProjection};
use matching_rows::MatchingRows;
pub(crate) mod call_scoped_actions;
mod cartesian;
pub(crate) mod clock_ownership;
mod clocks;
mod continuous_rows;
mod continuous_tensor;
mod dae_faults;
use continuous_rows::{ContinuousRowIndex, index_continuous_rows};
mod events;
mod fmi_dae_mode;
mod implicit_derivative;
mod initial_discrete;
mod initial_given_states;
mod initial_parameters;
mod initial_pins;
mod initial_projection;
mod initialization;
#[cfg(test)]
mod program_compaction_tests;
mod residual_rows;
use residual_rows::ContinuousResidualRows;
mod scalar;
pub(crate) mod typed_functions;
use scalar::{
    AffineDerivativeRow, AffineDerivativeSystem, AffineDerivativeSystems, AffineDerivativeUnknown,
    AffineScalarDerivative, FunctionConditionalOwnerRegistry, ScalarCompiler, ScalarSelector,
    ScaledDerivativeProgram, integer_is_exact_binary64,
};

pub(crate) fn lower_solve_problem(
    prepared: structural::PreparedSystem<'_, '_>,
    overrides: &HashMap<String, f64>,
    primary: Option<&solve::SolveProblem>,
    profile: crate::RefreshProfile,
    call_arithmetic: solve::SolveArithmeticProfile,
) -> Result<
    (
        solve::SolveProblem,
        solve::SolvePureCallTable,
        Vec<crate::SolveLoweringWarning>,
    ),
    LowerError,
> {
    let structural::PreparedSystem {
        view,
        manifold,
        pins,
        structural,
        charts,
        ..
    } = prepared;
    if view.variable_count() == 0
        && view.continuous_owner_count() == 0
        && view.initialization_owner_count() == 0
        && view.discrete_value_owner_count() == 0
    {
        return Err(LowerError::unspanned_non_computable(
            "the model has no variables or equations to simulate",
        ));
    }
    let mut lowered = lower_layout_with_call_arithmetic(view, call_arithmetic)?;
    lowered.refresh_profile = profile;
    lowered.assertion_roots = crate::layout::AssertionRoots::of_product(
        profile,
        lowered.solve_layout.state_scalar_count(),
    );
    let clocks = clocks::lower_clocks(view, &lowered)?;
    let structural = structural_matching(view, &lowered, structural.as_ref())?;
    clocks::reject_clocked_continuous_feedback(view, &clocks, &structural)?;
    clocks::reject_cross_clock_coincident_cycle(view, &clocks, &structural)?;
    let derivatives = index_continuous_rows(
        view,
        &structural.rows,
        &structural.algebraic_blocks,
        &lowered,
    )?;
    let mut continuous = lower_continuous(view, &lowered, &structural, &derivatives, manifold)?;
    continuous.reduced_chart_set = lower_reduced_chart_set(charts, &lowered.solve_layout)?;
    let cartesian_pairs = cartesian::issue(&continuous, lowered.solve_layout.state_scalar_count());
    let mechanical_step = cartesian_pairs
        .as_ref()
        .and_then(|pairs| cartesian::mechanical(&continuous, pairs));
    let initialization = initialization::lower_initialization(
        view,
        &lowered,
        &derivatives,
        pins,
        manifold,
        overrides,
    )?;
    let (mut discrete, mut events, event_transactions, warnings) =
        events::lower_discrete_and_events(view, &lowered, &clocks, &continuous, &derivatives)?;
    discrete.event_transactions = call_scoped_actions::append_collected_actions(
        view,
        &lowered,
        &clocks,
        &discrete,
        &mut events,
        event_transactions,
    )?;
    let pure_calls = lowered.pure_calls.borrow_mut().finish();
    let mut problem = solve::SolveProblem {
        schema_version: solve::SOLVE_SCHEMA_VERSION,
        layout: lowered.layout,
        solve_layout: lowered.solve_layout,
        cartesian_pairs,
        mechanical_step,
        continuous,
        initialization,
        discrete,
        events,
        clocks: clocks.partition,
        // One arithmetic for the problem: its rows are evaluated in the
        // profile the compile request issued for its calls.
        row_arithmetic: pure_calls.arithmetic(),
    };
    solve::validate_problem_call_references(&problem, &pure_calls)?;
    crate::proven_tearing::retear_unproven_blocks(&mut problem).map_err(eval_error)?;
    clipped_feedback::reduce(
        view,
        &lowered.variables,
        &mut problem.continuous.implicit_rhs,
        &mut problem.continuous.algebraic_projection_plan,
        &mut problem.continuous.implicit_row_targets,
    )?;
    problem.continuous.refresh_owners =
        crate::continuous_refresh_owners(&mut problem, primary, &pure_calls, profile)
            .map_err(eval_error)?;
    solve::issue_native_assignment_schedule_with_calls(&mut problem, &pure_calls);
    solve::validate_problem_pure_call_sites(&problem, &pure_calls)?;
    Ok((problem, pure_calls, warnings))
}

fn eval_error(error: rumoca_eval_solve::EvalSolveError) -> LowerError {
    match error.source_span() {
        Some(span) => LowerError::contract(error.to_string(), span),
        None => LowerError::unspanned_non_computable(error.to_string()),
    }
}

struct StructuralMatching<'dae> {
    rows: MatchingRows<'dae>,
    algebraic_blocks: Vec<MatchedProjection<'dae>>,
    derivative_blocks: Vec<Vec<(usize, UnknownId<'dae>)>>,
    /// ES016 facts: blocks whose own unknowns a `noEvent` relation switches.
    unlocalizable_guards: Vec<structural::UnlocalizableGuard<'dae>>,
}

/// One explicitly materialized algebraic block's matched `(equation row, unknown)` pairs,
/// together with the greedy tearing of the coupled loop it came from. The
/// tearing's local indices address `matches` by position; a singleton or
/// partially matched block carries no tearing.
struct AlgebraicBlockMatch<'dae> {
    matches: Vec<(usize, UnknownId<'dae>)>,
    tearing: Option<structural::TearingResult>,
}

/// The fmi-ls-dae DAE mode of the primary `problem` lowered from `prepared`
/// for the scalar profile. Only an fmi-ls-dae export asks for it: the layout,
/// the matching and the row index are derived again from the same prepared
/// system, and the residual owners are compiled here, not with every model.
pub(crate) fn lower_fmi_dae_mode(
    prepared: structural::PreparedSystem<'_, '_>,
    problem: &solve::SolveProblem,
    call_arithmetic: solve::SolveArithmeticProfile,
) -> solve::fmi::FmiDaeModeOutcome {
    let structural::PreparedSystem {
        view,
        manifold,
        structural,
        ..
    } = prepared;
    let failed = |error: LowerError| solve::fmi::FmiDaeModeError::new(error.to_string());
    let profile = crate::RefreshProfile::Scalar;
    let mut lowered = lower_layout_with_call_arithmetic(view, call_arithmetic).map_err(failed)?;
    lowered.refresh_profile = profile;
    lowered.assertion_roots = crate::layout::AssertionRoots::of_product(
        profile,
        lowered.solve_layout.state_scalar_count(),
    );
    let structural = structural_matching(view, &lowered, structural.as_ref()).map_err(failed)?;
    let derivatives = index_continuous_rows(
        view,
        &structural.rows,
        &structural.algebraic_blocks,
        &lowered,
    )
    .map_err(failed)?;
    // What each state derivative reads, for the dependencies of the DAE mode.
    let derivative_reads =
        rumoca_eval_solve::to_scalar_program_block(&problem.continuous.derivative_rhs)
            .ok()
            .and_then(|block| solve::fmi::FmiDaeReads::of_block(&block));
    fmi_dae_mode::lower_fmi_dae_mode(view, &lowered, &structural.rows, &derivatives, manifold)
        .map(|mode| mode.with_derivative_reads(derivative_reads))
}

fn structural_matching<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    sorted: Option<&structural::SortedDae<'dae>>,
) -> Result<StructuralMatching<'dae>, LowerError> {
    let scalar_rows = continuous_scalar_row_count(view)?;
    let unknowns = view
        .variables()
        .filter(|(_, variable)| {
            matches!(
                variable.role(),
                dae::VariableRole::State | dae::VariableRole::Algebraic | dae::VariableRole::Output
            )
        })
        .map(|(_, variable)| variable.scalar_count())
        .sum::<usize>();
    if scalar_rows == 0 && unknowns == 0 {
        return Ok(StructuralMatching {
            rows: MatchingRows::default(),
            algebraic_blocks: Vec::new(),
            derivative_blocks: Vec::new(),
            unlocalizable_guards: Vec::new(),
        });
    }
    let sorted = sorted.expect("non-empty prepared DAE carries its structural analysis");
    let rows = MatchingRows::construct(view, layout, sorted)?;
    let algebraic_blocks = algebraic_projection_blocks(view, layout, &sorted.blocks, &rows)?;
    let derivative_blocks = implicit_derivative::derivative_blocks(&sorted.blocks, &rows);
    Ok(StructuralMatching {
        rows,
        algebraic_blocks,
        derivative_blocks,
        unlocalizable_guards: structural::unlocalizable_loop_guards(view, sorted),
    })
}

fn algebraic_projection_blocks<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    blocks: &[BltBlock<'dae>],
    rows: &MatchingRows<'dae>,
) -> Result<Vec<MatchedProjection<'dae>>, LowerError> {
    let mut algebraic_blocks = Vec::new();
    for block in blocks {
        match block {
            BltBlock::Scalar { equation, unknown }
                if matches!(unknown, UnknownId::Algebraic { .. }) =>
            {
                algebraic_blocks.push(MatchedProjection::Explicit(AlgebraicBlockMatch {
                    matches: vec![(equation.0, *unknown)],
                    tearing: None,
                }));
            }
            BltBlock::AlgebraicLoop {
                equations, tearing, ..
            } => {
                let algebraic = equations
                    .iter()
                    .filter_map(|equation| {
                        rows.get(&equation.0)
                            .filter(|unknown| matches!(unknown, UnknownId::Algebraic { .. }))
                            .map(|unknown| (equation.0, unknown))
                    })
                    .collect::<Vec<_>>();
                if !algebraic.is_empty() {
                    // The tearing addresses the full SCC by position. It is
                    // only applicable when every equation is an algebraic
                    // match, so the positions coincide with `algebraic`; a
                    // mixed loop drops it and falls back to the dense solve.
                    let tearing = tearing
                        .clone()
                        .filter(|_| algebraic.len() == equations.len());
                    algebraic_blocks.push(MatchedProjection::Explicit(AlgebraicBlockMatch {
                        matches: algebraic,
                        tearing,
                    }));
                }
            }
            BltBlock::StructuredScalar(family) => {
                append_structured_algebraic_blocks(
                    view,
                    layout,
                    family,
                    rows,
                    &mut algebraic_blocks,
                )?;
            }
            BltBlock::Scalar { .. } => {}
        }
    }
    Ok(algebraic_blocks)
}

/// Translate a structural tearing, whose local indices address the block's
/// matched pairs by position, into the solver-index space carried by the
/// projection plan. `rows[i]` and `y_indices[i]` are the residual row and
/// solver-Y unknown of local position `i`.
pub(crate) fn solve_block_tearing(
    tearing: &structural::TearingResult,
    rows: &[usize],
    y_indices: &[usize],
) -> solve::BlockTearing {
    solve::BlockTearing {
        tear_y_indices: tearing
            .tear_var_local_indices
            .iter()
            .map(|&local| y_indices[local])
            .collect(),
        residual_rows: tearing
            .residual_eq_local_indices
            .iter()
            .map(|&local| rows[local])
            .collect(),
        causal_steps: tearing
            .causal_sequence
            .iter()
            .map(|&(equation_local, variable_local)| solve::CausalStep {
                row: rows[equation_local],
                y_index: y_indices[variable_local],
                coefficient: solve::CausalCoefficient::Unproven,
            })
            .collect(),
    }
}

fn append_structured_algebraic_blocks<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    family: &rumoca_phase_structural::StructuredScalarBlock<'dae>,
    rows: &MatchingRows<'dae>,
    blocks: &mut Vec<MatchedProjection<'dae>>,
) -> Result<(), LowerError> {
    if let Some(family) = matched_projection::MatchedFamily::admit(view, layout, family)? {
        blocks.push(MatchedProjection::Family(family));
        return Ok(());
    }
    for row in family.scalar_rows() {
        let (EquationRef(equation), _) = row.map_err(|error| LowerError::Structural {
            reason: error.to_string(),
            span: error.source_span(),
        })?;
        let Some(unknown @ UnknownId::Algebraic { .. }) = rows.get(&equation) else {
            continue;
        };
        blocks.push(MatchedProjection::Explicit(AlgebraicBlockMatch {
            matches: vec![(equation, unknown)],
            tearing: None,
        }));
    }
    Ok(())
}

fn continuous_scalar_row_count(view: dae::DaeView<'_>) -> Result<usize, LowerError> {
    view.continuous_owners().try_fold(0usize, |count, owner| {
        let rows = match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => view
                .expression(equation.residual())
                .expect("branded residual expression resolves")
                .value_type()
                .scalar_count()
                .expect("checked expression scalar capacity"),
            dae::ContinuousOwnerView::Structured { family, .. } => family.scalar_rows() as usize,
        };
        count.checked_add(rows).ok_or_else(|| {
            LowerError::contract(
                "continuous scalar row count overflow",
                owner_provenance(owner).span(),
            )
        })
    })
}

/// One exact scalar projection of a checked DAE equation body.
///
/// The expression, row-major scalar, and optional structured domain point
/// travel together so incidence and emission consume the same source row.
#[derive(Clone)]
pub(super) struct ScalarRowSource<'dae> {
    pub(super) expression: dae::ExprId<'dae>,
    pub(super) scalar: usize,
    pub(super) domain_point: Option<(dae::DomainId<'dae>, Vec<i64>)>,
}

/// Everything a continuous row needs that does not vary from row to row.
#[derive(Clone, Copy)]
struct ContinuousContext<'borrow, 'dae> {
    view: dae::DaeView<'dae>,
    layout: &'borrow LoweredLayout<'dae>,
    matching: &'borrow MatchingRows<'dae>,
    projection_stages: &'borrow [MatchedProjection<'dae>],
    derivatives: &'borrow ContinuousRowIndex<'dae>,
    affine_derivatives: Option<&'borrow AffineDerivativeSystems<'dae>>,
    function_conditional_owners: &'borrow RefCell<FunctionConditionalOwnerRegistry<'dae>>,
}

/// The two row streams a continuous lowering fills.
#[derive(Default)]
struct ContinuousOutput {
    residual: ContinuousResidualRows,
    derivative: DerivativeRows,
}

/// Give an existing compact tensor derivative owner precedence over the
/// scalar affine-block fallback. This preserves the source matrix/vector ABI
/// instead of rediscovering the same system through per-scalar basis probes.
fn lower_implicit_tensor_derivative_owners<'dae>(
    context: ContinuousContext<'_, 'dae>,
    output: &mut DerivativeRows,
) -> Result<BTreeSet<usize>, LowerError> {
    let mut covered = BTreeSet::new();
    let mut first_row = 0usize;
    for owner in context.view.continuous_owners() {
        let rows = match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => {
                let residual = equation.residual();
                let rows = scalar_count(context.view, residual);
                if rows > 1
                    && let Some(group) = lower_implicit_tensor_derivative(
                        context.view,
                        context.layout,
                        context.matching,
                        first_row,
                        residual,
                        equation.provenance().span(),
                    )?
                {
                    let end = checked_ordinal_add(
                        first_row,
                        group.rows,
                        "implicit tensor derivative row ordinal overflow",
                        group.span,
                    )?;
                    covered.extend(first_row..end);
                    output.push_tensor(group);
                }
                rows
            }
            dae::ContinuousOwnerView::Structured { family, .. } => {
                let rows = family.scalar_rows() as usize;
                let group = match continuous_tensor::lower_explicit_tensor_derivative_family(
                    context, first_row, family,
                )? {
                    Some(group) => Some(group),
                    None if family.scalar_view() == ComprehensionScalarView::RowMajorProjection
                        && family.bodies().len() == 1 =>
                    {
                        let body = family
                            .bodies()
                            .get(0)
                            .expect("single checked family body resolves");
                        lower_implicit_tensor_derivative(
                            context.view,
                            context.layout,
                            context.matching,
                            first_row,
                            body,
                            family.provenance().span(),
                        )?
                    }
                    None => None,
                };
                if let Some(group) = group {
                    validate_structured_derivative_rows(&group, rows, family.provenance().span())?;
                    let end = checked_ordinal_add(
                        first_row,
                        rows,
                        "structured derivative row ordinal overflow",
                        family.provenance().span(),
                    )?;
                    covered.extend(first_row..end);
                    output.push_tensor(group);
                }
                rows
            }
        };
        first_row = checked_ordinal_add(
            first_row,
            rows,
            "continuous row ordinal overflow",
            owner_provenance(owner).span(),
        )?;
    }
    Ok(covered)
}

fn validate_structured_derivative_rows(
    group: &ImplicitTensorDerivative,
    expected_rows: usize,
    span: Span,
) -> Result<(), LowerError> {
    if group.rows != expected_rows {
        return Err(LowerError::contract(
            "structured derivative row count differs from its compact owner",
            span,
        ));
    }
    Ok(())
}

// SPEC_0021: Exception - top-level continuous phase entry point and owner dispatch.
#[allow(clippy::excessive_nesting, clippy::too_many_lines)]
fn lower_continuous<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    structural: &StructuralMatching<'dae>,
    derivatives: &ContinuousRowIndex<'dae>,
    manifold: &[dae::ExprId<'dae>],
) -> Result<solve::ContinuousSolveSystem, LowerError> {
    let function_conditional_owners = RefCell::new(FunctionConditionalOwnerRegistry::default());
    let context = ContinuousContext {
        view,
        layout,
        matching: &structural.rows,
        projection_stages: &structural.algebraic_blocks,
        derivatives,
        affine_derivatives: None,
        function_conditional_owners: &function_conditional_owners,
    };
    let mut output = ContinuousOutput::default();
    let mut covered_derivative_rows =
        lower_implicit_tensor_derivative_owners(context, &mut output.derivative)?;
    let (affine_derivative_rows, affine_derivatives) = implicit_derivative::lower_affine_blocks(
        context,
        &structural.derivative_blocks,
        &covered_derivative_rows,
        &mut output.derivative,
    )?;
    covered_derivative_rows.extend(affine_derivative_rows);
    let context = ContinuousContext {
        affine_derivatives: Some(&affine_derivatives),
        ..context
    };
    let mut row = 0usize;
    let owners = view.continuous_owners().collect::<Vec<_>>();
    let mut aggregate_calls = AggregateCallOwners::collect(context, &owners)?;
    let mut owner_index = 0usize;
    while owner_index < owners.len() {
        if aggregate_calls.is_lowered(owner_index) {
            row = checked_ordinal_add(
                row,
                aggregate_calls.rows(owner_index),
                "continuous row ordinal overflow",
                owner_provenance(owners[owner_index]).span(),
            )?;
            owner_index += 1;
            continue;
        }
        if let Some(group) = aggregate_calls.group(owner_index) {
            let reads_derivative = group
                .iter()
                .any(|candidate| aggregate_call_reads_derivative(view, candidate.call));
            if group.len() > 1 && structural.derivative_blocks.is_empty() && !reads_derivative {
                lower_continuous_aggregate_call_group(context, &mut output, &group)?;
                aggregate_calls.mark_lowered(owner_index);
                row = checked_ordinal_add(
                    row,
                    aggregate_calls.rows(owner_index),
                    "continuous row ordinal overflow",
                    owner_provenance(owners[owner_index]).span(),
                )?;
                owner_index += 1;
                continue;
            }
            aggregate_calls.decline(owner_index);
        }
        let owner = owners[owner_index];
        match owner {
            dae::ContinuousOwnerView::Residual { equation, .. } => {
                let count = scalar_count(view, equation.residual());
                let owner_rows = row..checked_ordinal_add(
                    row,
                    count,
                    "continuous row ordinal overflow",
                    equation.provenance().span(),
                )?;
                if owner_rows
                    .clone()
                    .all(|row| covered_derivative_rows.contains(&row))
                {
                    row = owner_rows.end;
                    owner_index += 1;
                    continue;
                }
                let partially_covered = owner_rows
                    .clone()
                    .any(|row| covered_derivative_rows.contains(&row));
                if !partially_covered
                    && structural.derivative_blocks.is_empty()
                    && count > 1
                    && lower_algebraic_scalar_outputs(
                        context,
                        &mut output,
                        row,
                        equation.residual(),
                        0..count,
                        (equation.provenance().span(), equation.occurrence()),
                    )?
                {
                    row = checked_ordinal_add(
                        row,
                        count,
                        "continuous row ordinal overflow",
                        equation.provenance().span(),
                    )?;
                    continue;
                }
                for scalar in 0..count {
                    if covered_derivative_rows.contains(&row) {
                        row += 1;
                        continue;
                    }
                    lower_continuous_row(
                        context,
                        &mut output,
                        row,
                        equation.residual(),
                        scalar,
                        None,
                        (equation.provenance().span(), equation.occurrence()),
                    )?;
                    row += 1;
                }
            }
            dae::ContinuousOwnerView::Structured { id, family } => {
                let count = family.scalar_rows() as usize;
                let mut owner_rows = row..checked_ordinal_add(
                    row,
                    count,
                    "continuous row ordinal overflow",
                    family.provenance().span(),
                )?;
                if owner_rows
                    .clone()
                    .all(|row| covered_derivative_rows.contains(&row))
                {
                    row = owner_rows.end;
                    owner_index += 1;
                    continue;
                }
                if owner_rows.any(|row| covered_derivative_rows.contains(&row)) {
                    return Err(LowerError::non_computable(
                        "affine derivative block covers only part of a structured equation owner",
                        family.provenance().span(),
                    ));
                }
                let end = owner_rows.end;
                // A family kept as one tensor node is lowered again as
                // scalar rows, into the refresh source alone.
                let mapped = algebraic_family::lower_algebraic_family_map(
                    context,
                    &mut output,
                    row,
                    id,
                    family,
                )?;
                let called = algebraic_family::lower_algebraic_family_call(
                    context,
                    &mut output,
                    row,
                    id,
                    family,
                )?;
                let family_end = if called {
                    end
                } else {
                    lower_continuous_family(context, &mut output, row, family)?
                };
                output
                    .residual
                    .end_source_node(family.provenance().span())?;
                row = if mapped { end } else { family_end };
            }
        }
        owner_index += 1;
    }
    let ContinuousOutput {
        residual,
        derivative,
    } = output;
    let (residual, implicit_rhs) = residual.into_compute_blocks()?;
    let (implicit_row_targets, algebraic_projection_plan) =
        lower_algebraic_projection(view, layout, structural, &implicit_rhs, &residual)?;
    let (manifold_residual, manifold_projection_plan) = lower_manifold(view, layout, manifold)?;
    Ok(solve::ContinuousSolveSystem {
        implicit_rhs,
        implicit_row_targets,
        algebraic_projection_plan,
        residual,
        manifold_residual,
        manifold_projection_plan,
        derivative_rhs: derivative.into_compute_block(
            layout.solve_layout.state_scalar_count(),
            first_model_span(view),
        )?,
        refresh_owners: solve::ContinuousRefreshOwners::default(),
        reduced_chart_set: solve::ReducedChartSet::default(),
        unlocalizable_guards: lower_unlocalizable_guards(layout, &structural.unlocalizable_guards)?,
    })
}

/// Each ES016 fact over its block's solver unknowns (SPEC_0044 ME-EVENT-008).
fn lower_unlocalizable_guards(
    layout: &LoweredLayout<'_>,
    guards: &[structural::UnlocalizableGuard<'_>],
) -> Result<Vec<solve::UnlocalizableGuard>, LowerError> {
    guards
        .iter()
        .map(|guard| {
            let mut y_indices = Vec::with_capacity(guard.unknowns.len());
            for unknown in &guard.unknowns {
                let UnknownId::Algebraic { variable, scalar } = unknown else {
                    continue;
                };
                if let solve::ScalarSlot::Y { index, .. } =
                    variable_scalar_slot(layout, variable.index(), *scalar as usize, guard.span)?
                {
                    y_indices.push(index);
                }
            }
            y_indices.sort_unstable();
            Ok(solve::UnlocalizableGuard {
                y_indices,
                relation: guard.relation.clone(),
                unknown_names: guard.unknown_names.clone(),
            })
        })
        .collect()
}

/// Rebind the reduced state-selection charts from finalized-DAE variable
/// ordinals onto solver-Y indices. Each chart coordinate is a reconstructed or
/// integrated source scalar of a reduced first-integral group, so it resolves to
/// solver state storage; a coordinate that does not is a construction fault.
fn lower_reduced_chart_set(
    charts: &[structural::PreparedReducedChart],
    solve_layout: &solve::SolveLayout,
) -> Result<solve::ReducedChartSet, LowerError> {
    let to_y = |coordinates: &[(u32, u32)]| {
        coordinates
            .iter()
            .map(|&(variable, scalar)| {
                match solve_layout.variable_scalar_slot(variable as usize, scalar as usize) {
                    Some(solve::ScalarSlot::Y { index, .. }) => Ok(index),
                    _ => Err(LowerError::unspanned_non_computable(
                        "reduced chart coordinate has no solver state slot",
                    )),
                }
            })
            .collect::<Result<Vec<_>, _>>()
    };
    let charts = charts
        .iter()
        .map(|chart| {
            Ok(solve::ReducedChart {
                independent_y_indices: to_y(&chart.independent)?,
                dependent_y_indices: to_y(&chart.dependent)?,
                trial_rcond: chart.trial_rcond,
                trial_singular_threshold: chart.trial_singular_threshold,
                // The primary basis and every partition-only chart carry no
                // separate plan; alternate plans are attached after lowering.
                plan: None,
            })
        })
        .collect::<Result<Vec<_>, LowerError>>()?;
    Ok(solve::ReducedChartSet {
        charts,
        exchanges: Vec::new(),
    })
}

fn aggregate_call_reads_derivative<'dae>(
    view: dae::DaeView<'dae>,
    call: dae::ExprId<'dae>,
) -> bool {
    expression_contains_derivative(view, aggregate_call_owner(view, call))
}

fn aggregate_call_owner<'dae>(
    view: dae::DaeView<'dae>,
    call: dae::ExprId<'dae>,
) -> dae::ExprId<'dae> {
    match view
        .expression(call)
        .expect("checked aggregate call resolves")
        .operation()
    {
        dae::ExpressionOperation::Call { owner, .. } => owner,
        _ => call,
    }
}

#[derive(Clone, Copy)]
struct ContinuousAggregateCallCandidate<'dae> {
    expression: dae::ExprId<'dae>,
    call: dae::ExprId<'dae>,
    first_row: usize,
    output_count: usize,
    occurrence: Option<rumoca_core::ComponentOccurrence>,
}

impl ContinuousAggregateCallCandidate<'_> {
    fn end_row(self) -> usize {
        self.first_row
            .checked_add(self.output_count)
            .expect("candidate construction proved its output ordinal")
    }
}

/// The owners whose residual is a projection of a pure aggregate call, grouped by
/// the call occurrence they project.
///
/// A call occurrence is one evaluation of its callee, so every owner that
/// projects it is lowered together into one program wherever the owners sit in
/// the system; lowering the projections separately would evaluate the callee
/// once per separated run.
struct AggregateCallOwners<'dae> {
    rows: Vec<usize>,
    candidates: Vec<Option<ContinuousAggregateCallCandidate<'dae>>>,
    by_call: HashMap<dae::ExprId<'dae>, Vec<usize>>,
    lowered: Vec<bool>,
    declined: std::collections::HashSet<dae::ExprId<'dae>>,
}

impl<'dae> AggregateCallOwners<'dae> {
    fn collect(
        context: ContinuousContext<'_, 'dae>,
        owners: &[dae::ContinuousOwnerView<'dae>],
    ) -> Result<Self, LowerError> {
        let mut rows = Vec::with_capacity(owners.len());
        let mut candidates = Vec::with_capacity(owners.len());
        let mut by_call: HashMap<dae::ExprId<'dae>, Vec<usize>> = HashMap::new();
        let mut first_row = 0usize;
        for (index, owner) in owners.iter().copied().enumerate() {
            let count = match owner {
                dae::ContinuousOwnerView::Residual { equation, .. } => {
                    scalar_count(context.view, equation.residual())
                }
                dae::ContinuousOwnerView::Structured { family, .. } => {
                    family.scalar_rows() as usize
                }
            };
            let candidate = continuous_aggregate_call_candidate(context, first_row, owner)?;
            if let Some(candidate) = candidate {
                by_call.entry(candidate.call).or_default().push(index);
            }
            candidates.push(candidate);
            rows.push(count);
            first_row = checked_ordinal_add(
                first_row,
                count,
                "continuous row ordinal overflow",
                owner_provenance(owner).span(),
            )?;
        }
        Ok(Self {
            lowered: vec![false; owners.len()],
            rows,
            candidates,
            by_call,
            declined: std::collections::HashSet::new(),
        })
    }

    fn rows(&self, owner: usize) -> usize {
        self.rows[owner]
    }

    fn is_lowered(&self, owner: usize) -> bool {
        self.lowered[owner]
    }

    /// Every owner projecting the call `owner` projects, when `owner` is one.
    fn group(&self, owner: usize) -> Option<Vec<ContinuousAggregateCallCandidate<'dae>>> {
        let call = self.candidates[owner]?.call;
        if self.declined.contains(&call) {
            return None;
        }
        Some(
            self.by_call[&call]
                .iter()
                .filter_map(|&index| self.candidates[index])
                .collect(),
        )
    }

    fn mark_lowered(&mut self, owner: usize) {
        if let Some(candidate) = self.candidates[owner] {
            for &index in &self.by_call[&candidate.call] {
                self.lowered[index] = true;
            }
        }
    }

    fn decline(&mut self, owner: usize) {
        if let Some(candidate) = self.candidates[owner] {
            self.declined.insert(candidate.call);
        }
    }
}

fn continuous_aggregate_call_candidate<'dae>(
    context: ContinuousContext<'_, 'dae>,
    first_row: usize,
    owner: dae::ContinuousOwnerView<'dae>,
) -> Result<Option<ContinuousAggregateCallCandidate<'dae>>, LowerError> {
    let (expression, output_count, occurrence) = match owner {
        dae::ContinuousOwnerView::Residual { equation, .. } => {
            let expression = equation.residual();
            (
                expression,
                scalar_count(context.view, expression),
                equation.occurrence(),
            )
        }
        dae::ContinuousOwnerView::Structured { family, .. }
            if family.scalar_view() == ComprehensionScalarView::RowMajorProjection
                && family.bodies().len() == 1 =>
        {
            let expression = family
                .bodies()
                .get(0)
                .expect("one checked structured-family body resolves");
            if context
                .view
                .expression(expression)
                .expect("checked structured-family expression resolves")
                .binder_domain()
                .is_some()
            {
                return Ok(None);
            }
            (expression, family.scalar_rows() as usize, None)
        }
        _ => return Ok(None),
    };
    let Some(call) = pure_aggregate_call_projection(context.view, expression) else {
        return Ok(None);
    };
    let end = first_row.checked_add(output_count).ok_or_else(|| {
        LowerError::contract(
            "continuous aggregate-call output ordinal overflow",
            context
                .view
                .expression(expression)
                .expect("checked candidate expression resolves")
                .provenance()
                .span(),
        )
    })?;
    if !context.matching.all_algebraic(first_row..end) {
        return Ok(None);
    }
    Ok(Some(ContinuousAggregateCallCandidate {
        expression,
        call,
        first_row,
        output_count,
        occurrence,
    }))
}

fn pure_aggregate_call_projection<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
) -> Option<dae::ExprId<'dae>> {
    let dae::ExpressionOperation::Binary {
        operator: dae::BinaryOperator::Subtract,
        lhs,
        rhs,
    } = view.expression(residual)?.operation()
    else {
        return None;
    };
    if !algebraic_projection_target(view, lhs) {
        return None;
    }
    scalar::multi_output_conditional::aggregate_projection_root(view, rhs)
}

/// The issued pure call occurrence behind a direct result or a field/index
/// projection. Tuple result nodes retain their common construction-issued owner.
pub(super) fn pure_call_projection_root<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> Option<dae::ExprId<'dae>> {
    let mut projection = expression;
    loop {
        match view.expression(projection)?.operation() {
            dae::ExpressionOperation::Field { base, .. }
            | dae::ExpressionOperation::Index { base, .. } => {
                projection = base;
            }
            dae::ExpressionOperation::Call {
                function, owner, ..
            } if view
                .function(function)?
                .external()
                .is_none_or(|external| external.purity().is_pure()) =>
            {
                return Some(owner);
            }
            _ => return None,
        }
    }
}

fn algebraic_projection_target<'dae>(
    view: dae::DaeView<'dae>,
    mut expression: dae::ExprId<'dae>,
) -> bool {
    loop {
        match view.expression(expression).map(|node| node.operation()) {
            Some(dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(_))) => {
                return true;
            }
            Some(dae::ExpressionOperation::Index { base, .. }) => expression = base,
            _ => return false,
        }
    }
}

fn lower_continuous_aggregate_call_group<'borrow, 'dae>(
    context: ContinuousContext<'borrow, 'dae>,
    output: &mut ContinuousOutput,
    group: &[ContinuousAggregateCallCandidate<'dae>],
) -> Result<(), LowerError> {
    let first = group
        .first()
        .expect("caller forms only nonempty aggregate-call groups");
    debug_assert!(group.iter().all(|candidate| candidate.call == first.call));
    let program = ScalarCompiler::new(context.view, context.layout, None)
        .with_function_conditional_owners(context.function_conditional_owners)
        .with_derivative_definitions(context.derivatives)
        .aggregate_program(group.iter().map(|candidate| candidate.expression))
        .map_err(|error| {
            LowerError::non_computable(
                format!(
                    "aggregate algebraic call group beginning at row {} cannot resolve its derivative reads: {error}",
                    first.first_row
                ),
                context
                    .view
                    .expression(first.call)
                    .expect("checked aggregate call resolves")
                    .provenance()
                    .span(),
            )
        })?;
    let outputs = group
        .iter()
        .flat_map(|candidate| candidate.first_row..candidate.end_row());
    let span = context
        .view
        .expression(first.call)
        .expect("checked aggregate call resolves")
        .provenance()
        .span();
    output.residual.push_outputs(program, span, outputs);
    output.residual.tag_last(shared_occurrence(
        group.iter().map(|candidate| candidate.occurrence),
    ));
    Ok(())
}

/// The occurrence one program serving several owners names: the owners' common
/// occurrence (e.g. every receiver of one tuple call), or none when any owner
/// has none or two owners differ.
fn shared_occurrence(
    occurrences: impl IntoIterator<Item = Option<rumoca_core::ComponentOccurrence>>,
) -> Option<rumoca_core::ComponentOccurrence> {
    let mut occurrences = occurrences.into_iter();
    let first = occurrences.next()??;
    occurrences
        .all(|occurrence| occurrence == Some(first))
        .then_some(first)
}

fn lower_algebraic_projection<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    structural: &StructuralMatching<'dae>,
    source: &solve::ComputeBlock,
    residual: &solve::ComputeBlock,
) -> Result<(solve::ImplicitRowTargets, solve::AlgebraicProjectionPlan), LowerError> {
    let mut covered = solve::IndexIntervals::default();
    let mut stages = Vec::new();
    for matched in &structural.algebraic_blocks {
        if let MatchedProjection::Family(family) = matched
            && let Some(run) = family.full_declaration_row_run(view, layout)?
            && let Some(selector) = solve::ProjectionStage::source_for_row_run(source, run.rows())
                .map_err(|error| {
                LowerError::contract(error.to_string(), first_model_span(view))
            })?
        {
            let (declaration, storage) = run.declaration_storage();
            let stage = solve::ProjectionStage::SingletonDeclarationRun {
                source: selector,
                first_row: run.rows().start,
                declaration,
                storage,
            };
            // Source shape, placement, and layout are already producer-checked.
            // An unsupported ranged isolator retains the original scalar boundary.
            if stage
                .checked_native_run(source, &layout.solve_layout, &layout.layout)
                .is_ok()
            {
                let targets = solve::IndexIntervals::range(run.y_range().start, run.y_range().end);
                extend_projection_coverage(view, &mut covered, &targets)?;
                stages.push(stage);
                continue;
            }
        }
        if let MatchedProjection::Family(family) = matched
            && let Some(stage) = family.affine_projection_run(view, layout, residual)?
            && let solve::ProjectionStage::SingletonAffineRun { target, .. } = &stage
        {
            extend_projection_coverage(view, &mut covered, &target.target_indices())?;
            stages.push(stage);
            continue;
        }
        matched.visit_scalar_blocks(|block| {
            stages.push(solve::ProjectionStage::Explicit(
                materialize_projection_block(view, layout, block, &mut covered)?,
            ));
            Ok(())
        })?;
    }
    let required = solve::IndexIntervals::range(
        layout.solve_layout.state_scalar_count(),
        layout.solve_layout.solver_scalar_count(),
    );
    if covered != required {
        return Err(LowerError::non_computable(
            "BLT proof omitted or exceeded algebraic Solve storage",
            first_model_span(view),
        ));
    }
    let blocks = solve::ProjectionBlocks::from_stages(stages)
        .map_err(|error| LowerError::contract(error.to_string(), first_model_span(view)))?;
    let targets = solve::ImplicitRowTargets::from_projection(&blocks);
    Ok((targets, solve::AlgebraicProjectionPlan { blocks }))
}

fn extend_projection_coverage(
    view: dae::DaeView<'_>,
    covered: &mut solve::IndexIntervals,
    targets: &solve::IndexIntervals,
) -> Result<(), LowerError> {
    if !covered.intersection(targets).is_empty() {
        return Err(LowerError::contract(
            "two projection stages matched the same algebraic target",
            first_model_span(view),
        ));
    }
    *covered = covered.union(targets);
    Ok(())
}

fn materialize_projection_block<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    block: MatchedBlockView<'_, 'dae>,
    covered: &mut solve::IndexIntervals,
) -> Result<solve::AlgebraicProjectionBlock, LowerError> {
    let mut rows = Vec::with_capacity(block.match_count());
    let mut indices = Vec::with_capacity(block.match_count());
    block.visit_matches(|row, unknown| {
        let UnknownId::Algebraic { variable, scalar } = unknown else {
            unreachable!("structural algebraic block contains only algebraics")
        };
        let solve::ScalarSlot::Y { index, .. } = variable_scalar_slot(
            layout,
            variable.index(),
            scalar as usize,
            first_model_span(view),
        )?
        else {
            unreachable!("algebraic declarations are Y slots")
        };
        if covered.contains(index) {
            return Err(LowerError::contract(
                "two projection rows matched the same algebraic target",
                first_model_span(view),
            ));
        }
        covered.insert(index);
        rows.push(row);
        indices.push(index);
        Ok(())
    })?;
    let tearing = block
        .tearing()
        .map(|tearing| solve_block_tearing(tearing, &rows, &indices));
    Ok(solve::AlgebraicProjectionBlock {
        rows,
        y_indices: indices,
        tearing,
        alternate_charts: Vec::new(),
    })
}

fn lower_manifold<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    expressions: &[dae::ExprId<'dae>],
) -> Result<(solve::ComputeBlock, solve::AlgebraicProjectionPlan), LowerError> {
    let mut residuals = ScalarRows::default();
    let mut row_states = Vec::new();
    let mut projection_cache = rumoca_eval_dae::ScalarCoordinateProjectionCache::default();
    for expression in expressions.iter().copied() {
        let node = view
            .expression(expression)
            .expect("prepared manifold expression resolves");
        let scalar_count = node
            .value_type()
            .scalar_count()
            .expect("final DAE manifold type has a checked scalar capacity");
        for scalar in 0..scalar_count {
            let row = row_states.len();
            let program = ScalarCompiler::new(view, layout, None).program(expression, scalar)?;
            residuals.push(program, node.provenance().span(), row);
            row_states.push(manifold_state_slots(
                view,
                layout,
                expression,
                scalar,
                &mut projection_cache,
            )?);
        }
    }
    let plan = manifold_projection_plan(row_states, first_model_span(view))?;
    Ok((residuals.into_compute_block()?, plan))
}

fn manifold_state_slots<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    expression: dae::ExprId<'dae>,
    scalar: usize,
    projection_cache: &mut rumoca_eval_dae::ScalarCoordinateProjectionCache<'dae>,
) -> Result<BTreeSet<usize>, LowerError> {
    let mut states = BTreeSet::new();
    let mut failure = None;
    rumoca_eval_dae::for_each_scalar_coordinate_cached(
        view,
        expression,
        scalar,
        None,
        projection_cache,
        |coordinate, coordinate_scalar| match coordinate {
            dae::CoordinateView::State(state) => {
                if let Err(error) = append_manifold_state_slot(
                    layout,
                    state,
                    coordinate_scalar,
                    view.expression(expression)
                        .expect("manifold expression resolves")
                        .provenance()
                        .span(),
                    &mut states,
                ) {
                    failure = Some(error);
                }
            }
            dae::CoordinateView::Algebraic(_) | dae::CoordinateView::Derivative(_) => {
                failure = Some(LowerError::non_computable(
                    "retained manifold depends on an algebraic or derivative coordinate",
                    view.expression(expression)
                        .expect("manifold expression resolves")
                        .provenance()
                        .span(),
                ));
            }
            _ => {}
        },
    )
    .map_err(|error| {
        let span = match &error {
            rumoca_eval_dae::ProjectionError::ScalarOutOfBounds { span, .. }
            | rumoca_eval_dae::ProjectionError::DynamicSubscript { span }
            | rumoca_eval_dae::ProjectionError::IndexOutOfBounds { span, .. }
            | rumoca_eval_dae::ProjectionError::IntegerOverflow { span }
            | rumoca_eval_dae::ProjectionError::FunctionRecursion { span }
            | rumoca_eval_dae::ProjectionError::UnsupportedRecordOperation { span, .. }
            | rumoca_eval_dae::ProjectionError::ExternalFunction { span, .. } => *span,
        };
        LowerError::non_computable(error.to_string(), span)
    })?;
    match failure {
        Some(error) => Err(error),
        None if states.is_empty() => Err(LowerError::non_computable(
            "retained manifold has no state dependence",
            view.expression(expression)
                .expect("manifold expression resolves")
                .provenance()
                .span(),
        )),
        None => Ok(states),
    }
}

fn append_manifold_state_slot(
    layout: &LoweredLayout<'_>,
    state: dae::StateId<'_>,
    scalar: usize,
    span: Span,
    states: &mut BTreeSet<usize>,
) -> Result<(), LowerError> {
    let solve::ScalarSlot::Y { index, .. } =
        variable_scalar_slot(layout, state.index(), scalar, span)?
    else {
        unreachable!("state declarations are Y slots")
    };
    states.insert(index);
    Ok(())
}

fn manifold_projection_plan(
    row_states: Vec<BTreeSet<usize>>,
    span: Span,
) -> Result<solve::AlgebraicProjectionPlan, LowerError> {
    let mut components = Vec::<(Vec<usize>, BTreeSet<usize>)>::new();
    for (row, states) in row_states.into_iter().enumerate() {
        let mut rows = vec![row];
        let mut states = states;
        let mut component = 0;
        while component < components.len() {
            if components[component].1.is_disjoint(&states) {
                component += 1;
                continue;
            }
            let (merged_rows, merged_states) = components.remove(component);
            rows.extend(merged_rows);
            states.extend(merged_states);
        }
        components.push((rows, states));
    }
    let mut blocks = Vec::with_capacity(components.len());
    for (mut rows, states) in components {
        rows.sort_unstable();
        if states.len() < rows.len() {
            return Err(LowerError::non_computable(
                "retained manifold has fewer state coordinates than residual rows",
                span,
            ));
        }
        blocks.push(solve::AlgebraicProjectionBlock {
            rows,
            y_indices: states.into_iter().collect(),
            tearing: None,
            alternate_charts: Vec::new(),
        });
    }
    Ok(solve::AlgebraicProjectionPlan {
        blocks: blocks.into(),
    })
}

fn lower_continuous_family<'dae>(
    context: ContinuousContext<'_, 'dae>,
    output: &mut ContinuousOutput,
    mut row: usize,
    family: dae::StructuredFamilyView<'dae>,
) -> Result<usize, LowerError> {
    let view = context.view;
    let domain = view
        .domain(family.domain())
        .expect("checked family domain resolves");
    if let Some(group) =
        continuous_tensor::lower_explicit_tensor_derivative_family(context, row, family)?
    {
        row = checked_ordinal_add(
            row,
            group.rows,
            "continuous row ordinal overflow",
            family.provenance().span(),
        )?;
        output.derivative.push_tensor(group);
        return Ok(row);
    }
    if family.scalar_view() == ComprehensionScalarView::RowMajorProjection
        && family.bodies().len() == 1
    {
        let body = family
            .bodies()
            .get(0)
            .expect("single checked family body resolves");
        if let Some(group) = lower_implicit_tensor_derivative(
            view,
            context.layout,
            context.matching,
            row,
            body,
            family.provenance().span(),
        )? {
            if group.rows != family.scalar_rows() as usize {
                return Err(LowerError::contract(
                    "array-equation projection row count differs from its implicit state system",
                    family.provenance().span(),
                ));
            }
            row = row.checked_add(group.rows).ok_or_else(|| {
                LowerError::contract(
                    "continuous row ordinal overflow",
                    family.provenance().span(),
                )
            })?;
            output.derivative.push_tensor(group);
            return Ok(row);
        }
        if view
            .expression(body)
            .expect("checked family body resolves")
            .binder_domain()
            .is_none()
        {
            let scalars = (0..domain.scalar_count() as usize)
                .map(|point| {
                    family
                        .scalar_view()
                        .body_scalar(point, domain.extents())
                        .expect("checked family view projects its domain point")
                })
                .collect::<Vec<_>>();
            if lower_derivative_scalar_outputs(
                context,
                output,
                row,
                body,
                &scalars,
                family.provenance().span(),
            )? || lower_algebraic_scalar_outputs(
                context,
                output,
                row,
                body,
                scalars,
                (family.provenance().span(), None),
            )? {
                return checked_ordinal_add(
                    row,
                    domain.scalar_count() as usize,
                    "continuous row ordinal overflow",
                    family.provenance().span(),
                );
            }
        }
    }
    for point in 0..domain.scalar_count() as usize {
        let values = domain
            .structured()
            .index_tuple_at(point)
            .expect("checked domain remains valid")
            .expect("checked point ordinal is in range");
        row = lower_continuous_family_point(context, output, row, family, point, &values)?;
    }
    Ok(row)
}

fn lower_derivative_scalar_outputs<'dae>(
    context: ContinuousContext<'_, 'dae>,
    output: &mut ContinuousOutput,
    first_row: usize,
    expression: dae::ExprId<'dae>,
    scalars: &[usize],
    span: Span,
) -> Result<bool, LowerError> {
    let mut expressions = Vec::with_capacity(scalars.len());
    let mut targets = Vec::with_capacity(scalars.len());
    for (offset, &scalar) in scalars.iter().enumerate() {
        let row = first_row
            .checked_add(offset)
            .ok_or_else(|| LowerError::contract("continuous row ordinal overflow", span))?;
        let Some(UnknownId::Derivative {
            state,
            scalar: target,
        }) = context.matching.get(&row)
        else {
            return Ok(false);
        };
        let DerivativeRhs::Explicit { expression, scalar } = derivative_rhs(
            context.view,
            expression,
            scalar,
            None,
            state,
            target as usize,
        )?
        else {
            return Ok(false);
        };
        expressions.push((expression, scalar));
        let solve::ScalarSlot::Y { index, .. } =
            variable_scalar_slot(context.layout, state.index(), target as usize, span)?
        else {
            unreachable!("state declarations are Y slots")
        };
        targets.push(index);
    }
    if targets
        .windows(2)
        .any(|pair| pair[0].checked_add(1) != Some(pair[1]))
    {
        return Ok(false);
    }
    let complete_expression = expressions
        .first()
        .map(|&(expression, _)| expression)
        .filter(|&expression| {
            expressions.len() == scalar_count(context.view, expression)
                && expressions
                    .iter()
                    .enumerate()
                    .all(|(scalar, &(candidate, candidate_scalar))| {
                        candidate == expression && candidate_scalar == scalar
                    })
        });
    let compiler = ScalarCompiler::new(context.view, context.layout, None)
        .with_function_conditional_owners(context.function_conditional_owners)
        .with_derivative_definitions(context.derivatives);
    let program = if let Some(expression) = complete_expression {
        compiler.aggregate_program([expression])?
    } else {
        compiler.program_outputs(expressions)?
    };
    output.derivative.push_outputs(program, span, targets);
    Ok(true)
}

fn lower_algebraic_scalar_outputs<'dae>(
    context: ContinuousContext<'_, 'dae>,
    output: &mut ContinuousOutput,
    first_row: usize,
    expression: dae::ExprId<'dae>,
    scalars: impl IntoIterator<Item = usize>,
    (span, occurrence): (Span, Option<rumoca_core::ComponentOccurrence>),
) -> Result<bool, LowerError> {
    let scalars = scalars.into_iter().collect::<Vec<_>>();
    let mut rows = Vec::with_capacity(scalars.len());
    for offset in 0..scalars.len() {
        let row = first_row
            .checked_add(offset)
            .ok_or_else(|| LowerError::contract("continuous row ordinal overflow", span))?;
        let Some(UnknownId::Algebraic { .. }) = context.matching.get(&row) else {
            return Ok(false);
        };
        rows.push(row);
    }
    let compiler = ScalarCompiler::new(context.view, context.layout, None)
        .with_function_conditional_owners(context.function_conditional_owners)
        .with_derivative_definitions(context.derivatives);
    let aggregate = scalars.len() == scalar_count(context.view, expression)
        && scalars.iter().copied().eq(0..scalars.len());
    let program = if aggregate {
        compiler.aggregate_program([expression])
    } else {
        compiler.program_outputs(scalars.into_iter().map(|scalar| (expression, scalar)))
    };
    let program = match program {
        Ok(program) => program,
        Err(LowerError::NonComputable { .. } | LowerError::Unsupported { .. }) => {
            return Ok(false);
        }
        Err(error) => return Err(error),
    };
    output.residual.push_outputs(program, span, rows);
    output.residual.tag_last(occurrence);
    Ok(true)
}

fn lower_continuous_family_point<'dae>(
    context: ContinuousContext<'_, 'dae>,
    output: &mut ContinuousOutput,
    mut row: usize,
    family: dae::StructuredFamilyView<'dae>,
    point: usize,
    values: &[i64],
) -> Result<usize, LowerError> {
    let domain = context
        .view
        .domain(family.domain())
        .expect("checked family domain resolves");
    for body in family.bodies().iter() {
        let scalar = family
            .scalar_view()
            .body_scalar(point, domain.extents())
            .expect("checked family view projects its domain point");
        lower_continuous_row(
            context,
            output,
            row,
            body,
            scalar,
            Some((family.domain(), values)),
            (family.provenance().span(), None),
        )?;
        row += 1;
    }
    Ok(row)
}

fn lower_continuous_row<'dae>(
    context: ContinuousContext<'_, 'dae>,
    output: &mut ContinuousOutput,
    row: usize,
    expression: dae::ExprId<'dae>,
    scalar: usize,
    domain_point: Option<(dae::DomainId<'dae>, &[i64])>,
    (span, occurrence): (Span, Option<rumoca_core::ComponentOccurrence>),
) -> Result<(), LowerError> {
    let ContinuousContext {
        view,
        layout,
        matching,
        derivatives,
        affine_derivatives,
        function_conditional_owners,
        ..
    } = context;
    let unknown = matching.get(&row).ok_or_else(|| {
        LowerError::non_computable("structural proof omitted a continuous row", span)
    })?;
    match unknown {
        UnknownId::Derivative {
            state,
            scalar: target,
        } => {
            let rhs = derivative_rhs(
                view,
                expression,
                scalar,
                domain_point,
                state,
                target as usize,
            )?;
            let program = match rhs {
                DerivativeRhs::Affine(proof) => ScalarCompiler::new(view, layout, domain_point)
                    .with_function_conditional_owners(function_conditional_owners)
                    .with_derivative_definitions(derivatives)
                    .affine_derivative_program(&proof)?,
                DerivativeRhs::Explicit { expression, scalar } => {
                    ScalarCompiler::new(view, layout, domain_point)
                        .with_function_conditional_owners(function_conditional_owners)
                        .with_derivative_definitions(derivatives)
                        .program(expression, scalar)?
                }
                DerivativeRhs::Scaled {
                    numerator,
                    numerator_scalar,
                    coefficient,
                    coefficient_scalar,
                    span,
                } => ScalarCompiler::new(view, layout, domain_point)
                    .with_function_conditional_owners(function_conditional_owners)
                    .with_derivative_definitions(derivatives)
                    .scaled_derivative_program(ScaledDerivativeProgram {
                        numerator,
                        numerator_scalar,
                        coefficient,
                        coefficient_scalar,
                        negate: false,
                        span,
                    })?,
            };
            let target = variable_scalar_slot(layout, state.index(), target as usize, span)?;
            let solve::ScalarSlot::Y { index, .. } = target else {
                unreachable!("state declarations are Y slots")
            };
            output
                .derivative
                .push_scalar(program, (span, occurrence), index);
        }
        UnknownId::Algebraic { .. } => {
            // An algebraic row may read a derivative another row defines; give
            // this compiler the index that resolves it to that definition.
            let program = ScalarCompiler::new(view, layout, domain_point)
                .with_function_conditional_owners(function_conditional_owners)
                .with_derivative_definitions(derivatives)
                .with_affine_derivative_systems(
                    affine_derivatives.expect("continuous context owns affine systems"),
                )
                .program(expression, scalar)
                .map_err(|error| match error {
                    LowerError::Unsupported { .. } => error,
                    error => LowerError::non_computable(
                        format!("continuous algebraic row {row} cannot resolve its derivative reads: {error}"),
                        span,
                    ),
                })?;
            output
                .residual
                .push_component(program, span, occurrence, row);
        }
        UnknownId::Solver(_) | UnknownId::Unmatched { .. } => {
            return Err(LowerError::non_computable(
                "DAE structural matching returned a non-DAE unknown",
                span,
            ));
        }
    }
    Ok(())
}

struct ImplicitTensorDerivative {
    node: solve::ComputeNode,
    output_start: usize,
    rows: usize,
    span: Span,
}

impl ImplicitTensorDerivative {
    /// The derivative slots this node writes: the image of its affine output
    /// map, or the contiguous run of a dense node.
    fn outputs(&self) -> Result<Vec<usize>, LowerError> {
        match &self.node {
            solve::ComputeNode::Map {
                domain, output_map, ..
            }
            | solve::ComputeNode::AffineStencil {
                domain, output_map, ..
            } => output_map.output_indices(domain).map_err(|_| {
                LowerError::contract("structured derivative output map overflow", self.span)
            }),
            _ => {
                let end = checked_ordinal_add(
                    self.output_start,
                    self.rows,
                    "derivative output ordinal overflow",
                    self.span,
                )?;
                Ok((self.output_start..end).collect())
            }
        }
    }
}

struct ImplicitTensorForm<'dae> {
    matrix: dae::ExprId<'dae>,
    rhs: dae::ExprId<'dae>,
    state: dae::StateId<'dae>,
    rows: usize,
}

fn lower_implicit_tensor_derivative<'dae>(
    view: dae::DaeView<'dae>,
    layout: &LoweredLayout<'dae>,
    matching: &MatchingRows<'dae>,
    first_row: usize,
    residual: dae::ExprId<'dae>,
    span: Span,
) -> Result<Option<ImplicitTensorDerivative>, LowerError> {
    let Some(form) = recognize_implicit_tensor(view, residual)? else {
        return Ok(None);
    };
    if expression_contains_derivative(view, form.matrix)
        || expression_contains_derivative(view, form.rhs)
    {
        return Err(LowerError::non_computable(
            "implicit linear state system has derivative-dependent coefficients or right-hand side",
            span,
        ));
    }
    validate_implicit_tensor_matching(matching, first_row, form.state, form.rows, span)?;
    let output_start = contiguous_state_output(layout, form.state, form.rows, span)?;
    let (matrix_start, rhs_start, next_reg, setup_ops) =
        ScalarCompiler::new(view, layout, None).packed_pair(form.matrix, form.rhs)?;
    let provenance =
        solve::PatternProvenance::derived(solve::PatternDerivation::ConservativeFull, span)
            .map_err(|error| LowerError::non_computable(error.to_string(), span))?;
    let matrix_pattern = solve::StructuralPattern::full(form.rows, form.rows, provenance)
        .map_err(|error| LowerError::non_computable(error.to_string(), span))?;
    Ok(Some(ImplicitTensorDerivative {
        node: solve::ComputeNode::LinSolve {
            setup_ops,
            matrix_start,
            rhs_start,
            n: form.rows,
            next_reg,
            matrix_pattern,
            metadata: solve::TensorNodeMetadata::default(),
            span,
        },
        output_start,
        rows: form.rows,
        span,
    }))
}

fn recognize_implicit_tensor<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
) -> Result<Option<ImplicitTensorForm<'dae>>, LowerError> {
    let residual_node = view
        .expression(residual)
        .expect("branded residual expression resolves");
    let dae::ExpressionOperation::Binary { operator, lhs, rhs } = residual_node.operation() else {
        return Ok(None);
    };
    if operator != dae::BinaryOperator::Subtract {
        return Ok(None);
    }
    let lhs_node = view
        .expression(lhs)
        .expect("branded residual operand resolves");
    let dae::ExpressionOperation::Binary {
        operator,
        lhs: matrix,
        rhs: derivative,
    } = lhs_node.operation()
    else {
        return Ok(None);
    };
    if operator != dae::BinaryOperator::Multiply {
        return Ok(None);
    }
    let matrix_dimensions = view
        .expression(matrix)
        .expect("branded matrix expression resolves")
        .value_type()
        .dimensions();
    let derivative_dimensions = view
        .expression(derivative)
        .expect("branded derivative expression resolves")
        .value_type()
        .dimensions();
    let rhs_dimensions = view
        .expression(rhs)
        .expect("branded right-hand expression resolves")
        .value_type()
        .dimensions();
    let ([rows, columns], [derivative_count], [rhs_count]) =
        (matrix_dimensions, derivative_dimensions, rhs_dimensions)
    else {
        return Ok(None);
    };
    if rows != columns || columns != derivative_count || rows != rhs_count || *rows == 0 {
        return Ok(None);
    }
    let rows = *rows as usize;
    let selector = ScalarSelector::new(view, None);
    let Some((dae::CoordinateView::Derivative(state), 0)) = selector.coordinate(derivative, 0)?
    else {
        return Ok(None);
    };
    for scalar in 1..rows {
        if !matches!(
            selector.coordinate(derivative, scalar)?,
            Some((dae::CoordinateView::Derivative(found), found_scalar))
                if found == state && found_scalar == scalar
        ) {
            return Ok(None);
        }
    }
    Ok(Some(ImplicitTensorForm {
        matrix,
        rhs,
        state,
        rows,
    }))
}

fn validate_implicit_tensor_matching<'dae>(
    matching: &MatchingRows<'dae>,
    first_row: usize,
    state: dae::StateId<'dae>,
    rows: usize,
    span: Span,
) -> Result<(), LowerError> {
    let mut matched_scalars = vec![false; rows];
    for offset in 0..rows {
        let row = first_row
            .checked_add(offset)
            .ok_or_else(|| LowerError::contract("continuous row ordinal overflow", span))?;
        let Some(UnknownId::Derivative {
            state: found,
            scalar,
        }) = matching.get(&row)
        else {
            return Err(LowerError::non_computable(
                "implicit linear state system has a row not matched to a derivative",
                span,
            ));
        };
        let scalar = scalar as usize;
        if found != state || scalar >= rows || std::mem::replace(&mut matched_scalars[scalar], true)
        {
            return Err(LowerError::non_computable(
                "implicit linear state system does not match each derivative component exactly once",
                span,
            ));
        }
    }
    Ok(())
}

fn contiguous_state_output<'dae>(
    layout: &LoweredLayout<'dae>,
    state: dae::StateId<'dae>,
    rows: usize,
    span: Span,
) -> Result<usize, LowerError> {
    let output_start = match variable_scalar_slot(layout, state.index(), 0, span)? {
        solve::ScalarSlot::Y { index, .. } => index,
        _ => unreachable!("state declarations are Y slots"),
    };
    for scalar in 1..rows {
        let slot = variable_scalar_slot(layout, state.index(), scalar, span)?;
        let expected = output_start
            .checked_add(scalar)
            .ok_or_else(|| LowerError::contract("implicit derivative slot overflow", span))?;
        if !matches!(
            slot,
            solve::ScalarSlot::Y { index, .. } if index == expected
        ) {
            return Err(LowerError::contract(
                "implicit derivative vector does not occupy contiguous Solve state slots",
                span,
            ));
        }
    }
    Ok(output_start)
}

fn expression_contains_derivative<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
) -> bool {
    expression_contains_derivative_where(view, expression, |_| true)
}

/// Whether `expression` reads the derivative of `state` (any scalar).
fn expression_contains_state_derivative<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    state: dae::StateId<'dae>,
) -> bool {
    expression_contains_derivative_where(view, expression, |found| found == state)
}

fn expression_contains_derivative_where<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    matches: impl Fn(dae::StateId<'dae>) -> bool,
) -> bool {
    dae::expr_contains_der_of_any(view, expression, matches)
}

enum DerivativeRhs<'dae> {
    Affine(AffineScalarDerivative<'dae>),
    Explicit {
        expression: dae::ExprId<'dae>,
        scalar: usize,
    },
    Scaled {
        numerator: dae::ExprId<'dae>,
        numerator_scalar: usize,
        coefficient: dae::ExprId<'dae>,
        coefficient_scalar: usize,
        span: Span,
    },
}

fn derivative_rhs<'dae>(
    view: dae::DaeView<'dae>,
    residual: dae::ExprId<'dae>,
    scalar: usize,
    domain_point: Option<(dae::DomainId<'dae>, &[i64])>,
    state: dae::StateId<'dae>,
    state_scalar: usize,
) -> Result<DerivativeRhs<'dae>, LowerError> {
    let selector = ScalarSelector::new(view, domain_point);
    let (residual, scalar) = selector.select_array_element(residual, scalar)?;
    let mut residual = selector.structural_branch(residual, scalar)?;
    // MLS Appendix B.1: a sign around the complete zero residual preserves
    // the equation. Structural reconstruction may retain these unary nodes.
    while let dae::ExpressionOperation::Unary {
        operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
        operand,
    } = view
        .expression(residual)
        .expect("branded residual expression resolves")
        .operation()
    {
        residual = selector.structural_branch(operand, scalar)?;
    }
    let node = view
        .expression(residual)
        .expect("branded residual expression resolves");
    let dae::ExpressionOperation::Binary {
        operator: dae::BinaryOperator::Subtract,
        lhs,
        rhs,
    } = node.operation()
    else {
        return AffineScalarDerivative::derive(selector, residual, scalar, state, state_scalar)
            .map(DerivativeRhs::Affine);
    };
    // A branch the model fixes at translation time is the equation's only
    // reachable form, so the affine decomposition reads through it.
    let lhs = selector.structural_branch(lhs, scalar)?;
    let rhs = selector.structural_branch(rhs, scalar)?;
    let lhs_direct = is_target_derivative(&selector, lhs, scalar, state, state_scalar)?;
    let rhs_direct = is_target_derivative(&selector, rhs, scalar, state, state_scalar)?;
    if lhs_direct && !expression_contains_state_derivative(view, rhs, state) {
        return Ok(DerivativeRhs::Explicit {
            expression: rhs,
            scalar,
        });
    }
    if rhs_direct && !expression_contains_state_derivative(view, lhs, state) {
        return Ok(DerivativeRhs::Explicit {
            expression: lhs,
            scalar,
        });
    }
    let lhs_scaled = scaled_derivative_factor(&selector, lhs, scalar, state, state_scalar)?;
    let rhs_scaled = scaled_derivative_factor(&selector, rhs, scalar, state, state_scalar)?;
    match (lhs_scaled, rhs_scaled) {
        (Some((coefficient, coefficient_scalar)), None)
            if !expression_contains_state_derivative(view, rhs, state) =>
        {
            Ok(DerivativeRhs::Scaled {
                numerator: rhs,
                numerator_scalar: scalar,
                coefficient,
                coefficient_scalar,
                span: node.provenance().span(),
            })
        }
        (None, Some((coefficient, coefficient_scalar)))
            if !expression_contains_state_derivative(view, lhs, state) =>
        {
            Ok(DerivativeRhs::Scaled {
                numerator: lhs,
                numerator_scalar: scalar,
                coefficient,
                coefficient_scalar,
                span: node.provenance().span(),
            })
        }
        _ => AffineScalarDerivative::derive(selector, residual, scalar, state, state_scalar)
            .map(DerivativeRhs::Affine),
    }
}

fn is_target_derivative<'dae>(
    selector: &ScalarSelector<'dae>,
    expression: dae::ExprId<'dae>,
    scalar: usize,
    state: dae::StateId<'dae>,
    state_scalar: usize,
) -> Result<bool, LowerError> {
    if !expression_contains_derivative(selector.view(), expression) {
        return Ok(false);
    }
    Ok(matches!(
        selector.coordinate(expression, scalar)?,
        Some((dae::CoordinateView::Derivative(found), found_scalar))
            if found == state && found_scalar == state_scalar
    ))
}

fn scaled_derivative_factor<'dae>(
    selector: &ScalarSelector<'dae>,
    expression: dae::ExprId<'dae>,
    scalar: usize,
    state: dae::StateId<'dae>,
    state_scalar: usize,
) -> Result<Option<(dae::ExprId<'dae>, usize)>, LowerError> {
    let view = selector.view();
    let node = view
        .expression(expression)
        .expect("branded derivative term resolves");
    let dae::ExpressionOperation::Binary {
        operator: dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply,
        lhs,
        rhs,
    } = node.operation()
    else {
        return Ok(None);
    };
    let lhs_scalar = if scalar_count(view, lhs) == 1 {
        0
    } else {
        scalar
    };
    let rhs_scalar = if scalar_count(view, rhs) == 1 {
        0
    } else {
        scalar
    };
    let lhs = selector.structural_branch(lhs, lhs_scalar)?;
    let rhs = selector.structural_branch(rhs, rhs_scalar)?;
    let lhs_target = is_target_derivative(selector, lhs, lhs_scalar, state, state_scalar)?;
    let rhs_target = is_target_derivative(selector, rhs, rhs_scalar, state, state_scalar)?;
    let factor = match (lhs_target, rhs_target) {
        (true, false) => (rhs, rhs_scalar),
        (false, true) => (lhs, lhs_scalar),
        (true, true) => {
            return Err(LowerError::non_computable(
                "matched derivative occurs nonlinearly in a product",
                node.provenance().span(),
            ));
        }
        (false, false) => return Ok(None),
    };
    if expression_contains_derivative(view, factor.0) {
        return Err(LowerError::non_computable(
            "affine derivative coefficient contains another derivative",
            node.provenance().span(),
        ));
    }
    // (a declared value the probe cannot fold is not known to be zero: the
    // affine quotient checks the coefficient where the program runs)
    let known_zero = selector.node(factor.0).variability() <= dae::ExpressionVariability::Parameter
        && match selector.constant_real(factor.0, factor.1) {
            Ok(value) => value == 0.0,
            Err(LowerError::NonComputable { .. }) => false,
            Err(error) => return Err(error),
        };
    if known_zero {
        return Err(LowerError::non_computable(
            "matched derivative has a zero affine coefficient",
            node.provenance().span(),
        ));
    }
    Ok(Some(factor))
}

#[derive(Clone, Default)]
pub(super) struct ScalarRows {
    programs: Vec<Vec<solve::LinearOp>>,
    spans: Vec<Span>,
    output_placements: Vec<solve::ScalarProgramOutputPlacement>,
    /// Empty until a row records a component occurrence; then one per row.
    occurrences: Vec<Option<rumoca_core::ComponentOccurrence>>,
}

impl ScalarRows {
    pub(super) fn len(&self) -> usize {
        self.programs.len()
    }

    pub(super) fn stored_output_count(&self, span: Span) -> Result<usize, LowerError> {
        self.programs.iter().try_fold(0usize, |count, program| {
            solve::ScalarProgramBlock::checked_program_output_count(program)
                .and_then(|outputs| count.checked_add(outputs))
                .ok_or_else(|| LowerError::contract("root output ordinal overflow", span))
        })
    }

    pub(super) fn push(&mut self, program: Vec<solve::LinearOp>, span: Span, output: usize) {
        self.record_occurrence(None);
        self.programs.push(program);
        self.spans.push(span);
        self.output_placements
            .push(output.checked_add(1).map_or_else(
                || solve::ScalarProgramOutputPlacement::Explicit(vec![output]),
                |end| solve::ScalarProgramOutputPlacement::Range(output..end),
            ));
    }

    pub(super) fn push_outputs(
        &mut self,
        program: Vec<solve::LinearOp>,
        span: Span,
        outputs: impl IntoIterator<Item = usize>,
    ) {
        self.record_occurrence(None);
        self.programs.push(program);
        self.spans.push(span);
        self.output_placements
            .push(solve::ScalarProgramOutputPlacement::Explicit(
                outputs.into_iter().collect(),
            ));
    }

    pub(super) fn push_output_range(
        &mut self,
        program: Vec<solve::LinearOp>,
        span: Span,
        outputs: std::ops::Range<usize>,
    ) {
        self.record_occurrence(None);
        self.programs.push(program);
        self.spans.push(span);
        self.output_placements
            .push(solve::ScalarProgramOutputPlacement::Range(outputs));
    }

    /// Append `other`, re-basing its output ordinals onto this block.
    ///
    /// Each row writes the block output at its own position, so a row appended
    /// after `self` must name the position it lands at, not the one it had.
    pub(super) fn extend(&mut self, other: Self) {
        let occurrences = other.occurrences;
        for (row, (program, span)) in other.programs.into_iter().zip(other.spans).enumerate() {
            let output = self.programs.len();
            self.push_component(
                program,
                span,
                occurrences.get(row).copied().flatten(),
                output,
            );
        }
    }

    /// Push a row lowered from one component class equation (SPEC_0040 FLAT-C08).
    pub(super) fn push_component(
        &mut self,
        program: Vec<solve::LinearOp>,
        span: Span,
        occurrence: Option<rumoca_core::ComponentOccurrence>,
        output: usize,
    ) {
        self.push(program, span, output);
        self.tag_last(occurrence);
    }

    /// Record the occurrence of the row just pushed.
    fn tag_last(&mut self, occurrence: Option<rumoca_core::ComponentOccurrence>) {
        if occurrence.is_some() {
            self.occurrences.resize(self.programs.len() - 1, None);
            self.occurrences.push(occurrence);
        }
    }

    fn record_occurrence(&mut self, occurrence: Option<rumoca_core::ComponentOccurrence>) {
        if !self.occurrences.is_empty() {
            self.occurrences.push(occurrence);
        }
    }

    /// The rows' programs with their spans, in row order.
    pub(super) fn into_programs(self) -> impl Iterator<Item = (Vec<solve::LinearOp>, Span)> {
        self.programs.into_iter().zip(self.spans)
    }

    pub(super) fn into_scalar_block(self) -> Result<solve::ScalarProgramBlock, LowerError> {
        let block = solve::ScalarProgramBlock::with_program_output_placements(
            self.programs,
            self.spans,
            self.output_placements,
        )?;
        Ok(block.with_program_occurrences(self.occurrences)?)
    }

    pub(super) fn into_compute_block(mut self) -> Result<solve::ComputeBlock, LowerError> {
        compact_identical_program_prefixes(
            &mut self.programs,
            &mut self.spans,
            &mut self.output_placements,
            &mut self.occurrences,
            scalar::MetadataBudget::default(),
        );
        Ok(solve::ComputeBlock::from_scalar_program_block(
            self.into_scalar_block()?,
        ))
    }
}

/// Fuse adjacent scalar projections that independently constructed the exact
/// same checked computation. Only trailing output projections may differ, so
/// the resulting program preserves both evaluation order and output ordinals
/// while executing the shared owner once.
fn compact_identical_program_prefixes(
    programs: &mut Vec<Vec<solve::LinearOp>>,
    spans: &mut Vec<Span>,
    placements: &mut Vec<solve::ScalarProgramOutputPlacement>,
    occurrences: &mut Vec<Option<rumoca_core::ComponentOccurrence>>,
    budget: scalar::MetadataBudget,
) {
    let mut compact_programs: Vec<Vec<solve::LinearOp>> = Vec::with_capacity(programs.len());
    let mut compact_spans = Vec::with_capacity(spans.len());
    let mut compact_placements = Vec::with_capacity(placements.len());
    // Fusion is unchanged by occurrences, so emitted code is too; a fused row
    // keeps an occurrence only when every row it absorbed shares it.
    let recorded = std::mem::take(occurrences);
    let mut compact_occurrences = Vec::with_capacity(recorded.len());
    for (row, ((program, span), placement)) in std::mem::take(programs)
        .into_iter()
        .zip(std::mem::take(spans))
        .zip(std::mem::take(placements))
        .enumerate()
    {
        let occurrence = recorded.get(row).copied().flatten();
        let Some(body_len) = trailing_output_start(&program) else {
            compact_programs.push(program);
            compact_spans.push(span);
            compact_placements.push(placement);
            compact_occurrences.push(occurrence);
            continue;
        };
        let can_fuse = compact_programs
            .last()
            .zip(compact_spans.last())
            .and_then(|(previous, previous_span)| {
                trailing_output_start(previous).map(|previous_body_len| {
                    *previous_span == span
                        && previous[..previous_body_len] == program[..body_len]
                        && previous
                            .len()
                            .checked_add(program.len() - body_len)
                            .is_some_and(|count| budget.permits_operations(count))
                })
            })
            .unwrap_or(false);
        if can_fuse {
            compact_programs
                .last_mut()
                .expect("checked previous program exists")
                .extend_from_slice(&program[body_len..]);
            let previous = compact_placements
                .pop()
                .expect("checked previous placement exists");
            compact_placements.push(previous.concatenate(placement));
            let kept = compact_occurrences
                .last_mut()
                .expect("checked previous occurrence exists");
            if *kept != occurrence {
                *kept = None;
            }
        } else {
            compact_programs.push(program);
            compact_spans.push(span);
            compact_placements.push(placement);
            compact_occurrences.push(occurrence);
        }
    }
    *programs = compact_programs;
    *spans = compact_spans;
    *placements = compact_placements;
    if !recorded.is_empty() {
        *occurrences = compact_occurrences;
    }
}

fn trailing_output_start(program: &[solve::LinearOp]) -> Option<usize> {
    let output = |operation: &solve::LinearOp| {
        matches!(
            operation,
            solve::LinearOp::StoreOutput { .. } | solve::LinearOp::StoreOutputRange { .. }
        )
    };
    let start = program.iter().position(output)?;
    program[start..].iter().all(output).then_some(start)
}

#[derive(Default)]
struct DerivativeRows {
    pieces: Vec<DerivativePiece>,
}

enum DerivativePiece {
    Scalar {
        program: Vec<solve::LinearOp>,
        span: Span,
        occurrence: Option<rumoca_core::ComponentOccurrence>,
        outputs: Vec<usize>,
    },
    Tensor(Box<ImplicitTensorDerivative>),
}

impl DerivativePiece {
    fn output_start(&self) -> usize {
        match self {
            Self::Scalar { outputs, .. } => outputs[0],
            Self::Tensor(group) => group.output_start,
        }
    }

    fn outputs(&self) -> Result<Vec<usize>, LowerError> {
        match self {
            Self::Scalar { outputs, .. } => Ok(outputs.clone()),
            Self::Tensor(group) => group.outputs(),
        }
    }
}

impl DerivativeRows {
    fn push_scalar(
        &mut self,
        program: Vec<solve::LinearOp>,
        (span, occurrence): (Span, Option<rumoca_core::ComponentOccurrence>),
        output: usize,
    ) {
        self.pieces.push(DerivativePiece::Scalar {
            program,
            span,
            occurrence,
            outputs: vec![output],
        });
    }

    fn push_outputs(&mut self, program: Vec<solve::LinearOp>, span: Span, outputs: Vec<usize>) {
        debug_assert!(!outputs.is_empty());
        self.pieces.push(DerivativePiece::Scalar {
            program,
            span,
            occurrence: None,
            outputs,
        });
    }

    fn push_tensor(&mut self, group: ImplicitTensorDerivative) {
        self.pieces.push(DerivativePiece::Tensor(Box::new(group)));
    }

    /// One compute block whose pieces define every state derivative scalar
    /// exactly once. A tensor piece may write a strided set of slots (the
    /// interior of a grid) interleaved with scalar rows; coverage is checked
    /// per slot, and nodes keep the order of their first output.
    fn into_compute_block(
        mut self,
        expected_outputs: usize,
        model_span: Span,
    ) -> Result<solve::ComputeBlock, LowerError> {
        self.pieces.sort_by_key(DerivativePiece::output_start);
        let mut defined = vec![false; expected_outputs];
        let mut nodes = Vec::new();
        let mut scalars = ScalarRows::default();
        for piece in self.pieces {
            let span = piece_span(&piece);
            mark_defined_outputs(&mut defined, &piece.outputs()?, span)?;
            match piece {
                DerivativePiece::Scalar {
                    program,
                    span,
                    occurrence,
                    outputs,
                } => {
                    scalars.push_outputs(program, span, outputs);
                    scalars.tag_last(occurrence);
                }
                DerivativePiece::Tensor(group) => {
                    flush_scalar_rows(&mut scalars, &mut nodes)?;
                    nodes.push(group.node);
                }
            }
        }
        flush_scalar_rows(&mut scalars, &mut nodes)?;
        if let Some(missing) = defined.iter().position(|defined| !defined) {
            return Err(LowerError::non_computable(
                format!(
                    "derivative programs must define every state scalar exactly once; output {missing} of {expected_outputs} is undefined"
                ),
                model_span,
            ));
        }
        Ok(solve::ComputeBlock { nodes })
    }
}

/// Record that a derivative piece writes `outputs`; each state slot may be
/// written once and must lie inside the checked layout.
fn mark_defined_outputs(
    defined: &mut [bool],
    outputs: &[usize],
    span: Span,
) -> Result<(), LowerError> {
    let state_count = defined.len();
    for &output in outputs {
        let Some(slot) = defined.get_mut(output) else {
            return Err(LowerError::non_computable(
                format!(
                    "derivative output {output} lies outside the {state_count} state scalars of the checked layout"
                ),
                span,
            ));
        };
        if *slot {
            return Err(LowerError::non_computable(
                format!(
                    "derivative programs must define every state scalar exactly once; output {output} is defined twice"
                ),
                span,
            ));
        }
        *slot = true;
    }
    Ok(())
}

fn checked_ordinal_add(
    value: usize,
    increment: usize,
    message: &'static str,
    span: Span,
) -> Result<usize, LowerError> {
    value
        .checked_add(increment)
        .ok_or_else(|| LowerError::contract(message, span))
}

fn piece_span(piece: &DerivativePiece) -> Span {
    match piece {
        DerivativePiece::Scalar { span, .. } => *span,
        DerivativePiece::Tensor(group) => group.span,
    }
}

fn flush_scalar_rows(
    rows: &mut ScalarRows,
    nodes: &mut Vec<solve::ComputeNode>,
) -> Result<(), LowerError> {
    if rows.programs.is_empty() {
        return Ok(());
    }
    let rows = std::mem::take(rows);
    nodes.push(solve::ComputeNode::ScalarPrograms(
        rows.into_scalar_block()?,
    ));
    Ok(())
}

pub(super) fn variable_scalar_slot(
    layout: &LoweredLayout<'_>,
    variable: u32,
    scalar: usize,
    span: Span,
) -> Result<solve::ScalarSlot, LowerError> {
    let entry = layout
        .variables
        .get(variable as usize)
        .copied()
        .ok_or_else(|| LowerError::contract("variable has no Solve layout entry", span))?;
    if scalar >= entry.count {
        return Err(LowerError::contract(
            format!(
                "variable scalar ordinal {scalar} exceeds its {}-scalar layout",
                entry.count
            ),
            span,
        ));
    }
    let index = entry
        .base
        .checked_add(scalar)
        .ok_or_else(|| LowerError::contract("variable scalar layout overflow", span))?;
    Ok(match entry.storage {
        StorageClass::Y => solve::scalar_slot_y(index),
        StorageClass::P => solve::scalar_slot_p(index),
    })
}

pub(super) fn pre_variable_scalar_slot(
    layout: &LoweredLayout<'_>,
    variable: u32,
    scalar: usize,
    span: Span,
) -> Result<solve::ScalarSlot, LowerError> {
    let entry = layout
        .variables
        .get(variable as usize)
        .copied()
        .ok_or_else(|| LowerError::contract("pre variable has no Solve layout entry", span))?;
    if scalar >= entry.count {
        return Err(LowerError::contract(
            format!(
                "pre variable scalar ordinal {scalar} exceeds its {}-scalar layout",
                entry.count
            ),
            span,
        ));
    }
    let base = layout
        .pre_variables
        .get(variable as usize)
        .copied()
        .flatten()
        .ok_or_else(|| LowerError::contract("variable has no checked pre-history lane", span))?;
    let index = base
        .checked_add(scalar)
        .ok_or_else(|| LowerError::contract("pre variable scalar layout overflow", span))?;
    Ok(solve::scalar_slot_p(index))
}

pub(super) fn previous_value_scalar_slot(
    layout: &LoweredLayout<'_>,
    previous: u32,
    scalar: usize,
    span: Span,
) -> Result<solve::ScalarSlot, LowerError> {
    let base = layout
        .previous_values
        .get(previous as usize)
        .copied()
        .ok_or_else(|| {
            LowerError::contract("previous value has no Solve history layout entry", span)
        })?;
    let index = base
        .checked_add(scalar)
        .ok_or_else(|| LowerError::contract("previous-value scalar layout overflow", span))?;
    Ok(solve::scalar_slot_p(index))
}

pub(super) fn delay_value_scalar_slot(
    layout: &LoweredLayout<'_>,
    delay: u32,
    scalar: usize,
    span: Span,
) -> Result<solve::ScalarSlot, LowerError> {
    let base = layout
        .delay_values
        .get(delay as usize)
        .copied()
        .ok_or_else(|| LowerError::contract("delay has no Solve value layout entry", span))?;
    let index = base
        .checked_add(scalar)
        .ok_or_else(|| LowerError::contract("delay-value scalar layout overflow", span))?;
    Ok(solve::scalar_slot_p(index))
}

fn coordinate_variable(coordinate: dae::CoordinateView<'_>) -> Option<u32> {
    match coordinate {
        dae::CoordinateView::Parameter(id) => Some(id.index()),
        dae::CoordinateView::Input(id) => Some(id.index()),
        dae::CoordinateView::State(id) | dae::CoordinateView::Derivative(id) => Some(id.index()),
        dae::CoordinateView::Algebraic(id) => Some(id.index()),
        dae::CoordinateView::DiscreteReal(id) => Some(id.index()),
        dae::CoordinateView::DiscreteValue(id) => Some(id.index()),
        dae::CoordinateView::Time
        | dae::CoordinateView::ClockInterval(_)
        | dae::CoordinateView::PreDiscreteReal(_)
        | dae::CoordinateView::PreDiscreteValue(_)
        | dae::CoordinateView::PreState(_)
        | dae::CoordinateView::PreAlgebraic(_)
        | dae::CoordinateView::Condition(_)
        | dae::CoordinateView::Delay(_)
        | dae::CoordinateView::Previous(_)
        | dae::CoordinateView::Terminal(_)
        | dae::CoordinateView::Binder(_)
        | dae::CoordinateView::FunctionParameter(_) => None,
    }
}

/// Coordinates whose value is read from an event-entry history lane.
///
/// `pre()` of a continuous state or algebraic joins the discrete pre lanes
/// here: `append_pre_variables` gives it a `p` slot fed from its `y` slot at
/// event entry, so the read resolves to the left limit rather than the live
/// value the event body is in the middle of changing.
fn pre_coordinate_variable(coordinate: dae::CoordinateView<'_>) -> Option<u32> {
    match coordinate {
        dae::CoordinateView::PreDiscreteReal(id) => Some(id.index()),
        dae::CoordinateView::PreDiscreteValue(id) => Some(id.index()),
        dae::CoordinateView::PreState(id) => Some(id.index()),
        dae::CoordinateView::PreAlgebraic(id) => Some(id.index()),
        _ => None,
    }
}

pub(crate) fn compare_operator(operator: dae::BinaryOperator) -> solve::CompareOp {
    match operator {
        dae::BinaryOperator::Equal => solve::CompareOp::Eq,
        dae::BinaryOperator::NotEqual => solve::CompareOp::Ne,
        dae::BinaryOperator::Less => solve::CompareOp::Lt,
        dae::BinaryOperator::LessEqual => solve::CompareOp::Le,
        dae::BinaryOperator::Greater => solve::CompareOp::Gt,
        dae::BinaryOperator::GreaterEqual => solve::CompareOp::Ge,
        dae::BinaryOperator::Add
        | dae::BinaryOperator::Subtract
        | dae::BinaryOperator::Multiply
        | dae::BinaryOperator::Divide
        | dae::BinaryOperator::Power
        | dae::BinaryOperator::ElementwiseAdd
        | dae::BinaryOperator::ElementwiseSubtract
        | dae::BinaryOperator::ElementwiseMultiply
        | dae::BinaryOperator::ElementwiseDivide
        | dae::BinaryOperator::ElementwisePower
        | dae::BinaryOperator::And
        | dae::BinaryOperator::Or => unreachable!("non-comparison operator"),
    }
}

fn unary_builtin(builtin: dae::PureBuiltin) -> solve::UnaryOp {
    match builtin {
        dae::PureBuiltin::Abs => solve::UnaryOp::Abs,
        dae::PureBuiltin::Sign => solve::UnaryOp::Sign,
        dae::PureBuiltin::Sqrt => solve::UnaryOp::Sqrt,
        dae::PureBuiltin::Floor => solve::UnaryOp::Floor,
        dae::PureBuiltin::Ceil => solve::UnaryOp::Ceil,
        dae::PureBuiltin::Integer => solve::UnaryOp::Floor,
        dae::PureBuiltin::Sin => solve::UnaryOp::Sin,
        dae::PureBuiltin::Cos => solve::UnaryOp::Cos,
        dae::PureBuiltin::Tan => solve::UnaryOp::Tan,
        dae::PureBuiltin::Asin => solve::UnaryOp::Asin,
        dae::PureBuiltin::Acos => solve::UnaryOp::Acos,
        dae::PureBuiltin::Atan => solve::UnaryOp::Atan,
        dae::PureBuiltin::Sinh => solve::UnaryOp::Sinh,
        dae::PureBuiltin::Cosh => solve::UnaryOp::Cosh,
        dae::PureBuiltin::Tanh => solve::UnaryOp::Tanh,
        dae::PureBuiltin::Exp => solve::UnaryOp::Exp,
        dae::PureBuiltin::Log => solve::UnaryOp::Log,
        dae::PureBuiltin::Log10 => solve::UnaryOp::Log10,
        dae::PureBuiltin::Atan2
        | dae::PureBuiltin::Div
        | dae::PureBuiltin::Mod
        | dae::PureBuiltin::Rem
        | dae::PureBuiltin::Smooth
        | dae::PureBuiltin::NoEvent
        | dae::PureBuiltin::Homotopy
        | dae::PureBuiltin::Min
        | dae::PureBuiltin::Max
        | dae::PureBuiltin::Sum
        | dae::PureBuiltin::Product
        | dae::PureBuiltin::Size
        | dae::PureBuiltin::Zeros
        | dae::PureBuiltin::Ones
        | dae::PureBuiltin::Fill
        | dae::PureBuiltin::Linspace
        | dae::PureBuiltin::Cross
        | dae::PureBuiltin::PromotedCat1
        | dae::PureBuiltin::PromotedCat2
        | dae::PureBuiltin::Identity
        | dae::PureBuiltin::Vector
        | dae::PureBuiltin::Transpose
        | dae::PureBuiltin::Diagonal
        | dae::PureBuiltin::OuterProduct
        | dae::PureBuiltin::Skew
        | dae::PureBuiltin::LinearSolve => unreachable!("non-unary builtin"),
    }
}

fn integer_binary(
    operator: dae::BinaryOperator,
    lhs: i64,
    rhs: i64,
    span: Span,
) -> Result<i64, LowerError> {
    let overflow = || LowerError::contract("integer evaluation overflow", span);
    match operator {
        dae::BinaryOperator::Add | dae::BinaryOperator::ElementwiseAdd => {
            lhs.checked_add(rhs).ok_or_else(overflow)
        }
        dae::BinaryOperator::Subtract | dae::BinaryOperator::ElementwiseSubtract => {
            lhs.checked_sub(rhs).ok_or_else(overflow)
        }
        dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply => {
            lhs.checked_mul(rhs).ok_or_else(overflow)
        }
        dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide if rhs != 0 => {
            lhs.checked_div(rhs).ok_or_else(overflow)
        }
        dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower if rhs >= 0 => lhs
            .checked_pow(u32::try_from(rhs).map_err(|_| overflow())?)
            .ok_or_else(overflow),
        _ => Err(LowerError::non_computable(
            "subscript expression is not integer arithmetic",
            span,
        )),
    }
}

fn checked_index(index: i64, extent: u32, span: Span) -> Result<u32, LowerError> {
    if index < 1 || index > i64::from(extent) {
        return Err(LowerError::non_computable(
            format!("Modelica index {index} is outside extent {extent}"),
            span,
        ));
    }
    Ok(u32::try_from(index - 1).expect("positive in-range u32 index"))
}

/// Number of scalar registers one value of this expression occupies.
///
/// A record value is laid out as the packed lanes of its fields, so a record
/// expression reports that packed width rather than having no scalar view.
fn scalar_count<'dae>(view: dae::DaeView<'dae>, expression: dae::ExprId<'dae>) -> usize {
    let node = view
        .expression(expression)
        .expect("branded expression resolves");
    view.packed_scalar_count(node.value_type_id())
        .expect("checked expression scalar capacity")
}

fn owner_provenance(owner: dae::ContinuousOwnerView<'_>) -> dae::DaeProvenance {
    match owner {
        dae::ContinuousOwnerView::Residual { equation, .. } => equation.provenance(),
        dae::ContinuousOwnerView::Structured { family, .. } => family.provenance(),
    }
}

fn first_model_span(view: dae::DaeView<'_>) -> Span {
    view.responsible_span()
        .expect("nonempty checked DAE has responsible provenance")
}

/// A literal Integer exponent `n` of a Real power, lowered for every `n` as the
/// operation sequence of `rumoca_core::modelica_integer_power`: the base is
/// inverted first when `n` is negative, then multiplied in square-and-multiply
/// order over the magnitude of `n`. The sequence is `O(log |n|)` long, so no
/// exponent needs a different algorithm, and every lowering of `x ^ n` (scalar
/// rows, typed bodies, synthesized family owners) rounds alike. An elementwise
/// power `.^` of an aggregate base applies the same plan to each element.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct LiteralPower {
    pub(crate) reciprocal: bool,
    pub(crate) magnitude: u64,
}

impl LiteralPower {
    pub(crate) fn new(exponent: i64) -> Self {
        Self {
            reciprocal: exponent < 0,
            magnitude: exponent.unsigned_abs(),
        }
    }

    /// The signed source exponent this plan was read from.
    pub(crate) fn exponent(self) -> i64 {
        if self.reciprocal {
            // `magnitude` is at most `2^63`, whose negation is `i64::MIN`.
            0i64.wrapping_sub_unsigned(self.magnitude)
        } else {
            self.magnitude as i64
        }
    }

    /// The multiplications of the product, in the order of the canonical rule
    /// (`IntegerPower::products`). Value 0 is the (possibly inverted) base
    /// and step `k` defines value `k + 1` as the product of the two named
    /// earlier values; the last step is the result, or the base itself when
    /// there is no step. A magnitude below 2 has no steps; a zero magnitude's
    /// result is the constant 1.
    pub(crate) fn steps(self) -> Vec<(usize, usize)> {
        solve::IntegerPower::new(self.exponent())
            .map_or_else(Vec::new, solve::IntegerPower::products)
    }
}

/// The constructor-backed source proof shared by scalar owner routing and
/// typed expression lowering for the literal-exponent product plan.
fn literal_power_plan<'dae>(
    view: dae::DaeView<'dae>,
    operator: dae::BinaryOperator,
    base: dae::ExprId<'dae>,
    exponent: dae::ExprId<'dae>,
) -> Option<LiteralPower> {
    if !matches!(
        operator,
        dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower
    ) {
        return None;
    }
    let base = view.expression(base)?.value_type();
    // `.^` applies the scalar rule to each element of an aggregate base; a
    // plain power of an aggregate is matrix power (MLS §10.6.8).
    let pointwise = base.is_scalar() || operator == dae::BinaryOperator::ElementwisePower;
    if !pointwise || base.scalar_type() != dae::ScalarType::Real {
        return None;
    }
    match view.expression(exponent)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(exponent)) => {
            Some(LiteralPower::new(*exponent))
        }
        // A negated Integer literal is the same source constant.
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Negate,
            operand,
        } => match view.expression(operand)?.operation() {
            dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(exponent)) => {
                Some(LiteralPower::new(exponent.checked_neg()?))
            }
            _ => None,
        },
        _ => None,
    }
}
