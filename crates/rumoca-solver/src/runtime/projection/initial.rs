use super::*;

pub(crate) fn project_initial_variables_with_plan<M: AlgebraicProjectionModel>(
    model: &M,
    y: &mut [f64],
    p: &mut [f64],
    t: f64,
    plan: &solve::InitializationProjectionPlan,
    tol: f64,
    steady: Option<&SteadyStateProjection>,
) -> Result<(), RuntimeSolveError> {
    let combined_len = y.len().checked_add(p.len()).ok_or_else(|| {
        RuntimeSolveError::solve_ir(
            "combined initialization Y/P vector length exceeds host index range".to_string(),
        )
    })?;
    let combined_plan = combined_initial_projection_plan(plan, y.len(), p.len())?;
    validate_initial_projection_plan(&combined_plan, model.initial_residual_len(), combined_len)?;
    if model.initial_residual_len() == 0 {
        return Ok(());
    }
    let mut values = Vec::with_capacity(combined_len);
    values.extend_from_slice(y);
    values.extend_from_slice(p);
    let combined_model = CombinedInitializationProjectionModel {
        model,
        y_len: y.len(),
        parameter_scales: initialization_parameter_scales(plan, p),
    };
    project_initial_variables_by_plan(
        &combined_model,
        &mut values,
        &[],
        t,
        &combined_plan,
        tol,
        steady,
    )?;
    let (projected_y, projected_p) = values.split_at(y.len());
    y.copy_from_slice(projected_y);
    p.copy_from_slice(projected_p);
    Ok(())
}

/// The Newton scale of every parameter coordinate, translated from the scale
/// Solve IR issues for each projection unknown at the guess the projection
/// begins from. A parameter the projection does not solve is never stepped,
/// so its entry is unused.
fn initialization_parameter_scales(
    plan: &solve::InitializationProjectionPlan,
    p: &[f64],
) -> Vec<f64> {
    let mut scales = vec![1.0; p.len()];
    for block in &plan.blocks {
        for (unknown, scale) in block.unknowns.iter().zip(&block.scales) {
            if let solve::ScalarSlot::P { index, .. } = *unknown
                && let (Some(entry), Some(&guess)) = (scales.get_mut(index), p.get(index))
            {
                *entry = scale.at_guess(guess);
            }
        }
    }
    scales
}

pub(super) fn combined_initial_projection_plan(
    plan: &solve::InitializationProjectionPlan,
    y_len: usize,
    p_len: usize,
) -> Result<solve::AlgebraicProjectionPlan, RuntimeSolveError> {
    let mut blocks = Vec::with_capacity(plan.blocks.len());
    for block in &plan.blocks {
        let mut indices = Vec::with_capacity(block.unknowns.len());
        for unknown in &block.unknowns {
            let index = match *unknown {
                solve::ScalarSlot::Y { index, .. } if index < y_len => index,
                solve::ScalarSlot::P { index, .. } if index < p_len => {
                    combined_parameter_seed_index(y_len, index)?
                }
                _ => {
                    return Err(RuntimeSolveError::solve_ir(format!(
                        "initial projection contains invalid unknown {unknown:?} for \
                         Y/P lengths {y_len}/{p_len}"
                    )));
                }
            };
            indices.push(index);
        }
        blocks.push(solve::AlgebraicProjectionBlock {
            rows: block.rows.clone(),
            y_indices: indices,
            tearing: None,
            alternate_charts: Vec::new(),
        });
    }
    Ok(solve::AlgebraicProjectionPlan {
        blocks: blocks.into(),
    })
}

pub(super) fn combined_parameter_seed_index(
    y_len: usize,
    parameter_index: usize,
) -> Result<usize, RuntimeSolveError> {
    y_len.checked_add(parameter_index).ok_or_else(|| {
        RuntimeSolveError::solve_ir(
            "initial projection P-slot seed index exceeds host index range".to_string(),
        )
    })
}

/// The initialization system a homotopy continuation sweeps.
///
/// `homotopy_parameter_index` is the hidden λ slot; `None` means the model
/// carries no `homotopy(...)`: the plan is projected once, or alternated with
/// the discrete assignments when it holds discretes (`iterates_discretes`).
pub(crate) struct InitialHomotopySystem<'a, M> {
    pub model: &'a M,
    pub t: f64,
    pub plan: &'a solve::InitializationProjectionPlan,
    pub homotopy_parameter_index: Option<usize>,
    pub tol: f64,
    pub max_iters: usize,
}

/// Drive the initialization homotopy continuation.
///
/// `continuation_dependents` re-solves every system outside `system.plan` that
/// the sweep must carry (see `homotopy::project_initial_variables_with_homotopy`
/// for the acceptance contract). Callers with no such system pass a step that
/// does nothing, and must have proven that the plan alone owns every unknown the
/// continuation parameter reaches.
pub(crate) fn project_initial_variables_with_homotopy<M, F>(
    system: InitialHomotopySystem<'_, M>,
    y: &mut [f64],
    p: &mut [f64],
    continuation_dependents: F,
) -> Result<(), RuntimeSolveError>
where
    M: AlgebraicProjectionModel,
    F: FnMut(&mut [f64], &mut [f64]) -> Result<(), RuntimeSolveError>,
{
    homotopy::project_initial_variables_with_homotopy(system, y, p, continuation_dependents)
}

pub(super) fn projection_rows(plan: &solve::AlgebraicProjectionPlan) -> Vec<usize> {
    plan.blocks
        .scalar_blocks()
        .iter()
        .flat_map(|block| block.rows.iter().copied())
        .collect()
}

pub(super) fn projection_unknown_values(
    plan: &solve::AlgebraicProjectionPlan,
    y: &[f64],
) -> Vec<f64> {
    let blocks = plan.blocks.scalar_blocks();
    let count = blocks.iter().map(|block| block.y_indices.len()).sum();
    let mut values = Vec::with_capacity(count);
    for block in blocks {
        values.extend(block.y_indices.iter().map(|&index| y[index]));
    }
    values
}

pub(super) fn restore_projection_unknown_values(
    plan: &solve::AlgebraicProjectionPlan,
    y: &mut [f64],
    values: &[f64],
) {
    for (index, value) in plan
        .blocks
        .scalar_blocks()
        .iter()
        .flat_map(|block| block.y_indices.iter().copied())
        .zip(values.iter().copied())
    {
        y[index] = value;
    }
}

pub(super) fn seed_nonfinite_projection_unknowns(
    y: &mut [f64],
    plan: &solve::AlgebraicProjectionPlan,
) {
    for block in plan.blocks.scalar_blocks() {
        for &index in &block.y_indices {
            if !y[index].is_finite() {
                y[index] = 0.0;
            }
        }
    }
}

pub(super) fn projection_error_for_rows<M: ImplicitProjectionModel>(
    model: &M,
    message: &str,
    rows: &[usize],
    residual: &[f64],
    row_scales: &[f64],
    tolerance: f64,
) -> RuntimeSolveError {
    RuntimeSolveError::solve_ir(projection_residual_report(
        model, message, rows, residual, row_scales, tolerance,
    ))
}

/// A projection that stopped at `point`, reported by its worst scaled row.
/// An assertion confined to that row's reads and broken there leads the
/// message: it names, in the model's words, why the row could not be solved.
pub(super) fn projection_not_converged<M: ImplicitProjectionModel>(
    model: &M,
    message: &str,
    point: (&[f64], &[f64], f64),
    rows: &[usize],
    residual: &[f64],
    row_scales: &[f64],
    tolerance: f64,
) -> RuntimeSolveError {
    let report = projection_residual_report(model, message, rows, residual, row_scales, tolerance);
    let assertion = worst_scaled_row(residual, row_scales, tolerance).and_then(|(offset, _)| {
        model.assertion_broken_on_row(rows.get(offset).copied().unwrap_or(offset), point)
    });
    RuntimeSolveError::ProjectionNotConverged {
        message: match assertion {
            Some(assertion) => {
                format!("assertion failed where the solve stopped: {assertion}; {report}")
            }
            None => report,
        },
        non_finite: !residual.iter().all(|value| value.is_finite()),
    }
}

/// The offset and value of the residual row farthest outside its scaled
/// tolerance, a non-finite row first.
fn worst_scaled_row(residual: &[f64], row_scales: &[f64], tolerance: f64) -> Option<(usize, f64)> {
    residual
        .iter()
        .copied()
        .enumerate()
        .max_by(|(lhs_offset, lhs), (rhs_offset, rhs)| {
            let lhs_scale = row_scales.get(*lhs_offset).copied().unwrap_or(1.0);
            let rhs_scale = row_scales.get(*rhs_offset).copied().unwrap_or(1.0);
            let lhs_ratio = residual_sort_key(*lhs) / scaled_tolerance(tolerance, lhs_scale);
            let rhs_ratio = residual_sort_key(*rhs) / scaled_tolerance(tolerance, rhs_scale);
            lhs_ratio.total_cmp(&rhs_ratio)
        })
}

/// `message` followed by the worst scaled residual row of a projection.
fn projection_residual_report<M: ImplicitProjectionModel>(
    model: &M,
    message: &str,
    rows: &[usize],
    residual: &[f64],
    row_scales: &[f64],
    tolerance: f64,
) -> String {
    match worst_scaled_row(residual, row_scales, tolerance) {
        Some((offset, value)) => {
            let row = rows.get(offset).copied().unwrap_or(offset);
            let target = model
                .target_name_for_row(row)
                .map_or(String::new(), |name| format!(" target={name}"));
            let scale = row_scales.get(offset).copied().unwrap_or(1.0);
            let scaled_tolerance = scaled_tolerance(tolerance, scale);
            let ratio = value.abs() / scaled_tolerance;
            format!(
                "{message}: worst scaled residual row={row}{target} value={value:.6e} \
                 ratio={ratio:.6e} norm={:.6e} row_scale={scale:.6e} \
                 scaled_tolerance={scaled_tolerance:.6e}",
                residual_norm(residual),
            )
        }
        None => message.to_owned(),
    }
}

pub(super) fn project_initial_variables_by_plan<M: AlgebraicProjectionModel>(
    model: &M,
    y: &mut [f64],
    p: &[f64],
    t: f64,
    plan: &solve::AlgebraicProjectionPlan,
    tol: f64,
    steady: Option<&SteadyStateProjection>,
) -> Result<(), RuntimeSolveError> {
    let mut residual = vec![0.0; model.initial_residual_len()];
    let projection_indices = initial_plan_projection_indices(plan);
    let projection_rows = initial_plan_rows(plan);
    if projection_rows.is_empty() {
        return finish_initial_projection(model, y, p, t, plan, tol, &[]);
    }
    let mut measured = Vec::new();
    let mut pseudo_time = steady.map(SteadyStateProjection::start);
    for iteration in 0..ALGEBRAIC_PROJECTION_MAX_ITERS {
        measured.clear();
        seed_nonfinite_projection_values(y, &projection_indices);
        // The first pass starts from the seed, where a row outside a block's
        // read cone may be undefined (an enthalpy `H = m*h` at a startless
        // zero mass): each block evaluates only the rows it solves, so the
        // complete residual is first read after every block has had a pass.
        if iteration > 0 {
            model.eval_initial_residual(y, p, t, None, &mut residual)?;
            if residual_converged(&residual, tol) {
                return Ok(());
            }
            trace_initial_projection_iteration(model, plan, &residual, iteration);
        }
        let mut changed = false;
        for (block_index, block) in plan.blocks.scalar_blocks().iter().enumerate() {
            #[cfg(rumoca_qualification)]
            let _qualification = crate::qualification::enter("initial", t, block_index, iteration);
            match project_initial_block(
                model,
                y,
                p,
                t,
                (block_index, block),
                pseudo_time.as_mut(),
                tol,
            )? {
                InitialBlockStep::Measured(scales) => measured.push(scales),
                InitialBlockStep::Attempt(update) => {
                    // Even a sub-tolerance singleton can write new bits.
                    measured.clear();
                    changed |= update.changed;
                }
            }
        }
        if !changed {
            break;
        }
    }
    if !model.initial_scales_repeatable()
        || projection_indices
            .iter()
            .any(|&index| !y[index].is_finite())
    {
        measured.clear();
    }
    finish_initial_projection(model, y, p, t, plan, tol, &measured)
}

/// Accept the projected coordinates when the complete initialization residual
/// holds at `y`, in absolute or block-scaled terms.
fn finish_initial_projection<M: AlgebraicProjectionModel>(
    model: &M,
    y: &mut [f64],
    p: &[f64],
    t: f64,
    plan: &solve::AlgebraicProjectionPlan,
    tol: f64,
    measured: &[Vec<f64>],
) -> Result<(), RuntimeSolveError> {
    let mut residual = vec![0.0; model.initial_residual_len()];
    seed_nonfinite_projection_values(y, &initial_plan_projection_indices(plan));
    model.eval_initial_residual(y, p, t, None, &mut residual)?;
    if residual_converged(&residual, tol) {
        return Ok(());
    }
    let residual_scales = initial_residual_scales(model, y, p, t, plan, measured, tol)?;
    if scaled_residual_converged(&residual, &residual_scales, tol) {
        return Ok(());
    }
    let rows = (0..residual.len()).collect::<Vec<_>>();
    Err(initial_projection_error(
        model,
        "initial variable projection did not satisfy the complete residual system",
        &rows,
        &residual,
    ))
}

fn trace_initial_projection_iteration<M: AlgebraicProjectionModel>(
    model: &M,
    plan: &solve::AlgebraicProjectionPlan,
    residual: &[f64],
    iteration: usize,
) {
    if tracing::enabled!(target: "rumoca_solver::projection", tracing::Level::DEBUG) {
        let Ok(selected) = initial_plan_residual(residual, plan) else {
            return;
        };
        let projection_rows = initial_plan_rows(plan);
        let worst_row = residual
            .iter()
            .enumerate()
            .max_by(|(_, lhs), (_, rhs)| {
                residual_sort_key(**lhs).total_cmp(&residual_sort_key(**rhs))
            })
            .map(|(row, _)| row);
        let worst_block = worst_row.and_then(|row| {
            plan.blocks
                .scalar_blocks()
                .iter()
                .find(|block| block.rows.contains(&row))
        });
        let worst_initial_target = worst_row
            .and_then(|row| model.initial_target(row))
            .and_then(y_index_for_slot)
            .and_then(|index| model.variable_name_for_y_index(index));
        tracing::debug!(
            target: "rumoca_solver::projection",
            iteration,
            full_norm = residual_norm(residual),
            selected_norm = residual_norm(&selected),
            worst_row,
            worst_row_selected = worst_row.is_some_and(|row| projection_rows.contains(&row)),
            worst_target = worst_initial_target,
            worst_slot = ?worst_row.and_then(|row| model.initial_target(row)),
            worst_block_rows = ?worst_block.map(|block| block.rows.as_slice()),
            worst_block_y_indices = ?worst_block.map(|block| block.y_indices.as_slice()),
            blocks = plan.blocks.len(),
            projected_variables = initial_plan_projection_indices(plan).len(),
            "initial algebraic projection iteration"
        );
    }
}

pub(super) fn initial_plan_projection_indices(plan: &solve::AlgebraicProjectionPlan) -> Vec<usize> {
    let mut indices = plan
        .blocks
        .scalar_blocks()
        .iter()
        .flat_map(|block| block.y_indices.iter().copied())
        .collect::<Vec<_>>();
    indices.sort_unstable();
    indices.dedup();
    indices
}

pub(super) fn initial_plan_residual(
    residual: &[f64],
    plan: &solve::AlgebraicProjectionPlan,
) -> Result<Vec<f64>, RuntimeSolveError> {
    initial_plan_rows(plan)
        .into_iter()
        .map(|row| initial_residual_at(residual, row, "algebraic projection plan"))
        .collect()
}

pub(super) fn initial_residual_at(
    residual: &[f64],
    row: usize,
    context: &str,
) -> Result<f64, RuntimeSolveError> {
    residual.get(row).copied().ok_or_else(|| {
        RuntimeSolveError::solve_ir(format!(
            "{context} references residual row {row}, but the model has only {} initial residual rows",
            residual.len()
        ))
    })
}

pub(super) fn initial_plan_rows(plan: &solve::AlgebraicProjectionPlan) -> Vec<usize> {
    plan.blocks
        .scalar_blocks()
        .iter()
        .flat_map(|block| block.rows.iter().copied())
        .collect()
}

#[derive(Debug)]
pub(super) enum InitialBlockStep {
    /// The block converged at its input point without writing coordinates.
    Measured(Vec<f64>),
    /// The block may have changed the point even when no further pass is due.
    Attempt(ProjectionBlockUpdate),
}

pub(super) fn project_initial_block<M: AlgebraicProjectionModel>(
    model: &M,
    y: &mut [f64],
    p: &[f64],
    t: f64,
    (block_index, block): (usize, &solve::AlgebraicProjectionBlock),
    pseudo_time: Option<&mut steady_state::PseudoTime<'_>>,
    tol: f64,
) -> Result<InitialBlockStep, RuntimeSolveError> {
    let changed = false;
    let rows = &block.rows;
    let y_indices = &block.y_indices;
    let (variable_scales, fallback_scales) = initial_block_coordinate_scales(model, y, block);
    let assignment_context = InitialBlockDeltaCtx {
        model,
        p,
        t,
        rows,
        y_indices,
        block_index,
        tol,
        row_scales: &fallback_scales,
        variable_scales: &variable_scales,
    };
    require_square_projection_block(rows.len(), y_indices.len(), "initial")?;
    if rows.is_empty() || y_indices.is_empty() {
        return Ok(InitialBlockStep::Attempt(ProjectionBlockUpdate {
            changed,
            settled: !changed,
        }));
    }
    if let Some(update) = project_initial_singleton_assignment(assignment_context, y, changed)? {
        return Ok(InitialBlockStep::Attempt(update));
    }
    let selected = initial_block_residual(model, y, p, t, rows)?;
    if !selected.iter().all(|value| value.is_finite()) {
        return Ok(InitialBlockStep::Attempt(ProjectionBlockUpdate {
            changed: false,
            settled: false,
        }));
    }
    let structure = model.initial_projection_block_structure(block_index);
    let mut jacobian = initial_block_jacobian(model, y, p, t, block, structure)?;
    let structure = structure.map(solve::ColoredJacobianStructure::pattern);
    let row_scales = initial_block_row_scales(
        model,
        y,
        block,
        &jacobian,
        (&variable_scales, &fallback_scales),
        structure,
        tol,
    );
    let context = InitialBlockDeltaCtx {
        row_scales: row_scales.convergence(),
        ..assignment_context
    };
    if scaled_residual_converged(&selected, context.row_scales, tol) {
        return Ok(InitialBlockStep::Measured(row_scales.into_convergence()));
    }
    tracing::debug!(
        target: "rumoca_solver::projection",
        rows = ?rows,
        y_indices = ?y_indices,
        residual_norm = residual_norm(&selected),
        "solving coupled initial projection block"
    );
    if let Some(update) =
        project_initial_full_residual_singleton_assignment(&context, y, &selected, changed)?
    {
        return Ok(InitialBlockStep::Attempt(update));
    }
    trace_initial_projection_block(model, rows, y_indices, &selected, &jacobian, tol);
    if rows.len() == 1 && relax_initial_block_from_row_targets(context, y, &selected, &jacobian)? {
        return Ok(InitialBlockStep::Attempt(ProjectionBlockUpdate {
            changed: true,
            settled: false,
        }));
    }
    let shifted = pseudo_time.is_some_and(|step| step.shift(block_index, &mut jacobian));
    let update =
        solve_coupled_initial_block(context, y, &selected, jacobian, &row_scales.newton, shifted)?;
    Ok(InitialBlockStep::Attempt(update))
}

fn solve_coupled_initial_block<M: AlgebraicProjectionModel>(
    context: InitialBlockDeltaCtx<'_, M>,
    y: &mut [f64],
    residual: &[f64],
    jacobian: BlockJacobian,
    newton_scales: &[f64],
    shifted: bool,
) -> Result<ProjectionBlockUpdate, RuntimeSolveError> {
    let delta = scaled_newton_delta(ScaledNewtonSystem {
        revision: None,
        jacobian: &jacobian,
        residual,
        row_scales: newton_scales,
        variable_scales: context.variable_scales,
        structure: context
            .model
            .initial_projection_block_structure(context.block_index)
            .map(solve::ColoredJacobianStructure::pattern),
        tolerance: context.tol,
    });
    let Some(delta) = delta else {
        tracing::debug!(
            target: "rumoca_solver::projection",
            rows = ?context.rows,
            y_indices = ?context.y_indices,
            "coupled initial projection block Jacobian is unsolvable"
        );
        return Ok(ProjectionBlockUpdate {
            changed: false,
            settled: false,
        });
    };
    // A step tangent to a curved constraint can increase its physical
    // residual while reducing the equilibrated system. Once that system
    // meets tolerance, require further progress in the constrained units.
    let descent = if scaled_residual_converged(residual, newton_scales, context.tol) {
        context.row_scales
    } else {
        newton_scales
    };
    let update =
        accept_initial_block_delta(context, y, residual, delta.as_slice(), descent, shifted)?;
    tracing::debug!(
        target: "rumoca_solver::projection",
        rows = ?context.rows,
        y_indices = ?context.y_indices,
        changed = update.changed,
        settled = update.settled,
        "coupled initial projection block update"
    );
    Ok(update)
}

pub(super) fn trace_initial_projection_block<M: AlgebraicProjectionModel>(
    model: &M,
    rows: &[usize],
    y_indices: &[usize],
    residual: &[f64],
    jacobian: &BlockJacobian,
    tolerance: f64,
) {
    if !tracing::enabled!(target: "rumoca_solver::projection", tracing::Level::DEBUG) {
        return;
    }
    let variables = y_indices
        .iter()
        .map(|&index| {
            model
                .variable_name_for_y_index(index)
                .unwrap_or_else(|| "<unnamed>".to_owned())
        })
        .collect::<Vec<_>>();
    let targets = rows
        .iter()
        .map(|&row| {
            model
                .initial_target(row)
                .and_then(y_index_for_slot)
                .and_then(|index| model.variable_name_for_y_index(index))
                .unwrap_or_else(|| "<none>".to_owned())
        })
        .collect::<Vec<_>>();
    let decomposition = jacobian.as_dense().into_owned().svd(true, true);
    let singular_values = &decomposition.singular_values;
    let largest = singular_values.iter().copied().fold(0.0_f64, f64::max);
    let rank_threshold = tolerance.max(f64::EPSILON * largest * rows.len() as f64);
    let numerical_rank = singular_values
        .iter()
        .filter(|value| value.is_finite() && **value > rank_threshold)
        .count();
    tracing::debug!(
        target: "rumoca_solver::projection",
        rows = ?rows,
        variables = ?variables,
        row_targets = ?targets,
        residual = ?residual,
        singular_values = ?singular_values.as_slice(),
        numerical_rank,
        rank_threshold,
        "coupled initial projection block diagnostics"
    );
    if numerical_rank < rows.len().min(y_indices.len()) {
        trace_initial_projection_nullspace(
            model,
            rows,
            &variables,
            decomposition.u.as_ref(),
            decomposition.v_t.as_ref(),
        );
    }
}

pub(super) fn trace_initial_projection_nullspace<M: AlgebraicProjectionModel>(
    model: &M,
    rows: &[usize],
    variables: &[String],
    left_vectors: Option<&DMatrix<f64>>,
    right_vectors_transposed: Option<&DMatrix<f64>>,
) {
    let null_index = rows.len().min(variables.len()).saturating_sub(1);
    let left_null = left_vectors.map(|vectors| {
        rows.iter()
            .enumerate()
            .map(|(index, &row)| {
                let target = model
                    .initial_target(row)
                    .and_then(y_index_for_slot)
                    .and_then(|y_index| model.variable_name_for_y_index(y_index));
                (row, target, vectors[(index, null_index)])
            })
            .collect::<Vec<_>>()
    });
    let right_null = right_vectors_transposed.map(|vectors| {
        variables
            .iter()
            .enumerate()
            .map(|(index, variable)| (variable.as_str(), vectors[(null_index, index)]))
            .collect::<Vec<_>>()
    });
    tracing::debug!(
        target: "rumoca_solver::projection",
        left_null = ?left_null,
        right_null = ?right_null,
        "rank-deficient initial projection block nullspace"
    );
}

fn project_initial_singleton_assignment<M: AlgebraicProjectionModel>(
    ctx: InitialBlockDeltaCtx<'_, M>,
    y: &mut [f64],
    changed: bool,
) -> Result<Option<ProjectionBlockUpdate>, RuntimeSolveError> {
    let ([row], [y_index]) = (ctx.rows, ctx.y_indices) else {
        return Ok(None);
    };
    let Some(before) = ctx.model.eval_initial_residual_row(*row, y, ctx.p, ctx.t)? else {
        return Ok(None);
    };
    let row_tol = scaled_tolerance(ctx.tol, ctx.row_scales[0]);
    let variable_tol = scaled_tolerance(ctx.tol, ctx.variable_scales[0]);
    if !before.is_finite() {
        return Ok(Some(ProjectionBlockUpdate {
            changed,
            settled: false,
        }));
    }
    let Some(value) = ctx
        .model
        .eval_initial_target_value(*row, *y_index, y, ctx.p, ctx.t)?
        .filter(|value| value.is_finite())
    else {
        return Ok(None);
    };
    let previous = y[*y_index];
    y[*y_index] = value;
    let after = ctx.model.eval_initial_residual_row(*row, y, ctx.p, ctx.t)?;
    if let Some(after) = after.filter(|after| {
        singleton_assignment_improves(SingletonAssignmentStep {
            before,
            after: *after,
            step: previous - value,
            row_tol,
            variable_tol,
        })
    }) {
        return Ok(Some(ProjectionBlockUpdate {
            changed: changed || (previous - value).abs() > variable_tol,
            settled: after.abs() <= row_tol,
        }));
    }
    y[*y_index] = previous;
    Ok(None)
}

fn project_initial_full_residual_singleton_assignment<M: AlgebraicProjectionModel>(
    ctx: &InitialBlockDeltaCtx<'_, M>,
    y: &mut [f64],
    selected: &[f64],
    changed: bool,
) -> Result<Option<ProjectionBlockUpdate>, RuntimeSolveError> {
    let ([row], [y_index], [before]) = (ctx.rows, ctx.y_indices, selected) else {
        return Ok(None);
    };
    let Some(value) = ctx
        .model
        .eval_initial_target_value(*row, *y_index, y, ctx.p, ctx.t)?
    else {
        return Ok(None);
    };
    if !value.is_finite() {
        return Ok(None);
    }
    let previous = y[*y_index];
    y[*y_index] = value;
    let mut residual_after = vec![0.0; ctx.model.initial_residual_len()];
    let evaluated = at_trial(ctx.model.eval_initial_residual(
        y,
        ctx.p,
        ctx.t,
        Some(ctx.rows),
        &mut residual_after,
    ))?;
    if evaluated.is_none() {
        y[*y_index] = previous;
        return Ok(None);
    }
    let after = initial_residual_at(
        &residual_after,
        *row,
        "initial singleton assignment validation",
    )?;
    let row_tol = scaled_tolerance(ctx.tol, ctx.row_scales[0]);
    let variable_tol = scaled_tolerance(ctx.tol, ctx.variable_scales[0]);
    if after.is_finite() && after.abs() + row_tol < before.abs() {
        return Ok(Some(ProjectionBlockUpdate {
            changed: changed || (previous - value).abs() > variable_tol,
            settled: after.abs() <= row_tol,
        }));
    }
    y[*y_index] = previous;
    Ok(None)
}

struct InitialBlockDeltaCtx<'a, M: AlgebraicProjectionModel> {
    model: &'a M,
    p: &'a [f64],
    t: f64,
    rows: &'a [usize],
    y_indices: &'a [usize],
    block_index: usize,
    tol: f64,
    row_scales: &'a [f64],
    variable_scales: &'a [f64],
}

impl<M: AlgebraicProjectionModel> Copy for InitialBlockDeltaCtx<'_, M> {}

impl<M: AlgebraicProjectionModel> Clone for InitialBlockDeltaCtx<'_, M> {
    fn clone(&self) -> Self {
        *self
    }
}

fn accept_initial_block_delta<M: AlgebraicProjectionModel>(
    ctx: InitialBlockDeltaCtx<'_, M>,
    y: &mut [f64],
    residual: &[f64],
    delta: &[f64],
    descent: &[f64],
    shifted: bool,
) -> Result<ProjectionBlockUpdate, RuntimeSolveError> {
    let snapshot = y.to_vec();
    let before = scaled_residual_norm(residual, descent);
    let mut alpha = 1.0;
    for _ in 0..12 {
        y.copy_from_slice(&snapshot);
        let mut changed = false;
        for (y_idx, value) in ctx.y_indices.iter().copied().zip(delta.iter().copied()) {
            let step = alpha * value;
            if !step.is_finite() {
                y.copy_from_slice(&snapshot);
                return Ok(ProjectionBlockUpdate {
                    changed: false,
                    settled: false,
                });
            }
            let Some(slot) = y.get_mut(y_idx) else {
                y.copy_from_slice(&snapshot);
                return Err(RuntimeSolveError::solve_ir(format!(
                    "initial projection references y index {y_idx}, but the model has only {} variables",
                    snapshot.len()
                )));
            };
            let candidate = *slot + step;
            changed |= candidate != *slot;
            *slot = candidate;
        }
        if !changed {
            y.copy_from_slice(&snapshot);
            return Ok(ProjectionBlockUpdate {
                changed: false,
                settled: false,
            });
        }
        let trial = at_trial(initial_block_residual(ctx.model, y, ctx.p, ctx.t, ctx.rows))?;
        if let Some(after) = trial {
            let settled = scaled_residual_converged(&after, ctx.row_scales, ctx.tol);
            // The transient may initially increase a derivative as another
            // state starts moving. Only a finite trial can advance it.
            let advance = shifted && after.iter().all(|value| value.is_finite());
            if settled || advance || scaled_residual_norm(&after, descent) < before {
                return Ok(ProjectionBlockUpdate {
                    changed: true,
                    settled,
                });
            }
        }
        alpha *= 0.5;
    }
    y.copy_from_slice(&snapshot);
    Ok(ProjectionBlockUpdate {
        changed: false,
        settled: false,
    })
}

fn relax_initial_block_from_row_targets<M: AlgebraicProjectionModel>(
    ctx: InitialBlockDeltaCtx<'_, M>,
    y: &mut [f64],
    residual: &[f64],
    jacobian: &BlockJacobian,
) -> Result<bool, RuntimeSolveError> {
    let snapshot = y.to_vec();
    let mut updated_rows = Vec::new();
    let mut used_columns = HashSet::new();
    for (row_pos, row) in ctx.rows.iter().copied().enumerate() {
        let Some(residual_value) = residual.get(row_pos).copied() else {
            continue;
        };
        if !residual_value.is_finite() {
            continue;
        }
        let Some(column) = initial_projection_target_column(ctx.model, row, ctx.y_indices) else {
            continue;
        };
        if !used_columns.insert(column) {
            continue;
        }
        let derivative = jacobian[(row_pos, column)];
        if !derivative.is_finite() || derivative.abs() <= 1.0e-15 {
            continue;
        }
        let delta = -residual_value / derivative;
        let variable_tol = scaled_tolerance(ctx.tol, ctx.variable_scales[column]);
        if !delta.is_finite() || delta.abs() <= variable_tol {
            continue;
        }
        y[ctx.y_indices[column]] += delta;
        updated_rows.push((row, residual_value.abs()));
    }

    if updated_rows.is_empty() {
        return Ok(false);
    }

    let mut residual_after = vec![0.0; ctx.model.initial_residual_len()];
    let evaluated = at_trial(ctx.model.eval_initial_residual(
        y,
        ctx.p,
        ctx.t,
        Some(ctx.rows),
        &mut residual_after,
    ))?;
    if evaluated.is_none() {
        y.copy_from_slice(&snapshot);
        return Ok(false);
    }
    let target_rows_improved = updated_rows.iter().all(|(row, before)| {
        let row_pos = ctx.rows.iter().position(|candidate| candidate == row);
        let row_tol = row_pos
            .and_then(|position| ctx.row_scales.get(position).copied())
            .map_or(ctx.tol, |scale| scaled_tolerance(ctx.tol, scale));
        residual_after
            .get(*row)
            .copied()
            .is_some_and(|after| after.is_finite() && after.abs() + row_tol < *before)
    });
    if target_rows_improved {
        Ok(true)
    } else {
        y.copy_from_slice(&snapshot);
        Ok(false)
    }
}

/// An evaluation at a trial point of a line search. A trial where a value
/// projection of the settled view does not converge is infeasible, `None`,
/// and the search rejects it as it rejects a non-finite residual; every other
/// error stands. The accepted iterate's own evaluation is not a trial.
fn at_trial<T>(evaluation: Result<T, RuntimeSolveError>) -> Result<Option<T>, RuntimeSolveError> {
    match evaluation {
        Ok(value) => Ok(Some(value)),
        Err(RuntimeSolveError::ProjectionNotConverged { .. }) => Ok(None),
        Err(error) => Err(error),
    }
}

fn initial_block_residual<M: AlgebraicProjectionModel>(
    model: &M,
    y: &[f64],
    p: &[f64],
    t: f64,
    rows: &[usize],
) -> Result<Vec<f64>, RuntimeSolveError> {
    let mut residual = vec![0.0; model.initial_residual_len()];
    model.eval_initial_residual(y, p, t, Some(rows), &mut residual)?;
    rows.iter()
        .map(|&row| initial_residual_at(&residual, row, "algebraic projection block"))
        .collect()
}

pub(super) fn residual_sort_key(value: f64) -> f64 {
    if value.is_finite() {
        value.abs()
    } else {
        f64::INFINITY
    }
}

pub(super) fn residual_converged(residual: &[f64], tol: f64) -> bool {
    residual
        .iter()
        .all(|value| value.is_finite() && value.abs() <= tol)
}

pub(super) fn residual_norm(residual: &[f64]) -> f64 {
    residual
        .iter()
        .copied()
        .map(f64::abs)
        .try_fold(0.0, |acc, value| {
            if value.is_finite() {
                Some(f64::max(acc, value))
            } else {
                None
            }
        })
        .unwrap_or(f64::INFINITY)
}

pub(super) fn initial_projection_target_column(
    model: &dyn AlgebraicProjectionModel,
    row_idx: usize,
    projection_indices: &[usize],
) -> Option<usize> {
    let solve::ScalarSlot::Y { index, .. } = model.initial_target(row_idx)? else {
        return None;
    };
    projection_indices
        .iter()
        .position(|projection_index| *projection_index == index)
}

pub(super) fn y_index_for_slot(slot: solve::ScalarSlot) -> Option<usize> {
    match slot {
        solve::ScalarSlot::Y { index, .. } => Some(index),
        _ => None,
    }
}

pub(super) fn projection_storage(
    rows: usize,
    columns: usize,
    structure: Option<&solve::ColoredJacobianStructure>,
    retained: Option<BlockJacobian>,
) -> BlockJacobian {
    match (retained, structure) {
        (Some(mut stored), Some(structure)) if stored.is_stored_in(structure.compact_layout()) => {
            stored.clear();
            stored
        }
        (_, Some(structure)) => BlockJacobian::compact(structure.compact_layout()),
        (_, None) => BlockJacobian::zeros(rows, columns),
    }
}

pub(super) fn algebraic_block_jacobian(
    model: &dyn ImplicitProjectionModel,
    y: &[f64],
    p: &[f64],
    t: f64,
    rows: &[usize],
    y_indices: &[usize],
    structure: Option<&solve::ColoredJacobianStructure>,
) -> Result<BlockJacobian, RuntimeSolveError> {
    let jacobian = projection_storage(rows.len(), y_indices.len(), structure, None);
    algebraic_block_jacobian_in(model, y, p, t, (rows, y_indices), structure, jacobian)
}

/// [`algebraic_block_jacobian`] filled into `jacobian`, which must be block-shaped
/// and zero at every entry it stores. A structured block's matrix is stored
/// in its pattern's compact layout, the storage a compiled projection
/// Jacobian writes; every structured writer writes only pattern entries.
pub(super) fn algebraic_block_jacobian_in(
    model: &dyn ImplicitProjectionModel,
    y: &[f64],
    p: &[f64],
    t: f64,
    coordinates: (&[usize], &[usize]),
    structure: Option<&solve::ColoredJacobianStructure>,
    jacobian: BlockJacobian,
) -> Result<BlockJacobian, RuntimeSolveError> {
    algebraic_block_jacobian_by_rows_in(model, (y, p, t), coordinates, structure, jacobian)
        .map(|(jacobian, _)| jacobian)
}

/// [`algebraic_block_jacobian_in`], and whether every row was filled from its
/// own reverse gradient, the formation [`refill_reverse_rows`] repeats.
pub(super) fn algebraic_block_jacobian_by_rows_in(
    model: &dyn ImplicitProjectionModel,
    (y, p, t): (&[f64], &[f64], f64),
    (rows, y_indices): (&[usize], &[usize]),
    structure: Option<&solve::ColoredJacobianStructure>,
    mut jacobian: BlockJacobian,
) -> Result<(BlockJacobian, bool), RuntimeSolveError> {
    if let Some(structure) = structure {
        validate_projection_structure(
            structure.pattern(),
            rows.len(),
            y_indices.len(),
            "algebraic",
        )?;
    }
    debug_assert_eq!(jacobian.shape(), (rows.len(), y_indices.len()));
    if let Some(structure) = structure
        && jacobian.is_stored_in(structure.compact_layout())
        && model.eval_prepared_implicit_jacobian(
            structure,
            (rows, y_indices),
            y,
            p,
            t,
            jacobian.storage_mut(),
        )?
    {
        return Ok((jacobian, false));
    }
    let mut reverse_gradient = vec![0.0; y.len()];
    let mut needs_forward_jvp = vec![true; rows.len()];
    for (row, residual_idx) in rows.iter().copied().enumerate() {
        let point = (y, p, t);
        if !reverse_row(model, point, residual_idx, y_indices, &mut reverse_gradient)? {
            continue;
        }
        needs_forward_jvp[row] = false;
        fill_reverse_projection_row(
            &mut jacobian,
            ReverseProjectionRowInput {
                row,
                residual_idx,
                y_indices,
                gradient: &reverse_gradient,
                structure: structure.map(solve::ColoredJacobianStructure::pattern),
                model,
            },
        );
    }
    if needs_forward_jvp.iter().all(|needs_forward| !needs_forward) {
        return Ok((jacobian, true));
    }
    if let Some(structure) = structure {
        fill_colored_algebraic_rows(
            &mut jacobian,
            AlgebraicBlockPoint {
                model,
                y,
                p,
                t,
                rows,
                y_indices,
            },
            &needs_forward_jvp,
            structure,
        )?;
        return Ok((jacobian, false));
    }

    // The tensor JVP certificate uses the canonical `[solver-y | parameter]`
    // seed layout. Projection colors activate only solver-y columns; parameter
    // lanes remain explicit zero seeds.
    let mut seed = vec![0.0; y.len().saturating_add(p.len())];
    for (col, y_idx) in y_indices.iter().copied().enumerate() {
        if y_idx >= seed.len() {
            continue;
        }
        seed[y_idx] = 1.0;
        let mut selected_complete = true;
        for (row, residual_idx) in rows.iter().copied().enumerate() {
            if !needs_forward_jvp[row]
                || !projection_entry_depends(None, model, row, col, residual_idx, y_idx)
            {
                continue;
            }
            let Some(value) = model.eval_implicit_jacobian_v_row(residual_idx, y, p, t, &seed)?
            else {
                selected_complete = false;
                break;
            };
            jacobian[(row, col)] = value;
        }
        if !selected_complete {
            let mut jv = vec![0.0; y.len()];
            model.eval_jacobian_v(y, p, t, &seed, &mut jv)?;
            fill_jacobian_column_from_jvp(
                &mut jacobian,
                col,
                rows,
                &jv,
                Some(&needs_forward_jvp),
                "algebraic block jacobian-vector product",
            )?;
        }
        seed[y_idx] = 0.0;
    }
    Ok((jacobian, false))
}

/// Refill rows `local_rows` of `jacobian` from their reverse gradients at
/// `(y, p, t)`, exactly as [`algebraic_block_jacobian_by_rows_in`] fills them
/// when every row has one. `false` when some row has no reverse gradient.
pub(super) fn refill_reverse_rows(
    model: &dyn ImplicitProjectionModel,
    point: (&[f64], &[f64], f64),
    (rows, y_indices): (&[usize], &[usize]),
    structure: &solve::StructuralPattern,
    local_rows: &[usize],
    jacobian: &mut BlockJacobian,
) -> Result<bool, RuntimeSolveError> {
    if local_rows.is_empty() {
        return Ok(true);
    }
    let mut reverse_gradient = vec![0.0; point.0.len()];
    for &row in local_rows {
        let residual_idx = rows[row];
        if !reverse_row(model, point, residual_idx, y_indices, &mut reverse_gradient)? {
            return Ok(false);
        }
        fill_reverse_projection_row(
            jacobian,
            ReverseProjectionRowInput {
                row,
                residual_idx,
                y_indices,
                gradient: &reverse_gradient,
                structure: Some(structure),
                model,
            },
        );
    }
    Ok(true)
}

/// One algebraic projection block and the point its Jacobian is formed at.
///
/// `rows` are the block's residual indices and `y_indices` its unknown
/// columns, so the entry at `(local_row, column)` is the derivative of
/// residual `rows[local_row]` with respect to solver variable
/// `y_indices[column]`, evaluated at `(y, p, t)`.
#[derive(Clone, Copy)]
struct AlgebraicBlockPoint<'a> {
    model: &'a dyn ImplicitProjectionModel,
    y: &'a [f64],
    p: &'a [f64],
    t: f64,
    rows: &'a [usize],
    y_indices: &'a [usize],
}

fn fill_colored_algebraic_rows(
    jacobian: &mut BlockJacobian,
    block: AlgebraicBlockPoint<'_>,
    selected_rows: &[bool],
    structure: &solve::ColoredJacobianStructure,
) -> Result<(), RuntimeSolveError> {
    let AlgebraicBlockPoint {
        model,
        y,
        p,
        t,
        rows,
        y_indices,
    } = block;
    if let KernelAnswer::ColoredEntries(entries) =
        model.linked_kernel(KernelRequest::ColoredEntries {
            structure,
            coordinates: (rows, y_indices),
            point: (y, p, t),
        })?
    {
        for (row, column, value) in entries
            .into_iter()
            .filter(|(row, _, _)| selected_rows[*row])
        {
            jacobian[(row, column)] = value;
        }
        return Ok(());
    }
    let column_rows = structure.column_rows();
    // The tensor JVP certificate uses the canonical `[solver-y | parameter]`
    // seed layout. Projection colors activate only solver-y columns; parameter
    // lanes remain explicit zero seeds.
    with_zero_seed(y.len().saturating_add(p.len()), y_indices, |seed| {
        fill_colored_groups(
            jacobian,
            block,
            selected_rows,
            structure,
            (column_rows, seed),
        )
    })
}

thread_local! {
    /// An all-zero seed kept between colored Jacobian evaluations: each one
    /// sets its colors' columns and clears them again, so no evaluation zeroes
    /// or allocates the full seed.
    static ZERO_SEED: std::cell::Cell<Vec<f64>> = const { std::cell::Cell::new(Vec::new()) };
}

/// Run `body` with an all-zero seed of `len` entries, clearing `set` (the only
/// entries `body` may set) afterwards on every exit. A nested evaluation finds
/// the buffer taken and works on its own.
fn with_zero_seed<R>(len: usize, set: &[usize], body: impl FnOnce(&mut [f64]) -> R) -> R {
    let mut seed = ZERO_SEED.take();
    if seed.len() < len {
        seed.resize(len, 0.0);
    }
    let result = body(&mut seed[..len]);
    for &index in set {
        if let Some(value) = seed.get_mut(index) {
            *value = 0.0;
        }
    }
    ZERO_SEED.set(seed);
    result
}

fn fill_colored_groups(
    jacobian: &mut BlockJacobian,
    block: AlgebraicBlockPoint<'_>,
    selected_rows: &[bool],
    structure: &solve::ColoredJacobianStructure,
    (column_rows, seed): (&[Vec<usize>], &mut [f64]),
) -> Result<(), RuntimeSolveError> {
    let AlgebraicBlockPoint {
        model,
        y,
        p,
        t,
        rows,
        y_indices,
    } = block;
    for (color, group) in structure.coloring().groups().iter().enumerate() {
        let mut has_dependency = false;
        for &column in group.iter() {
            let column = column as usize;
            let y_index = y_indices[column];
            let Some(seed_value) = seed.get_mut(y_index) else {
                return Err(RuntimeSolveError::solve_ir(format!(
                    "algebraic projection Jacobian references y index {y_index}, but the model has only {} variables",
                    y.len()
                )));
            };
            *seed_value = 1.0;
            has_dependency |= column_rows[column].iter().any(|&row| selected_rows[row]);
        }
        if has_dependency
            && !fill_prepared_algebraic_color(
                jacobian,
                block,
                selected_rows,
                (structure, color),
                seed,
                group,
                column_rows,
            )?
        {
            let active_rows = colored_group_entries(group, column_rows, selected_rows)
                .map(|(row, _)| rows[row])
                .collect::<Vec<_>>();
            let jvp = implicit_selected_jacobian_v_rows(
                model,
                y,
                p,
                t,
                seed,
                &active_rows,
                "colored algebraic block Jacobian-vector product",
            )?;
            store_group_entries(
                jacobian,
                structure,
                (group, column_rows, selected_rows),
                &mut |ordinal, _| jvp.get(ordinal).copied(),
            );
        }
        for &column in group.iter() {
            seed[y_indices[column as usize]] = 0.0;
        }
    }
    Ok(())
}

fn fill_prepared_algebraic_color(
    jacobian: &mut BlockJacobian,
    block: AlgebraicBlockPoint<'_>,
    selected_rows: &[bool],
    (structure, color): (&solve::ColoredJacobianStructure, usize),
    seed: &mut [f64],
    group: &[u32],
    column_rows: &[Vec<usize>],
) -> Result<bool, RuntimeSolveError> {
    let Some(selection) = structure.output_evaluation(color) else {
        return Ok(false);
    };
    let mut values = vec![0.0; block.rows.len()];
    if !block.model.eval_implicit_jacobian_v_outputs(
        selection,
        (block.y, block.p, block.t),
        seed,
        selected_rows,
        &mut values,
    )? {
        return Ok(false);
    }
    store_group_entries(
        jacobian,
        structure,
        (group, column_rows, selected_rows),
        &mut |_, row| Some(values[row]),
    );
    Ok(true)
}

/// Store `value(ordinal, row)` for each selected entry of `group`, in
/// [`colored_group_entries`] order, stopping at the first `None`. A matrix in
/// the structure's compact layout is written through the slots the structure
/// bound to it; any other matrix is written by coordinate.
fn store_group_entries(
    jacobian: &mut BlockJacobian,
    structure: &solve::ColoredJacobianStructure,
    (group, column_rows, selected_rows): (&[u32], &[Vec<usize>], &[bool]),
    value: &mut dyn FnMut(usize, usize) -> Option<f64>,
) {
    if jacobian.is_stored_in(structure.compact_layout())
        && let Some(column_slots) = structure.column_slots()
    {
        let entries = group.iter().flat_map(|&column| {
            let column = column as usize;
            column_rows[column]
                .iter()
                .copied()
                .zip(column_slots[column].iter().copied())
        });
        let values = jacobian.storage_mut();
        store_selected(entries, selected_rows, value, &mut |_, slot, entry| {
            values[slot] = entry;
        });
        return;
    }
    let entries = group.iter().flat_map(|&column| {
        let column = column as usize;
        column_rows[column].iter().map(move |&row| (row, column))
    });
    store_selected(entries, selected_rows, value, &mut |row, column, entry| {
        jacobian[(row, column)] = entry;
    });
}

/// Write `value(ordinal, row)` to `key` for each selected `(row, key)` entry,
/// in order, stopping at the first `None`.
fn store_selected(
    entries: impl Iterator<Item = (usize, usize)>,
    selected_rows: &[bool],
    value: &mut dyn FnMut(usize, usize) -> Option<f64>,
    write: &mut dyn FnMut(usize, usize, f64),
) {
    let selected = entries.filter(|&(row, _)| selected_rows[row]);
    for (ordinal, (row, key)) in selected.enumerate() {
        let Some(entry) = value(ordinal, row) else {
            return;
        };
        write(row, key, entry);
    }
}

fn colored_group_entries<'a>(
    group: &'a [u32],
    column_rows: &'a [Vec<usize>],
    selected_rows: &'a [bool],
) -> impl Iterator<Item = (usize, usize)> + 'a {
    group.iter().flat_map(move |&column| {
        column_rows[column as usize]
            .iter()
            .copied()
            .filter(move |&row| selected_rows[row])
            .map(move |row| (row, column as usize))
    })
}

fn validate_projection_structure(
    pattern: &solve::StructuralPattern,
    rows: usize,
    columns: usize,
    context: &str,
) -> Result<(), RuntimeSolveError> {
    if pattern.rows() as usize == rows && pattern.columns() as usize == columns {
        return Ok(());
    }
    Err(RuntimeSolveError::solve_ir(format!(
        "{context} projection structure is {}x{}, expected {rows}x{columns}",
        pattern.rows(),
        pattern.columns()
    )))
}

struct ReverseProjectionRowInput<'a> {
    row: usize,
    residual_idx: usize,
    y_indices: &'a [usize],
    gradient: &'a [f64],
    structure: Option<&'a solve::StructuralPattern>,
    model: &'a dyn ImplicitProjectionModel,
}

fn fill_reverse_projection_row(jacobian: &mut BlockJacobian, input: ReverseProjectionRowInput<'_>) {
    let ReverseProjectionRowInput {
        row,
        residual_idx,
        y_indices,
        gradient,
        structure,
        model,
    } = input;
    let Some(structure) = structure else {
        for (column, y_index) in y_indices.iter().copied().enumerate() {
            if model.implicit_jacobian_v_row_depends_on(residual_idx, y_index) {
                jacobian[(row, column)] = gradient[y_index];
            }
        }
        return;
    };
    jacobian.set_row(row, structure, &mut |column| gradient[y_indices[column]]);
}

fn projection_entry_depends(
    structure: Option<&solve::StructuralPattern>,
    model: &dyn ImplicitProjectionModel,
    row: usize,
    column: usize,
    residual_idx: usize,
    y_idx: usize,
) -> bool {
    structure.map_or_else(
        || model.implicit_jacobian_v_row_depends_on(residual_idx, y_idx),
        |pattern| pattern.contains(row as u32, column as u32),
    )
}

pub(super) fn fill_jacobian_column_from_jvp(
    jacobian: &mut BlockJacobian,
    column: usize,
    rows: &[usize],
    jvp: &[f64],
    selected_rows: Option<&[bool]>,
    context: &str,
) -> Result<(), RuntimeSolveError> {
    for (row, residual_idx) in rows.iter().copied().enumerate() {
        if selected_rows.is_some_and(|selected| !selected[row]) {
            continue;
        }
        jacobian[(row, column)] = residual_at(jvp, residual_idx, context)?;
    }
    Ok(())
}

pub(super) fn initial_block_jacobian(
    model: &dyn AlgebraicProjectionModel,
    y: &[f64],
    p: &[f64],
    t: f64,
    block: &solve::AlgebraicProjectionBlock,
    structure: Option<&solve::ColoredJacobianStructure>,
) -> Result<BlockJacobian, RuntimeSolveError> {
    let rows = &block.rows;
    let columns = &block.y_indices;
    if let Some(structure) = structure {
        validate_projection_structure(structure.pattern(), rows.len(), columns.len(), "initial")?;
    }
    let directions = InitialDirections::for_block(block, structure);
    let mut jacobian = projection_storage(rows.len(), columns.len(), structure, None);
    model.eval_initial_products((y, p, t), y.len(), directions, &mut |product, jvp| {
        directions.for_each_entry(product, |row, column| {
            jacobian[(row, column)] =
                initial_residual_at(jvp, rows[row], "initial block Jacobian-vector product")?;
            Ok(())
        })
    })?;
    Ok(jacobian)
}

pub(super) fn residual_at(
    residual: &[f64],
    row: usize,
    context: &str,
) -> Result<f64, RuntimeSolveError> {
    residual.get(row).copied().ok_or_else(|| {
        RuntimeSolveError::solve_ir(format!(
            "{context} references residual row {row}, but the model evaluated only {} residual rows",
            residual.len()
        ))
    })
}

pub(super) fn seed_nonfinite_projection_values(y: &mut [f64], projection_indices: &[usize]) {
    for idx in projection_indices.iter().copied() {
        if !y[idx].is_finite() {
            y[idx] = 0.0;
        }
    }
}

/// One block row's reverse gradient over the block's own columns.
fn reverse_row(
    model: &dyn ImplicitProjectionModel,
    (y, p, t): (&[f64], &[f64], f64),
    residual_idx: usize,
    columns: &[usize],
    gradient: &mut [f64],
) -> Result<bool, RuntimeSolveError> {
    model.eval_implicit_jacobian_row_columns(residual_idx, y, p, t, columns, gradient)
}
