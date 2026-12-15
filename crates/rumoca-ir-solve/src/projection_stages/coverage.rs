//! Root coverage follows ordered correlated stages, never parallel row/Y sets.

use super::*;
use crate::scalar_output_placements::ScalarOutputSegmentRef;
use crate::{
    AlgebraicProjectionPlan, ComputeBlock, ComputeNode, ComputeOutputImage, ComputeOutputPlacement,
    IndexIntervals, ScalarProgramOutputPlacement, SolveProblem, validate_indices,
    validate_projection_block_shape, validate_unique_indices,
};
use std::ops::ControlFlow;

pub(crate) fn compact_source_rows(
    source: &crate::ComputeBlock,
) -> Result<Option<IndexIntervals>, SolveProblemShapeContractError> {
    let mut rows = IndexIntervals::default();
    let result = source
        .checked_source_view("continuous.implicit_rhs")?
        .visit_output_placements(|placement| {
            let image = match placement.image() {
                ComputeOutputImage::Contiguous(range) => {
                    IndexIntervals::range(range.start, range.end)
                }
                ComputeOutputImage::Explicit(indices) => {
                    IndexIntervals::of(indices.iter().copied())
                }
                ComputeOutputImage::ProgramRanges(entries) => {
                    let mut image = IndexIntervals::default();
                    for entry in *entries {
                        image = image.union(&placement_rows(entry));
                    }
                    image
                }
                ComputeOutputImage::Affine {
                    domain, output_map, ..
                } => {
                    let Ok(Some(range)) = output_map.dense_ordered_range(domain) else {
                        return ControlFlow::Break(());
                    };
                    IndexIntervals::range(range.start, range.end)
                }
            };
            rows = rows.union(&image);
            ControlFlow::Continue(())
        })?;
    Ok(matches!(result, ControlFlow::Continue(())).then_some(rows))
}

fn placement_rows(entry: &ScalarProgramOutputPlacement) -> IndexIntervals {
    entry
        .segments()
        .fold(IndexIntervals::default(), |rows, segment| {
            let image = match segment {
                ScalarOutputSegmentRef::Range(range) => {
                    IndexIntervals::range(range.start, range.end)
                }
                ScalarOutputSegmentRef::Explicit(indices) => {
                    IndexIntervals::of(indices.iter().copied())
                }
            };
            rows.union(&image)
        })
}

pub(crate) fn validate_root_inventory(
    problem: &SolveProblem,
) -> Result<(), SolveProblemShapeContractError> {
    let system = &problem.continuous;
    let shared = system
        .implicit_row_targets
        .shares_projection_owner(&system.algebraic_projection_plan.blocks);
    let mut rows = IndexIntervals::default();
    let mut targets = IndexIntervals::default();
    let mut affine_rows = IndexIntervals::default();
    for stage in system.algebraic_projection_plan.blocks.stages() {
        let (stage_rows, stage_targets) = checked_stage_inventory(problem, stage, shared)?;
        if matches!(stage, ProjectionStage::SingletonAffineRun { .. }) {
            affine_rows = affine_rows.union(&stage_rows);
        }
        rows = rows.union(&stage_rows);
        targets = targets.union(&stage_targets);
    }
    if !affine_rows.is_empty() {
        check_affine_writers(&system.residual, "continuous.residual", &affine_rows)?;
        check_affine_writers(
            &system.implicit_rhs,
            "continuous.implicit_rhs",
            &affine_rows,
        )?;
    }
    if !shared {
        for row in 0..system.implicit_row_targets.len() {
            if system.implicit_row_targets.target_at(row).is_some() && !rows.contains(row) {
                return Err(stage_error(
                    "continuous implicit target has no correlated projection row",
                ));
            }
        }
    }
    let produced = match compact_source_rows(&system.implicit_rhs)? {
        Some(rows) => rows,
        None if system
            .algebraic_projection_plan
            .blocks
            .stages()
            .iter()
            .all(|stage| matches!(stage, ProjectionStage::Explicit(_))) =>
        {
            IndexIntervals::of(
                system
                    .implicit_rhs
                    .produced_output_indices("continuous.implicit_rhs")?,
            )
        }
        None => {
            return Err(stage_error(
                "admitted compact projection source has an unsupported output image",
            ));
        }
    };
    let state_count = problem.solve_layout.state_scalar_count();
    let required_end = state_count
        .checked_add(problem.solve_layout.algebraic_scalar_count())
        .ok_or_else(stage_overflow)?;
    if produced != rows
        || !IndexIntervals::range(state_count, required_end).is_subset(&targets)
        || !targets.is_subset(&IndexIntervals::range(
            state_count,
            problem.solve_layout.solver_scalar_count(),
        ))
    {
        return Err(stage_error(&format!(
            "continuous implicit produced outputs {produced:?} and correlated projection inventory {rows:?}/{targets:?} do not cover required algebraic Y {state_count}..{required_end}"
        )));
    }
    Ok(())
}

fn check_affine_writers(
    source: &ComputeBlock,
    context: &'static str,
    affine_rows: &IndexIntervals,
) -> Result<(), SolveProblemShapeContractError> {
    let mut claimed = IndexIntervals::default();
    let result = source
        .checked_source_view(context)?
        .visit_output_placements(|placement| {
            match claim_placement(placement.image(), affine_rows, &mut claimed, context) {
                Ok(None) => ControlFlow::Continue(()),
                Ok(Some(index)) => {
                    ControlFlow::Break(SolveProblemShapeContractError::DuplicateIndex {
                        context,
                        index,
                        span: placement_span(&placement, index),
                    })
                }
                Err(error) => ControlFlow::Break(error),
            }
        })?;
    match result {
        ControlFlow::Continue(()) => Ok(()),
        ControlFlow::Break(error) => Err(error),
    }
}

fn claim_placement(
    image: &ComputeOutputImage<'_>,
    affine_rows: &IndexIntervals,
    claimed: &mut IndexIntervals,
    context: &'static str,
) -> Result<Option<usize>, SolveProblemShapeContractError> {
    let mut claim_segment = |segment: ScalarOutputSegmentRef<'_>| match segment {
        ScalarOutputSegmentRef::Range(range) => claim_rows(
            claimed,
            IndexIntervals::range(range.start, range.end),
            affine_rows,
        ),
        ScalarOutputSegmentRef::Explicit(indices) => indices.iter().copied().find(|&row| {
            if !affine_rows.contains(row) {
                return false;
            }
            let duplicate = claimed.contains(row);
            claimed.insert(row);
            duplicate
        }),
    };
    Ok(match image {
        ComputeOutputImage::Contiguous(range) => {
            claim_segment(ScalarOutputSegmentRef::Range(range))
        }
        ComputeOutputImage::Explicit(indices) => {
            claim_segment(ScalarOutputSegmentRef::Explicit(indices))
        }
        ComputeOutputImage::ProgramRanges(entries) => entries
            .iter()
            .flat_map(|entry| entry.segments())
            .find_map(claim_segment),
        ComputeOutputImage::Affine {
            domain,
            output_map,
            span,
            ..
        } => {
            let unproved = || {
                stage_error(&format!(
                    "cannot prove disjoint {context} affine projection writes at {span:?}"
                ))
            };
            if let Some(range) = output_map
                .dense_ordered_range(domain)
                .map_err(|_| unproved())?
            {
                return Ok(claim_segment(ScalarOutputSegmentRef::Range(&range)));
            }
            let bounds = output_map.output_span(domain).map_err(|_| unproved())?;
            if IndexIntervals::range(bounds.start, bounds.end)
                .intersection(affine_rows)
                .is_empty()
            {
                return Ok(None);
            }
            let image = output_map
                .checked_ordinal_image(domain)
                .map_err(|_| unproved())?
                .ok_or_else(unproved)?;
            claim_rows(
                claimed,
                IndexIntervals::of_intervals(image.intervals()),
                affine_rows,
            )
        }
    })
}

fn claim_rows(
    claimed: &mut IndexIntervals,
    image: IndexIntervals,
    affine_rows: &IndexIntervals,
) -> Option<usize> {
    let image = image.intersection(affine_rows);
    let overlap = claimed.intersection(&image);
    *claimed = claimed.union(&image);
    overlap.iter().next()
}

fn placement_span(
    placement: &ComputeOutputPlacement<'_>,
    index: usize,
) -> Option<rumoca_core::Span> {
    match placement.node() {
        ComputeNode::ScalarPrograms(block) => {
            let local = match placement.image() {
                ComputeOutputImage::Contiguous(range) => index - range.start,
                _ => index,
            };
            block.span_for_output(local)
        }
        ComputeNode::Map { span, .. }
        | ComputeNode::AffineStencil { span, .. }
        | ComputeNode::MatMul { span, .. }
        | ComputeNode::LinSolve { span, .. } => Some(*span),
    }
}

fn checked_stage_inventory(
    problem: &SolveProblem,
    stage: &ProjectionStage,
    shared: bool,
) -> Result<(IndexIntervals, IndexIntervals), SolveProblemShapeContractError> {
    let system = &problem.continuous;
    Ok(match stage {
        ProjectionStage::Explicit(block) => {
            for (&row, &target) in block.rows.iter().zip(&block.y_indices) {
                if system.implicit_row_targets.target_at(row) != Some(crate::scalar_slot_y(target))
                {
                    return Err(stage_error(
                        "continuous implicit projection row/target pair disagrees with its target owner",
                    ));
                }
            }
            (
                IndexIntervals::of(block.rows.iter().copied()),
                IndexIntervals::of(block.y_indices.iter().copied()),
            )
        }
        ProjectionStage::SingletonDeclarationRun {
            first_row, storage, ..
        } => {
            if !shared {
                return Err(stage_error(
                    "ranged implicit targets do not share their actual projection owner",
                ));
            }
            stage
                .checked_native_run(&system.implicit_rhs, &problem.solve_layout, &problem.layout)
                .map_err(|error| stage_error(&error.to_string()))?;
            let ScalarSlot::Y { index, .. } = storage.base else {
                return Err(stage_error("projection run is not Y storage"));
            };
            let row_end = first_row
                .checked_add(storage.scalar_count)
                .ok_or_else(stage_overflow)?;
            let target_end = index
                .checked_add(storage.scalar_count)
                .ok_or_else(stage_overflow)?;
            (
                IndexIntervals::range(*first_row, row_end),
                IndexIntervals::range(index, target_end),
            )
        }
        ProjectionStage::SingletonAffineRun {
            first_row,
            declaration,
            target,
        } => {
            if !shared {
                return Err(stage_error(
                    "affine targets do not share their projection owner",
                ));
            }
            let range = target.range();
            let row_end = first_row
                .checked_add(target.row_count())
                .ok_or_else(stage_overflow)?;
            let storage = problem
                .solve_layout
                .variable_storage_runs
                .get(*declaration)
                .ok_or_else(|| stage_error("affine projection declaration is absent"))?;
            let ScalarSlot::Y { index, byte_offset } = storage.base else {
                return Err(stage_error("affine projection storage is not Y"));
            };
            let end = index
                .checked_add(storage.scalar_count)
                .ok_or_else(stage_overflow)?;
            if index.checked_mul(8) != Some(byte_offset) || range.start < index || range.end > end {
                return Err(stage_error(
                    "affine projection does not match its source and declaration",
                ));
            }
            target.bind_source(
                *first_row..row_end,
                *declaration,
                &system.residual,
                &problem.layout,
            )?;
            (
                IndexIntervals::range(*first_row, row_end),
                target.target_indices(),
            )
        }
    })
}

pub(crate) fn validate_projection_plan(
    context: &'static str,
    plan: &AlgebraicProjectionPlan,
    row_upper_bound: usize,
    y_upper_bound: usize,
) -> Result<(), SolveProblemShapeContractError> {
    let mut rows_seen = IndexIntervals::default();
    let mut unknowns_seen = IndexIntervals::default();
    for stage in plan.blocks.stages() {
        let (rows, unknowns) = match stage {
            ProjectionStage::Explicit(block) => {
                validate_projection_block_shape(context, block.rows.len(), block.y_indices.len())?;
                validate_indices(context, &block.rows, row_upper_bound)?;
                validate_indices(context, &block.y_indices, y_upper_bound)?;
                validate_unique_indices(context, &block.rows)?;
                validate_unique_indices(context, &block.y_indices)?;
                (
                    IndexIntervals::of(block.rows.iter().copied()),
                    IndexIntervals::of(block.y_indices.iter().copied()),
                )
            }
            ProjectionStage::SingletonDeclarationRun {
                first_row, storage, ..
            } => {
                let ScalarSlot::Y { index, .. } = storage.base else {
                    return Err(SolveProblemShapeContractError::ContinuousRefreshOwner {
                        detail: "projection run requires Y storage".into(),
                    });
                };
                let row_end = first_row.checked_add(storage.scalar_count);
                let target_end = index.checked_add(storage.scalar_count);
                let (Some(row_end), Some(target_end)) = (row_end, target_end) else {
                    return Err(SolveProblemShapeContractError::ContinuousRefreshOwner {
                        detail: "projection run overflows host range".into(),
                    });
                };
                if storage.scalar_count == 0 {
                    return Err(SolveProblemShapeContractError::ContinuousRefreshOwner {
                        detail: "projection run is empty".into(),
                    });
                }
                validate_indices(context, &[row_end - 1], row_upper_bound)?;
                validate_indices(context, &[target_end - 1], y_upper_bound)?;
                (
                    IndexIntervals::range(*first_row, row_end),
                    IndexIntervals::range(index, target_end),
                )
            }
            ProjectionStage::SingletonAffineRun {
                first_row, target, ..
            } => {
                let targets = target.range();
                let row_end = first_row.checked_add(target.row_count()).ok_or_else(|| {
                    SolveProblemShapeContractError::ContinuousRefreshOwner {
                        detail: "affine projection run overflows host range".into(),
                    }
                })?;
                validate_indices(context, &[row_end - 1], row_upper_bound)?;
                validate_indices(context, &[targets.end - 1], y_upper_bound)?;
                (
                    IndexIntervals::range(*first_row, row_end),
                    target.target_indices(),
                )
            }
        };
        for overlap in [
            rows_seen.intersection(&rows),
            unknowns_seen.intersection(&unknowns),
        ] {
            if let Some(index) = overlap.iter().next() {
                return Err(SolveProblemShapeContractError::DuplicateIndex {
                    context,
                    index,
                    span: None,
                });
            }
        }
        rows_seen = rows_seen.union(&rows);
        unknowns_seen = unknowns_seen.union(&unknowns);
    }
    Ok(())
}
