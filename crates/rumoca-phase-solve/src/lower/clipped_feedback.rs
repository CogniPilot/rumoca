//! Lower a single clipped affine feedback coordinate to an explicit assignment.
//! Keep the original DAE residual as the independent equation oracle. Only the
//! executable implicit RHS and its matching change, together, before refresh
//! owners or sensitivities are constructed.
mod arithmetic;
mod substitution;
use crate::LowerError;
use crate::layout::{StorageClass, VariableSlot};
use arithmetic::Expr;
use rumoca_ir_dae as dae;
use rumoca_ir_solve as solve;
use solve::{AlgebraicProjectionBlock, ComputeNode, ProjectionStage, ScalarOutputPlacementView};
use std::collections::{HashMap, HashSet};

pub(super) fn reduce<'d>(
    view: dae::DaeView<'d>,
    slots: &[VariableSlot],
    rhs: &mut solve::ComputeBlock,
    plan: &mut solve::AlgebraicProjectionPlan,
    targets: &mut solve::ImplicitRowTargets,
) -> Result<(), LowerError> {
    // Apply the algebraic identity to the final matched coordinates, after
    // coefficient proofs have selected the causal steps for this block.
    let candidates = plan
        .blocks
        .explicit_blocks()
        .filter(|b| eligible_tearing(b).is_some());
    let needed: HashSet<_> = candidates.flat_map(|b| b.rows.iter().copied()).collect();
    if needed.is_empty() {
        return Ok(());
    }
    let locations = scalar_rows(rhs, &needed);
    let bounds = declared_signs(view, slots);
    let mut replacements = HashMap::new();
    let mut splits = HashMap::new();
    for (index, stage) in plan.blocks.stages().iter().enumerate() {
        let ProjectionStage::Explicit(block) = stage else {
            continue;
        };
        let Some(tear) = eligible_tearing(block) else {
            continue;
        };
        let program = |row: &usize| {
            let &(n, i) = locations.get(row)?;
            let ComputeNode::ScalarPrograms(b) = &rhs.nodes[n] else {
                return None;
            };
            b.program(i)
        };
        if let Some(ops) =
            substitution::reduce(block, tear, program, &|expr| bounds.get(&expr).copied())
        {
            let row = tear.residual_rows[0];
            replacements.insert(locations[&row], ops);
            let order = std::iter::once((row, tear.tear_y_indices[0]))
                .chain(tear.causal_steps.iter().map(|s| (s.row, s.y_index)));
            splits.insert(
                index,
                order
                    .map(|(r, y)| {
                        ProjectionStage::Explicit(AlgebraicProjectionBlock {
                            rows: vec![r],
                            y_indices: vec![y],
                            ..Default::default()
                        })
                    })
                    .collect::<Vec<_>>(),
            );
        }
    }
    if splits.is_empty() {
        return Ok(());
    }
    for (n, node) in rhs.nodes.iter_mut().enumerate() {
        let ComputeNode::ScalarPrograms(block) = node else {
            continue;
        };
        if !replacements.keys().any(|&(node, _)| node == n) {
            continue;
        }
        let programs = block
            .programs()
            .iter()
            .enumerate()
            .map(|(i, p)| replacements.remove(&(n, i)).unwrap_or_else(|| p.clone()))
            .collect();
        let spans = block.program_spans().to_vec();
        let new = match block.output_placements() {
            ScalarOutputPlacementView::Dense { .. } => {
                solve::ScalarProgramBlock::with_program_spans(programs, spans)
            }
            ScalarOutputPlacementView::Explicit(indices) => {
                solve::ScalarProgramBlock::with_output_indices(programs, spans, indices.to_vec())
            }
            ScalarOutputPlacementView::ProgramRanges(ranges) => {
                solve::ScalarProgramBlock::with_program_output_placements(
                    programs,
                    spans,
                    ranges.to_vec(),
                )
            }
        }?;
        *block = new.with_program_occurrences(
            (0..block.row_count())
                .map(|i| block.program_occurrence(i))
                .collect(),
        )?;
    }
    let stages = std::mem::take(&mut plan.blocks)
        .into_stage_inputs()
        .into_iter()
        .enumerate()
        .flat_map(|(i, s)| splits.remove(&i).unwrap_or_else(|| vec![s]))
        .collect();
    plan.blocks = solve::ProjectionBlocks::from_stages(stages)?;
    *targets = solve::ImplicitRowTargets::from_projection(&plan.blocks);
    Ok(())
}

fn scalar_rows(
    rhs: &solve::ComputeBlock,
    needed: &HashSet<usize>,
) -> HashMap<usize, (usize, usize)> {
    let mut locations = HashMap::new();
    for (n, node) in rhs.nodes.iter().enumerate() {
        let ComputeNode::ScalarPrograms(block) = node else {
            continue;
        };
        // A dense node in a composite block has node-local output ordinals.
        if rhs.nodes.len() > 1 && block.uses_local_contiguous_output_indices() {
            continue;
        }
        for i in 0..block.row_count() {
            if let Some(range) = block.program_contiguous_output_range(i)
                && range.len() == 1
                && needed.contains(&range.start)
            {
                locations.insert(range.start, (n, i));
            }
        }
    }
    locations
}

// The tearing of a block this reduction applies to: one tear variable, one
// residual row, and a causal step for every other row.
fn eligible_tearing(b: &AlgebraicProjectionBlock) -> Option<&solve::BlockTearing> {
    if !b.alternate_charts.is_empty() {
        return None;
    }
    b.tearing.as_ref().filter(|t| {
        t.tear_y_indices.len() == 1
            && t.residual_rows.len() == 1
            && t.causal_steps.len() + 1 == b.rows.len()
    })
}

// Only unconditional numeric declaration bounds are evidence. A default
// binding on a tunable parameter may be overridden after compilation.
fn declared_signs<'d>(
    view: dae::DaeView<'d>,
    slots: &[VariableSlot],
) -> HashMap<Expr, (bool, bool)> {
    let number = |bound: Option<dae::ExprId<'d>>| match view.expression(bound?)?.operation() {
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Real(x)) => Some(*x),
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(x)) => Some(*x as f64),
        _ => None,
    };
    let mut bounds = HashMap::new();
    for (id, var) in view.variables() {
        let sign = if let Some(lo) = number(var.minimum()).filter(|x| x.is_finite() && *x >= 0.) {
            (false, lo > 0.)
        } else if let Some(hi) = number(var.maximum()).filter(|x| x.is_finite() && *x <= 0.) {
            (true, hi < 0.)
        } else {
            continue;
        };
        let slot = slots[id.index() as usize];
        if slot.count == 1 {
            bounds.insert(
                match slot.storage {
                    StorageClass::Y => Expr::Y(slot.base),
                    StorageClass::P => Expr::P(slot.base),
                },
                sign,
            );
        }
    }
    bounds
}
