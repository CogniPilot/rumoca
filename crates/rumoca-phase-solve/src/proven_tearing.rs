//! Tearing over proven causal coefficients (SPEC_0043 §4).
//!
//! A causal step divides by its isolated coefficient on every call, so it is
//! admissible only with a construction proof that the coefficient is bounded
//! away from zero. A block whose structural tearing uses a step without such a
//! proof is torn again over the proven candidates alone, so an alternative
//! causal step replaces it where one exists; a step that still has none is
//! promoted to a tear when the refresh plan is built.

use std::collections::HashSet;

use rumoca_eval_solve::refresh_plan::causal_step_is_proven;
use rumoca_eval_solve::{EvalSolveError, PreparedScalarProgramBlock};
use rumoca_ir_solve as solve;

/// Re-tear every block whose tearing isolates a variable without a proof.
pub(crate) fn retear_unproven_blocks(
    problem: &mut solve::SolveProblem,
) -> Result<(), EvalSolveError> {
    let blocks = &problem.continuous.algebraic_projection_plan.blocks;
    if blocks
        .explicit_blocks()
        .filter_map(|block| block.tearing.as_ref())
        .all(|tearing| tearing.causal_steps.is_empty())
    {
        return Ok(());
    }
    let prepared = PreparedScalarProgramBlock::new(
        rumoca_eval_solve::to_scalar_program_projection(&problem.continuous.implicit_rhs)?
            .into_block(),
    )?;
    let blocks = &problem.continuous.algebraic_projection_plan.blocks;
    let targets_shared = problem
        .continuous
        .implicit_row_targets
        .shares_projection_owner(blocks);
    let rewritten = blocks.map_explicit_blocks(|block| {
        retear_block(block, &prepared);
        Ok::<_, EvalSolveError>(())
    })?;
    if targets_shared {
        problem.continuous.implicit_row_targets =
            solve::ImplicitRowTargets::from_projection(&rewritten);
    }
    problem.continuous.algebraic_projection_plan.blocks = rewritten;
    Ok(())
}

fn retear_block(
    block: &mut solve::AlgebraicProjectionBlock,
    prepared: &PreparedScalarProgramBlock,
) {
    let Some(tearing) = block.tearing.as_ref() else {
        return;
    };
    if tearing
        .causal_steps
        .iter()
        .all(|step| causal_step_is_proven(prepared, step.row, step.y_index))
    {
        return;
    }
    // Promoting the unproven steps keeps the issued tearing valid with this
    // many tears; the re-tearing replaces it only when it needs no more.
    let promoted = tearing.tear_y_indices.len()
        + tearing
            .causal_steps
            .iter()
            .filter(|step| !causal_step_is_proven(prepared, step.row, step.y_index))
            .count();
    tear_block(block, prepared, Some(promoted));
}

/// Tear `block` over its proven causal candidates, unless the tearing would
/// need more than `max_tears` tear variables.
fn tear_block(
    block: &mut solve::AlgebraicProjectionBlock,
    prepared: &PreparedScalarProgramBlock,
    max_tears: Option<usize>,
) {
    let Some((eq_unknowns, candidates)) = block_incidence(block, prepared) else {
        return;
    };
    if let Some(result) = rumoca_phase_structural::tear_algebraic_loop_with_causal_candidates(
        block.rows.len(),
        &eq_unknowns,
        &candidates,
    ) && max_tears.is_none_or(|max| result.tear_var_local_indices.len() <= max)
    {
        block.tearing = Some(crate::lower::solve_block_tearing(
            &result,
            &block.rows,
            &block.y_indices,
        ));
    }
}

/// Per row of a block, its unknowns by value and, among them, the ones it
/// isolates with a proven coefficient (the tearing's incidence and candidates).
type BlockIncidence = (Vec<HashSet<usize>>, Vec<HashSet<usize>>);

/// Each row's unknowns in the block by value, and among them the ones it
/// isolates with a proven coefficient; `None` for a non-square block.
fn block_incidence(
    block: &solve::AlgebraicProjectionBlock,
    prepared: &PreparedScalarProgramBlock,
) -> Option<BlockIncidence> {
    let n = block.rows.len();
    if block.y_indices.len() != n {
        return None;
    }
    // One dependency analysis per row serves every unknown of the block.
    let reads = |row: usize| {
        prepared
            .row_output_position(row)
            .and_then(|(program, output)| {
                Some(solve::output_y_reads(
                    prepared.block().program(program)?,
                    output,
                ))
            })
            .unwrap_or(solve::OutputYReads::Absent)
    };
    let mut eq_unknowns = vec![HashSet::new(); n];
    let mut candidates = vec![HashSet::new(); n];
    for (equation, &row) in block.rows.iter().enumerate() {
        let row_reads = reads(row);
        for (unknown, &y_index) in block.y_indices.iter().enumerate() {
            if !row_reads.contains(y_index) {
                continue;
            }
            eq_unknowns[equation].insert(unknown);
            if causal_step_is_proven(prepared, row, y_index) {
                candidates[equation].insert(unknown);
            }
        }
    }
    Some((eq_unknowns, candidates))
}

/// Tear each coupled block the execution-order pass created by merging an
/// execution-read cycle (`coupled_rows`, the rows the pass reports). The merge
/// gives it no tearing, and Newton over every unknown of the union converges
/// less reliably than the torn blocks it joined; it is torn over proven causal
/// candidates like every structural block. No other block is touched.
pub(crate) fn tear_merged_blocks(
    problem: &mut solve::SolveProblem,
    coupled_rows: &[Vec<usize>],
) -> Result<(), EvalSolveError> {
    if coupled_rows.is_empty() {
        return Ok(());
    }
    let prepared = PreparedScalarProgramBlock::new(
        rumoca_eval_solve::to_scalar_program_projection(&problem.continuous.implicit_rhs)?
            .into_block(),
    )?;
    let blocks = &problem.continuous.algebraic_projection_plan.blocks;
    let targets_shared = problem
        .continuous
        .implicit_row_targets
        .shares_projection_owner(blocks);
    let rewritten = blocks.map_explicit_blocks(|block| {
        if coupled_rows.contains(&block.rows) {
            tear_block(block, &prepared, None);
        }
        Ok::<_, EvalSolveError>(())
    })?;
    if targets_shared {
        problem.continuous.implicit_row_targets =
            solve::ImplicitRowTargets::from_projection(&rewritten);
    }
    problem.continuous.algebraic_projection_plan.blocks = rewritten;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use solve::{BinaryOp, LinearOp};

    /// `y0 - y1 - 1 = 0` and `y1 - 2*y0 = 0` as one untorn coupled block,
    /// the shape the execution-order pass gives a merged cycle.
    fn coupled_problem() -> solve::SolveProblem {
        let programs = vec![
            vec![
                LinearOp::LoadY { dst: 0, index: 0 },
                LinearOp::LoadY { dst: 1, index: 1 },
                LinearOp::Binary {
                    dst: 2,
                    op: BinaryOp::Sub,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::Const { dst: 3, value: 1.0 },
                LinearOp::Binary {
                    dst: 4,
                    op: BinaryOp::Sub,
                    lhs: 2,
                    rhs: 3,
                },
                LinearOp::StoreOutput { src: 4 },
            ],
            vec![
                LinearOp::LoadY { dst: 0, index: 1 },
                LinearOp::Const { dst: 1, value: 2.0 },
                LinearOp::LoadY { dst: 2, index: 0 },
                LinearOp::Binary {
                    dst: 3,
                    op: BinaryOp::Mul,
                    lhs: 1,
                    rhs: 2,
                },
                LinearOp::Binary {
                    dst: 4,
                    op: BinaryOp::Sub,
                    lhs: 0,
                    rhs: 3,
                },
                LinearOp::StoreOutput { src: 4 },
            ],
        ];
        let source = solve::ScalarProgramBlock::with_program_spans(
            programs,
            vec![solve::source_span_from_offsets(1, 0, 1); 2],
        )
        .unwrap();
        let blocks = solve::ProjectionBlocks::from_stages(vec![solve::ProjectionStage::Explicit(
            solve::AlgebraicProjectionBlock {
                rows: vec![0, 1],
                y_indices: vec![0, 1],
                tearing: None,
                alternate_charts: Vec::new(),
            },
        )])
        .unwrap();
        let mut problem = solve::SolveProblem::default();
        problem.continuous.implicit_row_targets =
            solve::ImplicitRowTargets::from_projection(&blocks);
        problem.continuous.algebraic_projection_plan.blocks = blocks;
        problem.continuous.implicit_rhs = solve::ComputeBlock::from_scalar_program_block(source);
        problem
    }

    fn tearing(problem: &solve::SolveProblem) -> Option<&solve::BlockTearing> {
        problem
            .continuous
            .algebraic_projection_plan
            .blocks
            .explicit_blocks()
            .next()
            .unwrap()
            .tearing
            .as_ref()
    }

    /// A block the order pass created is torn: one tear and one proven
    /// causal step instead of Newton over both unknowns.
    #[test]
    fn a_block_the_merge_created_is_torn() {
        let mut problem = coupled_problem();
        tear_merged_blocks(&mut problem, &[vec![0, 1]]).unwrap();
        let tearing = tearing(&problem).expect("the merged block is torn");
        assert_eq!(tearing.tear_y_indices.len(), 1);
        assert_eq!(tearing.causal_steps.len(), 1);
    }

    /// A block the pass did not create keeps its issued form, so a plan
    /// without a merged cycle is unchanged.
    #[test]
    fn a_block_the_pass_did_not_create_is_untouched() {
        let mut problem = coupled_problem();
        tear_merged_blocks(&mut problem, &[]).unwrap();
        assert!(tearing(&problem).is_none());
    }
}
