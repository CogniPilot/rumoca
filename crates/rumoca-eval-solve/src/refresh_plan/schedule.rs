use std::collections::{BTreeMap, BTreeSet};

use rumoca_ir_solve as solve;

use super::{AlgebraicRefreshRow, RefreshRowSelection, RefreshStage};

pub(super) fn build_refresh_stages(
    plan: &solve::AlgebraicProjectionPlan,
    block_indices: &[usize],
    rows: &[AlgebraicRefreshRow],
    static_rows: &RefreshRowSelection,
    causal_solution_certified: bool,
    mut dependencies: impl FnMut(&AlgebraicRefreshRow, &BTreeMap<usize, usize>) -> Option<Vec<usize>>,
) -> Result<Vec<RefreshStage>, solve::ContinuousRefreshConstructionError> {
    let mut stages = Vec::new();
    let mut assignments = Vec::new();
    let targets = plan
        .blocks
        .scalar_blocks()
        .iter()
        .flat_map(|block| block.y_indices.iter().copied())
        .map(|target| (target, target))
        .collect::<BTreeMap<_, _>>();
    let mut available = BTreeSet::new();
    let exact = ExactBlockRows::new(rows, static_rows);
    let static_targets = &exact.static_targets;
    if causal_solution_certified {
        push_causal_seed_sweep(&mut stages, rows, static_targets)?;
    }
    for (local_block_index, block) in plan.blocks.scalar_blocks().iter().enumerate() {
        // A certified causal order already proves a singleton's inputs; every
        // other exact block needs them assigned before it.
        if let Some(group) = exact.of(block)
            && ((causal_solution_certified && group.len() == 1)
                || group.iter().all(|&row| {
                    dependencies(&rows[row], &targets)
                        .is_some_and(|inputs| inputs.iter().all(|input| available.contains(input)))
                }))
        {
            assignments.extend(group);
            available.extend(block.y_indices.iter().copied());
            continue;
        }
        flush_assignments(
            &mut stages,
            &mut assignments,
            rows,
            static_targets,
            causal_solution_certified,
        )?;
        stages.push(RefreshStage::ProjectionBlock {
            seed_sequence: Default::default(),
            block_index: block_indices
                .get(local_block_index)
                .copied()
                .unwrap_or(local_block_index),
            plan: solve::AlgebraicProjectionPlan {
                blocks: (vec![block.clone()]).into(),
            },
            seed_rows: projection_seed_rows(block, rows)?,
        });
        available.extend(block.y_indices.iter().copied());
    }
    flush_assignments(
        &mut stages,
        &mut assignments,
        rows,
        static_targets,
        causal_solution_certified,
    )?;
    Ok(stages)
}

fn push_causal_seed_sweep(
    stages: &mut Vec<RefreshStage>,
    rows: &[AlgebraicRefreshRow],
    static_targets: &std::collections::BTreeSet<usize>,
) -> Result<(), solve::ContinuousRefreshConstructionError> {
    if rows.is_empty() {
        return Ok(());
    }
    let (static_rows, dynamic_rows) = rows
        .iter()
        .enumerate()
        .partition::<Vec<_>, _>(|(_, row)| static_targets.contains(&row.target_index()));
    stages.push(RefreshStage::CausalSeedSweep {
        static_sequence: Default::default(),
        dynamic_sequence: Default::default(),
        static_rows: RefreshRowSelection::checked(
            rows.len(),
            static_rows.into_iter().map(|(index, _)| index),
        )?,
        dynamic_rows: RefreshRowSelection::checked(
            rows.len(),
            dynamic_rows.into_iter().map(|(index, _)| index),
        )?,
    });
    Ok(())
}

/// The warm-start rows of a projection stage: the certified exact assignments
/// of its block unknowns whose coefficient is a construction constant. A row
/// that isolates its target through a solver-value
/// coefficient (`frame_b.R.T = R_rel.T*frame_a.R.T` solved for `R_rel.T[1,1]`
/// through `frame_a.R.T[1,1]`) is no seed: that coefficient can vanish, which
/// would make the seed singular on every call. Its target keeps its incoming
/// value for the block's projection.
fn projection_seed_rows(
    block: &solve::AlgebraicProjectionBlock,
    rows: &[AlgebraicRefreshRow],
) -> Result<RefreshRowSelection, solve::ContinuousRefreshConstructionError> {
    let block_targets = block
        .y_indices
        .iter()
        .copied()
        .collect::<std::collections::BTreeSet<_>>();
    RefreshRowSelection::checked(
        rows.len(),
        rows.iter()
            .enumerate()
            .filter(|(_, row)| {
                block_targets.contains(&row.target_index())
                    && row.exact_assignment_certified()
                    && row
                        .assignment_shape()
                        .is_some_and(solve::TargetAssignmentShape::constant_coefficient)
            })
            .map(|(index, _)| index),
    )
}

/// The exact-assignment facts of a row set, from which the stage builder and a
/// dependency closure both decide whether a block is assigned from its rows.
pub(super) struct ExactBlockRows<'a> {
    rows: &'a [AlgebraicRefreshRow],
    exact_rows: BTreeMap<(usize, usize), usize>,
    pub(super) static_targets: BTreeSet<usize>,
}

impl<'a> ExactBlockRows<'a> {
    pub(super) fn new(rows: &'a [AlgebraicRefreshRow], static_rows: &RefreshRowSelection) -> Self {
        let exact_rows = rows
            .iter()
            .enumerate()
            .filter(|(_, row)| row.exact_assignment_certified())
            .map(|(index, row)| ((row.equation_index(), row.target_index()), index))
            .collect();
        let static_targets = static_rows
            .indices()
            .iter()
            .filter_map(|index| usize::try_from(*index).ok())
            .filter_map(|index| rows.get(index))
            .map(AlgebraicRefreshRow::target_index)
            .collect();
        Self {
            rows,
            exact_rows,
            static_targets,
        }
    }

    /// The rows that assign `block` exactly, a certified singleton or a fused
    /// call group in output order, or `None` when the block is projected.
    pub(super) fn of(&self, block: &solve::AlgebraicProjectionBlock) -> Option<Vec<usize>> {
        exact_singleton_row(block, &self.exact_rows)
            .map(|row| vec![row])
            .or_else(|| exact_fused_rows(block, &self.exact_rows, self.rows, &self.static_targets))
    }
}

fn exact_singleton_row(
    block: &solve::AlgebraicProjectionBlock,
    exact_rows: &BTreeMap<(usize, usize), usize>,
) -> Option<usize> {
    let [equation_index] = block.rows.as_slice() else {
        return None;
    };
    let [target_index] = block.y_indices.as_slice() else {
        return None;
    };
    exact_rows.get(&(*equation_index, *target_index)).copied()
}

/// A structurally coupled block can consist of direct projections of one
/// fused program. Select its complete paired outputs in source order. The
/// caller proves that none of their evaluated prefixes needs a block output.
fn exact_fused_rows(
    block: &solve::AlgebraicProjectionBlock,
    exact_rows: &BTreeMap<(usize, usize), usize>,
    rows: &[AlgebraicRefreshRow],
    static_targets: &BTreeSet<usize>,
) -> Option<Vec<usize>> {
    if block.rows.len() < 2 || block.rows.len() != block.y_indices.len() {
        return None;
    }
    let mut selected = block
        .rows
        .iter()
        .copied()
        .zip(block.y_indices.iter().copied())
        .map(|pair| exact_rows.get(&pair).copied())
        .collect::<Option<Vec<_>>>()?;
    // Block order is the BLT matching's, not the program's: put the rows in
    // output order; the strict check below still refuses a repeated output.
    selected.sort_unstable_by_key(|&index| rows[index].output_offset());
    let first = &rows[selected[0]];
    let is_static = static_targets.contains(&first.target_index());
    let is_direct_source_order = selected.iter().map(|&index| &rows[index]).all(|row| {
        row.source() == first.source()
            && row.direct_assignment_certified()
            && static_targets.contains(&row.target_index()) == is_static
    }) && selected
        .windows(2)
        .all(|pair| rows[pair[0]].output_offset() < rows[pair[1]].output_offset());
    is_direct_source_order.then_some(selected)
}

fn flush_assignments(
    stages: &mut Vec<RefreshStage>,
    assignments: &mut Vec<usize>,
    rows: &[AlgebraicRefreshRow],
    static_targets: &std::collections::BTreeSet<usize>,
    causal_solution_certified: bool,
) -> Result<(), solve::ContinuousRefreshConstructionError> {
    if assignments.is_empty() {
        return Ok(());
    }
    let mut ordered_assignments = std::mem::take(assignments);
    // A certified seed order can be stricter than the simultaneous BLT order
    // for outputs of one compact call. Otherwise admission proved each row's
    // inputs available in BLT order, and that proved order must be retained.
    if causal_solution_certified {
        ordered_assignments.sort_unstable();
    }
    let (static_rows, dynamic_rows) = ordered_assignments
        .into_iter()
        .partition::<Vec<_>, _>(|index| static_targets.contains(&rows[*index].target_index()));
    stages.push(RefreshStage::ExactAssignments {
        static_sequence: Default::default(),
        dynamic_sequence: Default::default(),
        static_rows: RefreshRowSelection::checked(rows.len(), static_rows)?,
        dynamic_rows: RefreshRowSelection::checked(rows.len(), dynamic_rows)?,
    });
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn exact_row(index: usize) -> AlgebraicRefreshRow {
        exact_row_for_target(index, index)
    }

    fn exact_row_for_target(equation_index: usize, target_index: usize) -> AlgebraicRefreshRow {
        exact_row_at(equation_index, target_index, equation_index, 0)
    }

    fn exact_row_at(
        equation_index: usize,
        target_index: usize,
        program: usize,
        output_offset: usize,
    ) -> AlgebraicRefreshRow {
        AlgebraicRefreshRow::checked(solve::AlgebraicRefreshRowDraft {
            owner_id: super::super::RefreshRowOwnerId::checked(target_index).unwrap(),
            source: solve::RefreshScalarProgramSource::checked(0, program).unwrap(),
            equation_index,
            output_offset,
            target_index,
            assignment_target: Some(target_index),
            assignment_shape: Some(solve::TargetAssignmentShape::Direct {
                target_y_index: target_index,
                expr_reg: 0,
                target_scale: 1.0,
                expr_eval_len: 1,
            }),
            direct_assignment_certified: true,
            exact_assignment_certified: true,
        })
        .unwrap()
    }

    #[test]
    fn fused_block_needs_every_input_before_the_group() {
        let rows = [exact_row_at(0, 0, 0, 0), exact_row_at(1, 1, 0, 1)];
        let plan = solve::AlgebraicProjectionPlan {
            blocks: vec![solve::AlgebraicProjectionBlock {
                rows: vec![0, 1],
                y_indices: vec![0, 1],
                tearing: None,
                alternate_charts: Vec::new(),
            }]
            .into(),
        };
        let static_rows = RefreshRowSelection::default();
        let assign = build_refresh_stages(&plan, &[0], &rows, &static_rows, false, |_, _| {
            Some(Vec::new())
        })
        .unwrap();
        assert!(matches!(
            assign.as_slice(),
            [RefreshStage::ExactAssignments { dynamic_rows, .. }]
                if dynamic_rows.indices() == [0, 1]
        ));

        let project = build_refresh_stages(&plan, &[0], &rows, &static_rows, false, |row, _| {
            Some(if row.target_index() == 1 {
                vec![0]
            } else {
                Vec::new()
            })
        })
        .unwrap();
        assert!(matches!(
            project.as_slice(),
            [RefreshStage::ProjectionBlock { .. }]
        ));
    }

    #[test]
    fn fused_block_listed_out_of_output_order_assigns_in_output_order() {
        let block = |rows: Vec<usize>, y_indices: Vec<usize>| solve::AlgebraicProjectionPlan {
            blocks: vec![solve::AlgebraicProjectionBlock {
                rows,
                y_indices,
                tearing: None,
                alternate_charts: Vec::new(),
            }]
            .into(),
        };
        let static_rows = RefreshRowSelection::default();
        let no_inputs = |_: &AlgebraicRefreshRow, _: &BTreeMap<usize, usize>| Some(Vec::new());
        // The matching lists the call's second output first.
        let rows = [exact_row_at(0, 0, 0, 0), exact_row_at(1, 1, 0, 1)];
        let permuted = block(vec![1, 0], vec![1, 0]);
        let assign =
            build_refresh_stages(&permuted, &[0], &rows, &static_rows, false, no_inputs).unwrap();
        assert!(matches!(
            assign.as_slice(),
            [RefreshStage::ExactAssignments { dynamic_rows, .. }]
                if dynamic_rows.indices() == [0, 1]
        ));

        // Two rows claiming one output are not a call's distinct outputs.
        let repeated = [exact_row_at(0, 0, 0, 0), exact_row_at(1, 1, 0, 0)];
        let project =
            build_refresh_stages(&permuted, &[0], &repeated, &static_rows, false, no_inputs)
                .unwrap();
        assert!(matches!(
            project.as_slice(),
            [RefreshStage::ProjectionBlock { .. }]
        ));
    }

    fn numerical_seed_row(index: usize) -> AlgebraicRefreshRow {
        AlgebraicRefreshRow::checked(solve::AlgebraicRefreshRowDraft {
            owner_id: super::super::RefreshRowOwnerId::checked(index).unwrap(),
            source: solve::RefreshScalarProgramSource::checked(0, index).unwrap(),
            equation_index: index,
            output_offset: 0,
            target_index: index,
            assignment_target: Some(index),
            assignment_shape: None,
            direct_assignment_certified: false,
            exact_assignment_certified: false,
        })
        .unwrap()
    }

    #[test]
    fn exact_runs_do_not_cross_coupled_projection_blocks() {
        let plan = solve::AlgebraicProjectionPlan {
            blocks: (vec![
                solve::AlgebraicProjectionBlock {
                    rows: vec![0],
                    y_indices: vec![0],
                    tearing: None,
                    alternate_charts: Vec::new(),
                },
                solve::AlgebraicProjectionBlock {
                    rows: vec![1, 2],
                    y_indices: vec![1, 2],
                    tearing: None,
                    alternate_charts: Vec::new(),
                },
                solve::AlgebraicProjectionBlock {
                    rows: vec![3],
                    y_indices: vec![3],
                    tearing: None,
                    alternate_charts: Vec::new(),
                },
            ])
            .into(),
        };
        let stages = build_refresh_stages(
            &plan,
            &[7, 11, 13],
            &[
                exact_row(0),
                numerical_seed_row(1),
                numerical_seed_row(2),
                exact_row(3),
            ],
            &RefreshRowSelection::default(),
            true,
            |_, _| None,
        )
        .unwrap();

        assert!(matches!(
            stages.as_slice(),
            [
                RefreshStage::CausalSeedSweep { dynamic_rows, .. },
                RefreshStage::ExactAssignments { dynamic_rows: before, .. },
                RefreshStage::ProjectionBlock { block_index: 11, seed_rows, .. },
                RefreshStage::ExactAssignments { dynamic_rows: after, .. },
            ] if dynamic_rows.indices() == [0, 1, 2, 3]
                && before.indices() == [0]
                && seed_rows.is_empty()
                && after.indices() == [3]
        ));
    }

    /// Only a construction literal certifies a seed coefficient: a register,
    /// whether it holds a solver value or a tunable parameter (MLS 3.7 §4.5, whose
    /// value can change between runs), is refused even when its value is nonzero
    /// now. An evaluable parameter reaches the shape as a literal once folded.
    #[test]
    fn a_seed_coefficient_is_certified_only_as_a_construction_literal() {
        let direct = solve::TargetAssignmentShape::Direct {
            target_y_index: 0,
            expr_reg: 0,
            target_scale: -2.0,
            expr_eval_len: 1,
        };
        let literal = solve::TargetAssignmentShape::Affine {
            target_y_index: 0,
            offset_reg: 0,
            coefficient_reg: None,
            offset_scale: 1.0,
            coefficient_scale: 3.0,
            expr_eval_len: 1,
        };
        let register = solve::TargetAssignmentShape::Affine {
            target_y_index: 0,
            offset_reg: 0,
            coefficient_reg: Some(1),
            offset_scale: 1.0,
            coefficient_scale: 1.0,
            expr_eval_len: 2,
        };
        assert!(direct.constant_coefficient() && literal.constant_coefficient());
        assert!(!register.constant_coefficient());
    }

    #[test]
    fn only_constant_coefficient_assignments_seed_a_projection() {
        let block = solve::AlgebraicProjectionBlock {
            rows: vec![0, 1],
            y_indices: vec![0, 1],
            tearing: None,
            alternate_charts: Vec::new(),
        };
        // Row 1 isolates its target exactly, but divides by a solver value.
        let solver_coefficient = AlgebraicRefreshRow::checked(solve::AlgebraicRefreshRowDraft {
            owner_id: super::super::RefreshRowOwnerId::checked(1).unwrap(),
            source: solve::RefreshScalarProgramSource::checked(0, 1).unwrap(),
            equation_index: 1,
            output_offset: 0,
            target_index: 1,
            assignment_target: Some(1),
            assignment_shape: Some(solve::TargetAssignmentShape::Affine {
                target_y_index: 1,
                offset_reg: 0,
                coefficient_reg: Some(1),
                offset_scale: 1.0,
                coefficient_scale: 1.0,
                expr_eval_len: 2,
            }),
            direct_assignment_certified: false,
            exact_assignment_certified: true,
        })
        .unwrap();
        let seeds = projection_seed_rows(&block, &[exact_row(0), solver_coefficient]).unwrap();
        assert_eq!(seeds.indices(), [0]);
    }

    #[test]
    fn reversed_causal_seed_order_is_preserved_before_projection() {
        let plan = solve::AlgebraicProjectionPlan {
            blocks: (vec![
                solve::AlgebraicProjectionBlock {
                    rows: vec![0],
                    y_indices: vec![0],
                    tearing: None,
                    alternate_charts: Vec::new(),
                },
                solve::AlgebraicProjectionBlock {
                    rows: vec![1],
                    y_indices: vec![1],
                    tearing: None,
                    alternate_charts: Vec::new(),
                },
            ])
            .into(),
        };

        let rows = [exact_row(1), exact_row(0)];
        let stages = build_refresh_stages(
            &plan,
            &[0, 1],
            &rows,
            &RefreshRowSelection::default(),
            true,
            |_, _| None,
        )
        .unwrap();

        assert!(matches!(
            stages.as_slice(),
            [
                RefreshStage::CausalSeedSweep { dynamic_rows, .. },
                RefreshStage::ExactAssignments { dynamic_rows: exact_rows, .. },
            ]
                if dynamic_rows.indices() == [0, 1]
                    && exact_rows.indices() == [0, 1]
                    && rows[0].target_index() == 1
                    && rows[1].target_index() == 0
        ));
    }

    #[test]
    fn exact_run_retains_canonical_row_order_over_looser_blt_order() {
        let rows = [
            exact_row_for_target(0, 628),
            exact_row_for_target(1, 629),
            exact_row_for_target(2, 630),
            exact_row_for_target(3, 642),
        ];
        let plan = solve::AlgebraicProjectionPlan {
            blocks: ([(0, 628), (1, 629), (3, 642), (2, 630)]
                .into_iter()
                .map(|(equation, target)| solve::AlgebraicProjectionBlock {
                    rows: vec![equation],
                    y_indices: vec![target],
                    tearing: None,
                    alternate_charts: Vec::new(),
                })
                .collect::<Vec<_>>())
            .into(),
        };

        let stages = build_refresh_stages(
            &plan,
            &[0, 1, 2, 3],
            &rows,
            &RefreshRowSelection::default(),
            true,
            |_, _| None,
        )
        .unwrap();

        assert!(matches!(
            stages.as_slice(),
            [
                RefreshStage::CausalSeedSweep { dynamic_rows, .. },
                RefreshStage::ExactAssignments { dynamic_rows: exact_rows, .. },
            ] if dynamic_rows.indices() == [0, 1, 2, 3]
                && exact_rows.indices() == [0, 1, 2, 3]
        ));
    }

    #[test]
    fn uncertified_seed_order_retains_singleton_projection_blocks() {
        let rows = [exact_row(0), exact_row(1)];
        let plan = solve::AlgebraicProjectionPlan {
            blocks: (vec![
                solve::AlgebraicProjectionBlock {
                    rows: vec![0],
                    y_indices: vec![0],
                    tearing: None,
                    alternate_charts: Vec::new(),
                },
                solve::AlgebraicProjectionBlock {
                    rows: vec![1],
                    y_indices: vec![1],
                    tearing: None,
                    alternate_charts: Vec::new(),
                },
            ])
            .into(),
        };

        let stages = build_refresh_stages(
            &plan,
            &[7, 11],
            &rows,
            &RefreshRowSelection::default(),
            false,
            |_, _| None,
        )
        .unwrap();

        assert!(matches!(
            stages.as_slice(),
            [
                RefreshStage::ProjectionBlock { block_index: 7, .. },
                RefreshStage::ProjectionBlock {
                    block_index: 11,
                    ..
                },
            ]
        ));
    }

    #[test]
    fn local_dependency_proof_retains_blt_order_instead_of_uncertified_seed_order() {
        let rows = [exact_row(2), exact_row(1), exact_row(0)];
        let plan = solve::AlgebraicProjectionPlan {
            blocks: ((0..3)
                .map(|target| solve::AlgebraicProjectionBlock {
                    rows: vec![target],
                    y_indices: vec![target],
                    tearing: None,
                    alternate_charts: Vec::new(),
                })
                .collect::<Vec<_>>())
            .into(),
        };
        let stages = build_refresh_stages(
            &plan,
            &[0, 1, 2],
            &rows,
            &RefreshRowSelection::default(),
            false,
            |row, _| {
                Some(
                    row.target_index()
                        .checked_sub(1)
                        .into_iter()
                        .collect::<Vec<_>>(),
                )
            },
        )
        .unwrap();
        assert!(matches!(
            stages.as_slice(),
            [RefreshStage::ExactAssignments { dynamic_rows, .. }]
                if dynamic_rows.indices() == [2, 1, 0]
        ));
    }

    #[test]
    fn local_assignment_cannot_read_a_dependency_from_a_later_projection() {
        let rows = [exact_row(0), numerical_seed_row(1)];
        let plan = solve::AlgebraicProjectionPlan {
            blocks: ((0..2)
                .map(|target| solve::AlgebraicProjectionBlock {
                    rows: vec![target],
                    y_indices: vec![target],
                    tearing: None,
                    alternate_charts: Vec::new(),
                })
                .collect::<Vec<_>>())
            .into(),
        };
        let stages = build_refresh_stages(
            &plan,
            &[0, 1],
            &rows,
            &RefreshRowSelection::default(),
            false,
            |_, _| Some(vec![1]),
        )
        .unwrap();
        assert!(
            stages
                .iter()
                .all(|stage| matches!(stage, RefreshStage::ProjectionBlock { .. }))
        );
    }

    #[test]
    fn a_block_of_exact_rows_the_fused_check_refuses_is_projected_by_both_deciders() {
        let block = solve::AlgebraicProjectionBlock {
            rows: vec![0, 1],
            y_indices: vec![0, 1],
            tearing: None,
            alternate_charts: Vec::new(),
        };
        let plan = solve::AlgebraicProjectionPlan {
            blocks: (vec![block.clone()]).into(),
        };
        let none = RefreshRowSelection::default();
        let stage = |rows: &[AlgebraicRefreshRow]| {
            build_refresh_stages(&plan, &[0], rows, &none, false, |_, _| Some(Vec::new())).unwrap()
        };

        // Every row is exact, but from two programs: not one call's outputs.
        let split = [exact_row_at(0, 0, 0, 0), exact_row_at(1, 1, 1, 0)];
        assert_eq!(ExactBlockRows::new(&split, &none).of(&block), None);
        assert!(matches!(
            stage(&split).as_slice(),
            [RefreshStage::ProjectionBlock { .. }]
        ));

        // The same block as two outputs of one call is assigned by both.
        let fused = [exact_row_at(0, 0, 0, 0), exact_row_at(1, 1, 0, 1)];
        assert_eq!(
            ExactBlockRows::new(&fused, &none).of(&block),
            Some(vec![0, 1])
        );
        assert!(matches!(
            stage(&fused).as_slice(),
            [RefreshStage::ExactAssignments { dynamic_rows, .. }] if dynamic_rows.indices() == [0, 1]
        ));
    }
}
