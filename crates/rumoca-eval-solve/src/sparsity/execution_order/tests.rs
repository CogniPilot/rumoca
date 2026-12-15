use rumoca_ir_solve::{
    AlgebraicProjectionBlock, RefreshScalarProgramSource, SolveVariableStorageRole,
    SolveVariableStorageRun, SolveVariableValueKind,
};

use super::*;

/// One singleton block per `(row, target)`, in issued order.
fn singletons(targets: &[usize]) -> Vec<AlgebraicProjectionBlock> {
    targets
        .iter()
        .enumerate()
        .map(|(row, &target)| AlgebraicProjectionBlock {
            rows: vec![row],
            y_indices: vec![target],
            tearing: None,
            alternate_charts: Vec::new(),
        })
        .collect()
}

fn order(targets: &[usize], reads: &[&[usize]]) -> Option<Vec<usize>> {
    let blocks = singletons(targets);
    let reads = reads
        .iter()
        .map(|row| Some(Arc::new(IndexIntervals::of(row.iter().copied()))))
        .collect::<Vec<_>>();
    execution_order(
        &blocks
            .into_iter()
            .map(ProjectionStage::Explicit)
            .collect::<Vec<_>>(),
        |row| reads.get(row)?.as_deref(),
    )
}

/// `der(x[1])` (target 10) is issued first and loads `uu[2]` (target 11) with
/// its tensor program; `uu[2] = x[1]` reads neither.
#[test]
fn a_block_runs_after_the_later_block_its_execution_reads() {
    assert_eq!(order(&[10, 11], &[&[11], &[]]), Some(vec![1, 0]));
}

#[test]
fn an_order_that_already_produces_every_read_is_kept() {
    assert_eq!(order(&[10, 11, 12], &[&[], &[10], &[10, 11]]), None);
}

#[test]
fn blocks_no_read_moves_keep_their_issued_order() {
    assert_eq!(
        order(&[10, 11, 12, 13], &[&[12], &[], &[], &[11]]),
        Some(vec![2, 0, 1, 3])
    );
}

/// Each block reads the other's target: no order produces both reads, so the
/// issued order and its refusal stay.
#[test]
fn an_execution_cycle_keeps_the_issued_order() {
    assert_eq!(order(&[10, 11], &[&[11], &[10]]), None);
}

#[test]
fn a_cycle_does_not_stop_the_other_blocks_from_moving() {
    assert_eq!(
        order(&[10, 11, 12, 13], &[&[11], &[10], &[13], &[]]),
        Some(vec![0, 1, 3, 2])
    );
}

#[test]
fn a_read_of_a_value_no_block_produces_orders_nothing() {
    assert_eq!(order(&[10, 11], &[&[3, 99], &[10]]), None);
}

#[test]
fn a_reader_inside_a_range_moves_after_the_run_and_its_producer() {
    let mut stages: Vec<_> = singletons(&[3, 8])
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect();
    stages.insert(
        1,
        ProjectionStage::SingletonDeclarationRun {
            source: RefreshScalarProgramSource::checked(0, 0).unwrap(),
            first_row: 2,
            declaration: 0,
            storage: SolveVariableStorageRun {
                base: ScalarSlot::Y {
                    index: 20,
                    byte_offset: 160,
                },
                scalar_count: 3,
                role: SolveVariableStorageRole::Algebraic,
                value_kind: SolveVariableValueKind::Real,
            },
        },
    );
    let reads = [vec![21], vec![], vec![8], vec![8], vec![8]]
        .map(|indices| Some(Arc::new(IndexIntervals::of(indices))));
    assert_eq!(
        execution_order(&stages, |row| reads.get(row)?.as_deref()),
        Some(vec![2, 1, 0])
    );
    let mut cycle = reads;
    cycle[1] = Some(Arc::new(IndexIntervals::singleton(22)));
    assert_eq!(
        execution_order(&stages, |row| cycle.get(row)?.as_deref()),
        None
    );
}

#[test]
fn overlapping_targets_or_rows_retain_the_existing_first_owner() {
    assert_eq!(order(&[10, 11, 11], &[&[11], &[], &[]]), None);
    let mut blocks = singletons(&[1, 2]);
    blocks[1].rows[0] = 0;
    let stages = blocks
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect::<Vec<_>>();
    assert!(producer_intervals(&stages).is_none());
}

#[test]
fn a_multioutput_program_and_a_declaration_run_order_by_their_actual_reads() {
    use rumoca_ir_solve::{ComputeBlock, LinearOp};

    let mut stages: Vec<_> = singletons(&[10, 11])
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect();
    let run = ProjectionStage::SingletonDeclarationRun {
        source: RefreshScalarProgramSource::checked(0, 1).unwrap(),
        declaration: 0,
        first_row: 2,
        storage: SolveVariableStorageRun {
            base: rumoca_ir_solve::scalar_slot_y(12),
            scalar_count: 2,
            role: SolveVariableStorageRole::Algebraic,
            value_kind: SolveVariableValueKind::Real,
        },
    };
    stages.push(run.clone());
    let source = ScalarProgramBlock::with_program_spans(
        vec![
            vec![
                LinearOp::LoadY { dst: 0, index: 13 },
                LinearOp::StoreOutput { src: 0 },
                LinearOp::Const { dst: 1, value: 2.0 },
                LinearOp::StoreOutput { src: 1 },
            ],
            vec![
                LinearOp::LoadY { dst: 0, index: 11 },
                LinearOp::LoadY { dst: 1, index: 11 },
                LinearOp::StoreOutputRange {
                    start: 0,
                    count: 2,
                    stride: 1,
                },
            ],
        ],
        vec![rumoca_ir_solve::source_span_from_offsets(1, 0, 1); 2],
    )
    .unwrap();
    let mut problem = SolveProblem::default();
    let blocks = ProjectionBlocks::from_stages(stages.clone()).unwrap();
    problem.continuous.implicit_row_targets = ImplicitRowTargets::from_projection(&blocks);
    problem.continuous.algebraic_projection_plan.blocks = blocks;
    problem.continuous.implicit_rhs = ComputeBlock::from_scalar_program_block(source);

    order_algebraic_projection_by_execution_reads(&mut problem).unwrap();
    let ordered = &problem.continuous.algebraic_projection_plan.blocks;
    assert_eq!(
        ordered.stages(),
        &[stages[1].clone(), run, stages[0].clone()]
    );
    assert!(
        problem
            .continuous
            .implicit_row_targets
            .shares_projection_owner(ordered)
    );
}

#[test]
fn split_scalar_sources_order_by_their_canonical_output_positions() {
    let span = rumoca_ir_solve::source_span_from_offsets(1, 0, 1);
    let tail = ScalarProgramBlock::with_output_indices(
        vec![vec![
            LinearOp::LoadY { dst: 0, index: 11 },
            LinearOp::StoreOutput { src: 0 },
        ]],
        vec![span],
        vec![2],
    )
    .unwrap();
    let head = ScalarProgramBlock::with_output_indices(
        vec![
            vec![
                LinearOp::Const { dst: 0, value: 2.0 },
                LinearOp::StoreOutput { src: 0 },
            ],
            vec![
                LinearOp::LoadY { dst: 0, index: 12 },
                LinearOp::StoreOutput { src: 0 },
            ],
        ],
        vec![span; 2],
        vec![1, 0],
    )
    .unwrap();
    let mut problem = SolveProblem::default();
    let stages: Vec<_> = singletons(&[10, 11, 12])
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect();
    problem.continuous.algebraic_projection_plan.blocks =
        ProjectionBlocks::from_stages(stages.clone()).unwrap();
    problem.continuous.implicit_rhs = ComputeBlock {
        nodes: vec![
            ComputeNode::ScalarPrograms(tail),
            ComputeNode::ScalarPrograms(head),
        ],
    };

    assert!(matches!(
        ProjectionReadSource::new(&problem.continuous.implicit_rhs).unwrap(),
        ProjectionReadSource::Catalog(_)
    ));
    order_algebraic_projection_by_execution_reads(&mut problem).unwrap();
    assert_eq!(
        problem.continuous.algebraic_projection_plan.blocks.stages(),
        &[stages[1].clone(), stages[2].clone(), stages[0].clone()]
    );
}

fn merge(targets: &[usize], reads: &[&[usize]]) -> Option<Vec<ProjectionStage>> {
    let stages = singletons(targets)
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect::<Vec<_>>();
    let reads = reads
        .iter()
        .map(|row| Some(Arc::new(IndexIntervals::of(row.iter().copied()))))
        .collect::<Vec<_>>();
    merge_execution_cycles(&stages, |row| reads.get(row)?.as_deref()).map(|merged| merged.stages)
}

fn coupled(rows: &[usize], y_indices: &[usize]) -> ProjectionStage {
    ProjectionStage::Explicit(AlgebraicProjectionBlock {
        rows: rows.to_vec(),
        y_indices: y_indices.to_vec(),
        tearing: None,
        alternate_charts: Vec::new(),
    })
}

/// RoomCO2WithControls's shape: the row of `X` executes the whole
/// `setState_phX` call and so reads `h`, while the block producing `h` reads
/// `X`. No order exists; the two are one coupled block, solved together.
#[test]
fn stages_whose_execution_reads_close_a_cycle_are_solved_as_one_block() {
    assert_eq!(
        merge(&[10, 11], &[&[11], &[10]]),
        Some(vec![coupled(&[0, 1], &[10, 11])])
    );
    // The merge names the block it created, so Solve tears exactly that one.
    let stages = singletons(&[10, 11])
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect::<Vec<_>>();
    let reads = [vec![11], vec![10]].map(|indices| Some(Arc::new(IndexIntervals::of(indices))));
    let merged = merge_execution_cycles(&stages, |row| reads.get(row)?.as_deref()).unwrap();
    assert_eq!(merged.coupled_rows, vec![vec![0, 1]]);
}

/// Only the cycle merges; its neighbours keep their stages, and the order
/// pass then places the merged block like any other.
#[test]
fn a_cycle_merges_without_touching_the_other_stages() {
    let merged = merge(&[10, 11, 12, 13], &[&[11], &[10], &[13], &[]]).unwrap();
    let stages = singletons(&[10, 11, 12, 13]);
    assert_eq!(
        merged,
        vec![
            coupled(&[0, 1], &[10, 11]),
            ProjectionStage::Explicit(stages[2].clone()),
            ProjectionStage::Explicit(stages[3].clone()),
        ]
    );
    let reads = [vec![11], vec![10], vec![13], vec![]]
        .map(|indices| Some(Arc::new(IndexIntervals::of(indices))));
    assert_eq!(
        execution_order(&merged, |row| reads.get(row)?.as_deref()),
        Some(vec![0, 2, 1])
    );
}

#[test]
fn an_orderable_plan_merges_nothing() {
    assert_eq!(merge(&[10, 11, 12], &[&[11], &[], &[10]]), None);
}

/// A stage's alternate charts re-partition only its own targets, so a cycle
/// through it keeps the issued order and its refusal.
#[test]
fn a_cycle_through_a_stage_with_alternate_charts_is_not_merged() {
    let mut blocks = singletons(&[10, 11]);
    blocks[0].alternate_charts = vec![rumoca_ir_solve::BlockTearing::default()];
    let stages = blocks
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect::<Vec<_>>();
    let reads = [vec![11], vec![10]].map(|indices| Some(Arc::new(IndexIntervals::of(indices))));
    assert!(merge_execution_cycles(&stages, |row| reads.get(row)?.as_deref()).is_none());
}

/// A declaration run executes as one store, so a reader of one lane and a
/// lane that reads it form a cycle through the run. Its rows are independent,
/// so the run is split into singletons; here that breaks the cycle and
/// nothing is merged.
#[test]
fn a_run_in_a_cycle_is_split_into_its_rows() {
    let mut stages: Vec<_> = singletons(&[3])
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect();
    stages.push(ProjectionStage::SingletonDeclarationRun {
        source: RefreshScalarProgramSource::checked(0, 0).unwrap(),
        first_row: 1,
        declaration: 0,
        storage: SolveVariableStorageRun {
            base: ScalarSlot::Y {
                index: 20,
                byte_offset: 160,
            },
            scalar_count: 2,
            role: SolveVariableStorageRole::Algebraic,
            value_kind: SolveVariableValueKind::Real,
        },
    });
    // Row 0 (target 3) reads lane 1 (target 21); lane 0 (row 1) reads 3.
    let reads =
        [vec![21], vec![3], vec![]].map(|indices| Some(Arc::new(IndexIntervals::of(indices))));
    let split = merge_execution_cycles(&stages, |row| reads.get(row)?.as_deref()).unwrap();
    assert!(split.coupled_rows.is_empty());
    let split = split.stages;
    assert_eq!(
        split,
        vec![
            stages[0].clone(),
            coupled(&[1], &[20]),
            coupled(&[2], &[21])
        ]
    );
    assert_eq!(
        execution_order(&split, |row| reads.get(row)?.as_deref()),
        Some(vec![2, 0, 1])
    );
}

/// A run of `lanes` lanes at targets 20.. and rows 1.., beside a singleton
/// at target 3 (row 0) that reads lane 0, where the run's store reads 3 and
/// every one of its own lanes, as a fold over a carried array does.
fn singleton_and_self_reading_run(
    lanes: usize,
) -> (Vec<ProjectionStage>, IndexIntervals, IndexIntervals) {
    let mut stages: Vec<_> = singletons(&[3])
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect();
    stages.push(ProjectionStage::SingletonDeclarationRun {
        source: RefreshScalarProgramSource::checked(0, 0).unwrap(),
        first_row: 1,
        declaration: 0,
        storage: SolveVariableStorageRun {
            base: ScalarSlot::Y {
                index: 20,
                byte_offset: 160,
            },
            scalar_count: lanes,
            role: SolveVariableStorageRole::Algebraic,
            value_kind: SolveVariableValueKind::Real,
        },
    });
    let whole = IndexIntervals::of((20..20 + lanes).chain([3]));
    (stages, IndexIntervals::of([20]), whole)
}

/// A cycle through a run longer than [`MAX_SPLIT_LANES_PER_CYCLE`] is not split, and
/// the cycle keeps its issued order: nothing is merged. One lane shorter, the
/// same cycle is split and merged.
#[test]
fn a_run_longer_than_the_split_bound_keeps_its_cycle_in_order() {
    for (lanes, merged) in [
        (MAX_SPLIT_LANES_PER_CYCLE + 1, false),
        (MAX_SPLIT_LANES_PER_CYCLE, true),
    ] {
        let (stages, first, whole) = singleton_and_self_reading_run(lanes);
        let reads = |row: usize| Some(if row == 0 { &first } else { &whole });
        assert_eq!(
            merge_execution_cycles(&stages, reads).is_some(),
            merged,
            "{lanes} lanes"
        );
    }
}

/// The bound is on a cycle's lanes, not each run's: three runs of 30 lanes
/// in one cycle (90 lanes together) are not split, and nothing is merged,
/// though each run alone is under the bound.
#[test]
fn several_short_runs_over_the_bound_together_keep_their_cycle_in_order() {
    let run = |first_row: usize, base: usize| ProjectionStage::SingletonDeclarationRun {
        source: RefreshScalarProgramSource::checked(0, 0).unwrap(),
        first_row,
        declaration: 0,
        storage: SolveVariableStorageRun {
            base: ScalarSlot::Y {
                index: base,
                byte_offset: base * 8,
            },
            scalar_count: 30,
            role: SolveVariableStorageRole::Algebraic,
            value_kind: SolveVariableValueKind::Real,
        },
    };
    let mut stages: Vec<_> = singletons(&[3])
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect();
    stages.extend([run(1, 100), run(31, 200), run(61, 300)]);
    // Row 0 (target 3) reads the first run; every run's store reads 3 and all
    // three runs' lanes.
    let first = IndexIntervals::of([100]);
    let whole = IndexIntervals::of((100..130).chain(200..230).chain(300..330).chain([3]));
    let reads = |row: usize| Some(if row == 0 { &first } else { &whole });
    const { assert!(30 <= MAX_SPLIT_LANES_PER_CYCLE && 90 > MAX_SPLIT_LANES_PER_CYCLE) };
    assert!(merge_execution_cycles(&stages, reads).is_none());
}

/// A fold-length run (12,000 lanes, as rumoca-bind-wasm's fold_carry tests)
/// in a cycle stays one stage, so the pass stays linear in its length.
#[test]
fn a_fold_length_run_in_a_cycle_stays_one_stage() {
    let (stages, first, whole) = singleton_and_self_reading_run(12_000);
    let reads = |row: usize| Some(if row == 0 { &first } else { &whole });
    assert!(merge_execution_cycles(&stages, reads).is_none());
}

/// The projection problem of singleton stages `targets`, where row `i` reads
/// `reads[i]` (a sum of the loads, so each one reaches the output) and the
/// stages in `charted` carry an alternate chart.
fn problem_reading(
    targets: &[usize],
    reads: &[&[usize]],
    charted: &[usize],
) -> (SolveProblem, Vec<ProjectionStage>) {
    use rumoca_ir_solve::{BinaryOp, ComputeBlock, LinearOp};

    let mut blocks = singletons(targets);
    for &stage in charted {
        blocks[stage].alternate_charts = vec![rumoca_ir_solve::BlockTearing::default()];
    }
    let stages = blocks
        .into_iter()
        .map(ProjectionStage::Explicit)
        .collect::<Vec<_>>();
    let programs = reads
        .iter()
        .map(|read| {
            let mut ops = vec![LinearOp::Const { dst: 0, value: 1.0 }];
            for &index in *read {
                ops.push(LinearOp::LoadY { dst: 1, index });
                ops.push(LinearOp::Binary {
                    dst: 0,
                    op: BinaryOp::Add,
                    lhs: 0,
                    rhs: 1,
                });
            }
            ops.push(LinearOp::StoreOutput { src: 0 });
            ops
        })
        .collect::<Vec<_>>();
    let spans = vec![rumoca_ir_solve::source_span_from_offsets(1, 0, 1); programs.len()];
    let source = ScalarProgramBlock::with_program_spans(programs, spans).unwrap();
    let mut problem = SolveProblem::default();
    let blocks = ProjectionBlocks::from_stages(stages.clone()).unwrap();
    problem.continuous.implicit_row_targets = ImplicitRowTargets::from_projection(&blocks);
    problem.continuous.algebraic_projection_plan.blocks = blocks;
    problem.continuous.implicit_rhs = ComputeBlock::from_scalar_program_block(source);
    (problem, stages)
}

/// Issued A, B, C: A and C close a cycle and C reads B, while D (with an
/// alternate chart) and E close a cycle that cannot merge. The merged A-C
/// block moves after the B it reads; the unmergeable cycle keeps its place.
#[test]
fn a_merged_block_runs_after_the_stage_it_reads_beside_an_unmergeable_cycle() {
    let (mut problem, stages) = problem_reading(
        &[10, 11, 12, 13, 14],
        &[&[12], &[], &[10, 11], &[14], &[13]],
        &[3],
    );
    let coupled_rows = order_algebraic_projection_by_execution_reads(&mut problem).unwrap();
    assert_eq!(coupled_rows, vec![vec![0, 2]]);
    assert_eq!(
        problem.continuous.algebraic_projection_plan.blocks.stages(),
        &[
            stages[1].clone(),
            coupled(&[0, 2], &[10, 12]),
            stages[3].clone(),
            stages[4].clone(),
        ]
    );
}

/// A merged plan that needs no move keeps its merge: a cycle already in order,
/// with a reader after it, is written as the coupled block and that reader.
#[test]
fn a_merged_plan_already_in_order_keeps_its_merge() {
    let (mut problem, stages) = problem_reading(&[10, 11, 12], &[&[11], &[10], &[11]], &[]);
    let coupled_rows = order_algebraic_projection_by_execution_reads(&mut problem).unwrap();
    assert_eq!(coupled_rows, vec![vec![0, 1]]);
    assert_eq!(
        problem.continuous.algebraic_projection_plan.blocks.stages(),
        &[coupled(&[0, 1], &[10, 11]), stages[2].clone()]
    );
}
