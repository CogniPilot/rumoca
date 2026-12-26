//! The issued rows of a torn tangent: slot layout, commit order, and refusals.
use super::*;
use crate::{BlockTearing, CausalStep};

fn span(offset: usize) -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("torn_tangent_schedule.mo"),
        offset,
        offset + 1,
    )
}

/// Row 0 `d1 + d0` solves y1 and row 1 `d1 - d0` is the reduced row of the
/// tear y0; the block's solver Y has three values.
fn plan() -> (TornTangentPlan, ScalarProgramBlock) {
    let row = |op| {
        vec![
            LinearOp::LoadSeed { dst: 0, index: 1 },
            LinearOp::LoadSeed { dst: 1, index: 0 },
            LinearOp::Binary {
                dst: 2,
                op,
                lhs: 0,
                rhs: 1,
            },
            LinearOp::StoreOutput { src: 2 },
        ]
    };
    let jvp = ScalarProgramBlock::with_program_spans(
        vec![row(BinaryOp::Add), row(BinaryOp::Sub)],
        vec![span(0), span(1)],
    )
    .unwrap();
    let tearing = BlockTearing {
        tear_y_indices: vec![0],
        residual_rows: vec![1],
        causal_steps: vec![CausalStep {
            row: 0,
            y_index: 1,
            ..Default::default()
        }],
    };
    (
        TornTangentPlan::derive_directional(&tearing, &jvp).unwrap(),
        jvp,
    )
}

#[test]
fn rows_commit_the_per_row_sweep_over_the_issued_slots() {
    let (plan, jvp) = plan();
    let schedule = plan.issue_schedule(&jvp, 3).unwrap();
    let slots = schedule.slots();
    assert_eq!(
        (
            slots.seed,
            slots.coefficient,
            slots.recovered,
            slots.residual
        ),
        (3, 6, 7, 8)
    );
    assert_eq!((slots.progress, slots.total), (9, 10));
    // One tear: the coefficient rows lead its column. Seed the step, the tear
    // unseeded; the step's coefficient, unseeded, the tear seeded, one group;
    // its recovered tangent to its seed and recovered slots; the reduced row,
    // then the step seed reset.
    assert!(schedule.coefficients().is_none());
    let column = schedule.column();
    assert_eq!(column.targets(), [4, 3, 6, 4, 3, 9, 4, 7, 8, 4]);
    assert_eq!(schedule.tear_targets(), [0]);
    assert_eq!(column.slots(), 10);
    assert_eq!(column.seed(), Some(3..6));
    let mut targets = column.targets();
    for program in column.rows().programs() {
        let (tuple, rest) = targets.split_at(ScalarProgramBlock::program_output_count(program));
        let mut unique = tuple.to_vec();
        unique.sort_unstable();
        unique.dedup();
        assert_eq!(unique.len(), tuple.len(), "a tuple writes each slot once");
        targets = rest;
    }
    assert_eq!(
        column
            .chunks()
            .map(|chunk| (chunk.start, chunk.end))
            .collect::<Vec<_>>(),
        [(0, 4)]
    );
    assert_eq!(schedule.committed_steps(0.0), Some(0));
    assert_eq!(schedule.committed_steps(1.0), Some(1));
    assert_eq!(schedule.committed_steps(2.0), None);
    assert_eq!(schedule.committed_steps(0.5), None);
}

#[test]
fn rows_the_plan_names_but_the_block_lacks_refuse_the_schedule() {
    let (plan, _) = plan();
    assert!(matches!(
        plan.issue_schedule(&ScalarProgramBlock::default(), 3),
        Err(TornTangentScheduleRefusal::MissingProgram { .. })
    ));
}

/// A block of `tears` tears whose one causal step reads them all and whose
/// reduced rows each read the step.
fn wide_plan(tears: usize) -> (TornTangentPlan, ScalarProgramBlock) {
    let sum = |indices: Vec<usize>| {
        let mut ops = vec![LinearOp::Const { dst: 0, value: 0.0 }];
        for index in indices {
            let dst = ops.len() as u32;
            ops.push(LinearOp::LoadSeed { dst, index });
            ops.push(LinearOp::Binary {
                dst: dst + 1,
                op: BinaryOp::Add,
                lhs: dst - 1,
                rhs: dst,
            });
        }
        let src = ops.len() as u32 - 1;
        ops.push(LinearOp::StoreOutput { src });
        ops
    };
    let mut rows = vec![sum((0..=tears).collect())];
    rows.extend((0..tears).map(|tear| sum(vec![tears, tear])));
    let spans = (0..rows.len()).map(span).collect();
    let jvp = ScalarProgramBlock::with_program_spans(rows, spans).unwrap();
    let tearing = BlockTearing {
        tear_y_indices: (0..tears).collect(),
        residual_rows: (1..=tears).collect(),
        causal_steps: vec![CausalStep {
            row: 0,
            y_index: tears,
            ..Default::default()
        }],
    };
    (
        TornTangentPlan::derive_directional(&tearing, &jvp).unwrap(),
        jvp,
    )
}

/// Every program is issued once for the coefficients and once for a column,
/// however many tears the host runs the column for; the column of a lone tear
/// holds the coefficient rows.
#[test]
fn the_issued_rows_do_not_repeat_for_each_tear() {
    let (plan, jvp) = wide_plan(1);
    let lone = plan.issue_schedule(&jvp, 2).unwrap();
    assert!(lone.coefficients().is_none());
    assert_eq!(lone.column().rows().programs().len(), 2 + 2);
    for tears in [2, 40] {
        let (plan, jvp) = wide_plan(tears);
        let schedule = plan.issue_schedule(&jvp, tears + 1).unwrap();
        let programs = |rows: &IssuedAssignmentRows| rows.rows().programs().len();
        assert_eq!(programs(schedule.coefficients().unwrap()), 2);
        assert_eq!(programs(schedule.column()), 1 + tears);
        assert_eq!(schedule.tear_targets().len(), tears);
    }
}

#[test]
fn a_block_without_causal_steps_issues_only_its_column() {
    let (plan, jvp) = {
        let (_, jvp) = plan();
        let tearing = BlockTearing {
            tear_y_indices: vec![0, 1],
            residual_rows: vec![0, 1],
            causal_steps: Vec::new(),
        };
        (
            TornTangentPlan::derive_directional(&tearing, &jvp).unwrap(),
            jvp,
        )
    };
    let schedule = plan.issue_schedule(&jvp, 3).unwrap();
    assert!(schedule.coefficients().is_none());
    assert_eq!(schedule.committed_steps(0.0), Some(0));
    assert_eq!(schedule.column().rows().programs().len(), 2);
}

#[test]
fn reduced_rows_that_do_not_answer_every_tear_refuse_the_schedule() {
    let (_, jvp) = plan();
    let tearing = BlockTearing {
        tear_y_indices: vec![0, 1],
        residual_rows: vec![1],
        causal_steps: Vec::new(),
    };
    let plan = TornTangentPlan::derive_directional(&tearing, &jvp).unwrap();
    assert!(matches!(
        plan.issue_schedule(&jvp, 3),
        Err(TornTangentScheduleRefusal::NotSquare { rows: 1, tears: 2 })
    ));
}

/// The persisted-product key of issued rows is their source identity: the
/// same plan over a fresh owner of the same JVP rows keeps it, while the plan
/// issued over another solver Y, whose slots and targets move, does not.
#[test]
fn the_issued_rows_key_follows_the_issued_source() {
    let (plan, jvp) = plan();
    let key = |plan: &TornTangentPlan, jvp: &ScalarProgramBlock, y_len| {
        let schedule = plan.issue_schedule(jvp, y_len).unwrap();
        crate::PreparedKernelSource::new(
            &crate::VarLayout::default(),
            &crate::SolvePureCallTable::default(),
        )
        .unwrap()
        .issued_assignment_rows(schedule.column())
        .unwrap()
    };
    let replay: ScalarProgramBlock =
        serde_json::from_slice(&serde_json::to_vec(&jvp).unwrap()).unwrap();
    assert!(!jvp.shares_program_owner(&replay));
    let original = key(&plan, &jvp, 3);
    assert_eq!(original, key(&plan, &replay, 3));
    assert_ne!(original, key(&plan, &jvp, 4));
}
