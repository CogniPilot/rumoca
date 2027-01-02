// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{
    BinaryOp, ForwardRecovery, LinearOp, Placement, RecoveryError, ScalarProgramBlock, placements,
};
use rumoca_core::{SourceId, Span};

fn checked(programs: Vec<Vec<LinearOp>>) -> ScalarProgramBlock {
    let span = Span::from_offsets(SourceId::from_source_name("directions.mo"), 0, 1);
    ScalarProgramBlock::with_source_span(programs, span.require_provenance("directions").unwrap())
        .unwrap()
}

fn sum(a: usize, b: usize) -> Vec<LinearOp> {
    vec![
        LinearOp::LoadSeed { dst: 0, index: a },
        LinearOp::LoadSeed { dst: 1, index: b },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ]
}

#[test]
fn dense_conflicts_keep_individual_directions() {
    let source = checked(vec![sum(0, 1), sum(0, 1)]);
    let plan = ForwardRecovery::derive(&source, 2, 2, 4).unwrap();
    assert_eq!(plan.sweeps(), 2);
    assert!(!plan.is_compressed());
    assert_eq!(plan.scatter().len(), 4);
    let overlap: &[Box<[u32]>] = &[Box::from([0, 1])];
    assert_eq!(
        placements(plan.owner().pattern(), overlap),
        Err(RecoveryError::Overlap)
    );
}

#[test]
fn separated_pairs_scatter_each_column_to_its_own_row() {
    let pairs = || checked(vec![sum(0, 1), sum(2, 3)]);
    let source = pairs();
    let plan = ForwardRecovery::derive(&source, 2, 4, 8).unwrap();
    assert!(plan.belongs_to(&source.clone()));
    assert!(!plan.belongs_to(&pairs()));
    assert!(source.shares_program_owner(plan.source()));
    assert!(plan.is_compressed());
    assert_eq!(plan.sweeps(), 2);
    let groups: &[Box<[u32]>] = &[Box::from([0, 2]), Box::from([1, 3])];
    assert_eq!(plan.groups(), groups);
    let expected = [(0, 0, 0), (0, 1, 2), (1, 0, 1), (1, 1, 3)]
        .map(|(color, row, column)| Placement { color, row, column });
    assert_eq!(plan.scatter(), &expected);
}

#[test]
fn malformed_seed_partitions_cannot_issue_a_scatter() {
    let source = checked(vec![sum(0, 1)]);
    let plan = ForwardRecovery::derive(&source, 1, 2, 2).unwrap();
    let cases: &[&[Box<[u32]>]] = &[
        &[Box::from([0]), Box::from([0, 1])],
        &[Box::from([0])],
        &[Box::from([0]), Box::from([2])],
        &[Box::from([0]), Box::from([]), Box::from([1])],
    ];
    for groups in cases {
        assert_eq!(
            placements(plan.owner().pattern(), groups),
            Err(RecoveryError::SeedPartition)
        );
    }
}

#[test]
fn invalid_extents_and_seed_domains_fail_before_selection() {
    let source = checked(vec![sum(0, 1)]);
    let derive = |m, n, limit| ForwardRecovery::derive(&source, m, n, limit).unwrap_err();
    assert_eq!(derive(0, 2, 2), RecoveryError::Shape);
    assert_eq!(derive(1, 0, 2), RecoveryError::Shape);
    assert_eq!(derive(2, 2, 4), RecoveryError::Shape);
    assert_eq!(derive(1, 2, 1), RecoveryError::Budget);
    assert_eq!(derive(1, 1, 1), RecoveryError::Unsupported);
}

#[test]
fn unsupported_inputs_and_vacuous_products_are_not_candidates() {
    for (input, error) in [
        (
            LinearOp::LoadY { dst: 0, index: 0 },
            RecoveryError::Unsupported,
        ),
        (LinearOp::Const { dst: 0, value: 0.0 }, RecoveryError::Empty),
    ] {
        let source = checked(vec![vec![input, LinearOp::StoreOutput { src: 0 }]]);
        assert_eq!(
            ForwardRecovery::derive(&source, 1, 1, 1).unwrap_err(),
            error
        );
    }
}

use rumoca_phase_schedule::{
    differentiation::jacobian::{Strategy, Trial},
    embedded::{Footprint, Limits},
};

const CAPS: Limits = Limits {
    flash: 4096,
    ram: 32768,
    scratch: 1024,
    stack: 512,
};
const BUILD: [u8; 32] = [42; 32];

fn trial(plan: &ForwardRecovery<'_>, strategy: Strategy, ns: u64) -> Trial {
    Trial {
        identity: plan.problem(BUILD).unwrap().identity,
        strategy,
        elapsed_ns: vec![ns, ns + 1, ns],
        footprint: Footprint {
            flash: 500,
            scratch: 1024,
            nonstack_ram: 24576,
            stack_bound: Some(80),
        },
    }
}

fn sweep(
    source: &ScalarProgramBlock,
    seed: &[f64],
    out: &mut [f64],
) -> Result<(), rumoca_eval_solve::EvalSolveError> {
    rumoca_eval_solve::eval_scalar_program_block(source, &[], &[], 0., Some(seed), out)
}

#[test]
fn compressed_seed_sums_recover_dense_bits_and_fail_atomically() {
    let source = checked((0..32).map(|i| sum(2 * i, 2 * i + 1)).collect());
    let adapter = ForwardRecovery::derive(&source, 32, 64, 2048).unwrap();
    let trials = [
        trial(&adapter, Strategy::Basis, 100),
        trial(&adapter, Strategy::ColumnColors, 30),
    ];
    let receipt = adapter.select(BUILD, &trials, CAPS).unwrap();
    assert_eq!(
        (receipt.strategy, receipt.sweeps),
        (Strategy::ColumnColors, 2)
    );
    let grouped = adapter.replay(BUILD, &trials, CAPS, &receipt).unwrap();
    let expected = adapter
        .candidate(BUILD, Strategy::Basis)
        .unwrap()
        .evaluate(sweep)
        .unwrap();
    let mut calls = 0;
    let actual = grouped
        .evaluate(|s, x, y| {
            calls += 1;
            sweep(s, x, y)
        })
        .unwrap();
    assert_eq!(calls, 2);
    for (i, (a, b)) in actual.iter().zip(expected).enumerate() {
        let exact = if i / 64 == i % 64 / 2 { 1.0_f64 } else { 0.0 };
        assert_eq!(a.to_bits(), exact.to_bits());
        assert_eq!(a.to_bits(), b.to_bits());
    }
    let mut calls = 0;
    let fail = grouped.evaluate(|_, _, _| {
        calls += 1;
        Err("failed sweep")
    });
    assert_eq!(fail, Err("failed sweep"));
    assert_eq!(calls, 1);
}

#[test]
fn measured_recovery_is_optional_and_target_bound() {
    let source = checked(vec![sum(0, 1), sum(2, 3)]);
    let a = ForwardRecovery::derive(&source, 2, 4, 8).unwrap();
    let basis = trial(&a, Strategy::Basis, 10);
    let mut rows = [basis, trial(&a, Strategy::ColumnColors, 12)];
    let best = a.select(BUILD, &rows, CAPS).unwrap();
    assert_eq!(best.strategy, Strategy::Basis);
    assert!(a.replay([4; 32], &rows, CAPS, &best).is_err());
    rows[1].elapsed_ns = vec![3];
    assert!(a.replay(BUILD, &rows, CAPS, &best).is_err());
    rows[1].footprint.stack_bound = Some(600);
    assert_eq!(
        a.select(BUILD, &rows, CAPS).unwrap().strategy,
        Strategy::Basis
    );
    assert!(a.select(BUILD, &rows, Limits { stack: 1, ..CAPS }).is_err());
    rows[1].strategy = Strategy::ReverseBasis;
    assert!(a.select(BUILD, &rows, CAPS).is_err());
    rows[1].strategy = Strategy::Basis;
    assert!(a.select(BUILD, &rows, CAPS).is_err());
}

#[test]
fn dense_and_unproved_arithmetic_cannot_claim_compression() {
    let source = checked(vec![sum(0, 1), sum(0, 1)]);
    let d = ForwardRecovery::derive(&source, 2, 2, 4).unwrap();
    assert!(d.candidate(BUILD, Strategy::ColumnColors).is_err());
    let mut body = sum(0, 1);
    body[2] = LinearOp::Binary {
        op: BinaryOp::Sub,
        dst: 2,
        lhs: 0,
        rhs: 1,
    };
    let source = checked(vec![body]);
    let a = ForwardRecovery::derive(&source, 1, 2, 2).unwrap();
    assert!(a.problem(BUILD).is_err());
}

#[test]
fn replay_refuses_forged_winner_and_underreported_storage() {
    let source = checked(vec![sum(0, 1), sum(2, 3)]);
    let a = ForwardRecovery::derive(&source, 2, 4, 8).unwrap();
    let mut rows = [
        trial(&a, Strategy::Basis, 100),
        trial(&a, Strategy::ColumnColors, 50),
    ];
    let mut receipt = a.select(BUILD, &rows, CAPS).unwrap();
    receipt.strategy = Strategy::Basis;
    assert!(a.replay(BUILD, &rows, CAPS, &receipt).is_err());
    rows[1].footprint.scratch = 47;
    assert!(a.select(BUILD, &rows, CAPS).is_err());
    rows[1].footprint.scratch = 48;
    rows[1].footprint.nonstack_ram = 112;
    assert!(a.select(BUILD, &rows[1..], CAPS).is_err());
    rows[1].footprint.nonstack_ram = 111;
    assert!(a.select(BUILD, &rows, CAPS).is_err());
}

#[test]
fn timed_host_replay_has_no_speed_threshold() {
    // Host observations include all sweeps, allocation and dense recovery.
    // The mock resource caps exercise selection only, never target evidence.
    let source = checked((0..32).map(|i| sum(2 * i, 2 * i + 1)).collect());
    let a = ForwardRecovery::derive(&source, 32, 64, 2048).unwrap();
    let candidates = [Strategy::Basis, Strategy::ColumnColors];
    let runs = candidates.map(|s| a.candidate(BUILD, s).unwrap());
    let mut rows = candidates.map(|s| trial(&a, s, 1));
    for (i, row) in rows.iter_mut().enumerate() {
        row.elapsed_ns.clear();
        std::hint::black_box(runs[i].evaluate(sweep).unwrap());
    }
    for k in 0..12 {
        for i in [k % 2, 1 - k % 2] {
            let start = std::time::Instant::now();
            std::hint::black_box(runs[i].evaluate(sweep).unwrap());
            let elapsed = start.elapsed().as_nanos();
            rows[i].elapsed_ns.push(u64::try_from(elapsed).unwrap());
        }
    }
    let receipt = a.select(BUILD, &rows, CAPS).unwrap();
    let plan = a.replay(BUILD, &rows, CAPS, &receipt).unwrap();
    assert_eq!(
        plan.evaluate(sweep).unwrap(),
        runs[0].evaluate(sweep).unwrap()
    );
    println!("Host evaluator timing with synthetic resource controls: {receipt:?}");
}

#[test]
fn dense_tie_break_preserves_original_measurement_indices() {
    let source = checked(vec![sum(0, 1), sum(2, 3)]);
    let a = ForwardRecovery::derive(&source, 2, 4, 8).unwrap();
    let mut rows = [
        trial(&a, Strategy::ColumnColors, 5),
        trial(&a, Strategy::Basis, 5),
    ];
    for index in [1, 0] {
        let receipt = a.select(BUILD, &rows, CAPS).unwrap();
        assert_eq!(receipt.strategy, Strategy::Basis);
        assert_eq!(receipt.search.choices, vec![index]);
        assert_eq!(receipt.sweeps, 4);
        rows.reverse();
    }
    rows[1].footprint.flash = CAPS.flash + 1;
    let best = a.select(BUILD, &rows, CAPS).unwrap();
    assert_eq!((best.strategy, best.sweeps), (Strategy::ColumnColors, 2));
}
