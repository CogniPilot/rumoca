use super::*;
use solve::{LinearOp, TensorInputKind};

fn outputs(programs: Vec<Vec<LinearOp>>, positions: Vec<usize>) -> ScalarProgramBlock {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("steady_state.mo"),
        0,
        1,
    );
    let spans = vec![span; programs.len()];
    ScalarProgramBlock::with_output_indices(programs, spans, positions).unwrap()
}

fn rate(index: usize) -> Vec<LinearOp> {
    vec![
        LinearOp::LoadY { dst: 0, index },
        LinearOp::StoreOutput { src: 0 },
    ]
}

fn equations() -> solve::InitializationProjectionBlock {
    solve::InitializationProjectionBlock {
        rows: vec![1, 0],
        unknowns: vec![solve::scalar_slot_y(1), solve::scalar_slot_y(0)],
        scales: vec![solve::InitializationUnknownScale::Solver; 2],
    }
}

fn match_columns(
    initial: &ScalarProgramBlock,
    derivatives: &ScalarProgramBlock,
) -> Option<Box<[usize]>> {
    let rhs = solve::ComputeBlock::from_scalar_program_block(derivatives.clone());
    steady_columns(&equations(), initial, &rhs, 10)
}

#[test]
fn match_by_derivative_value_through_both_permutations_and_a_ranged_store() {
    let derivatives = outputs(
        vec![vec![
            LinearOp::LoadY { dst: 0, index: 9 },
            LinearOp::LoadY { dst: 1, index: 7 },
            LinearOp::StoreOutputRange {
                start: 0,
                count: 2,
                stride: 1,
            },
        ]],
        vec![1, 0],
    );
    let initial = outputs(vec![rate(7), rate(9)], vec![1, 0]);
    let matched = match_columns(&initial, &derivatives).unwrap();
    assert_eq!(&*matched, &[1, 0]);
}

fn packed(dst_start: u32, input: TensorInputKind, input_start: usize) -> LinearOp {
    LinearOp::TensorLoad {
        dst_start,
        input,
        input_start,
        count: 2,
        seed_start: None,
        lanes: 1,
    }
}

/// Neighbouring derivative slots arrive in one load. The rows read the same
/// values as before, so they must match the same columns.
#[test]
fn adjacent_derivatives_in_one_load_match_like_single_loads() {
    let store = LinearOp::StoreOutputRange {
        start: 0,
        count: 3,
        stride: 1,
    };
    let single = |dst, index| LinearOp::LoadY { dst, index };
    let equations = solve::InitializationProjectionBlock {
        rows: vec![0, 1, 2],
        unknowns: [2, 0, 1].map(solve::scalar_slot_y).into(),
        scales: vec![solve::InitializationUnknownScale::Solver; 3],
    };
    let initial = outputs([8, 5, 7].map(rate).into(), vec![0, 1, 2]);
    let matched = |loads: Vec<LinearOp>| {
        let program = loads.into_iter().chain([store.clone()]).collect();
        let derivatives = outputs(vec![program], vec![0, 1, 2]);
        let rhs = solve::ComputeBlock::from_scalar_program_block(derivatives);
        steady_columns(&equations, &initial, &rhs, 10)
    };
    let columns = matched(vec![single(0, 7), single(1, 8), single(2, 5)]);
    assert_eq!(columns.as_deref(), Some(&[2, 0, 1][..]));
    let y = TensorInputKind::Y;
    assert_eq!(matched(vec![packed(0, y, 7), single(2, 5)]), columns);
    // A parameter run, registers out of order and one load too many are no
    // gathers of the three derivatives.
    let p = TensorInputKind::P;
    assert!(matched(vec![packed(0, p, 7), single(2, 5)]).is_none());
    assert!(matched(vec![single(2, 5), packed(0, y, 7)]).is_none());
    let surplus = vec![packed(0, y, 7), single(2, 5), single(3, 9)];
    assert!(matched(surplus).is_none());
}

#[test]
fn compact_gathers_match_scalar_rows_in_both_directions() {
    let packed = outputs(
        vec![vec![
            packed(2, TensorInputKind::Y, 7),
            LinearOp::StoreOutputRange {
                start: 2,
                count: 2,
                stride: 1,
            },
        ]],
        vec![1, 0],
    );
    let scalar = outputs(vec![rate(7), rate(8)], vec![0, 1]);
    for (initial, derivatives) in [(&scalar, &packed), (&packed, &scalar)] {
        let matched = match_columns(initial, derivatives).unwrap();
        assert_eq!(&*matched, &[1, 0]);
    }
}

#[test]
fn ambiguous_and_non_derivative_rows_do_not_issue_a_shift() {
    let derivatives = outputs(vec![rate(7), rate(9)], vec![0, 1]);
    for slots in [[7, 7], [1, 9], [7, 13]] {
        let initial = outputs(slots.map(rate).into(), vec![0, 1]);
        assert!(match_columns(&initial, &derivatives).is_none());
        assert!(match_columns(&derivatives, &initial).is_none());
    }
}

#[test]
fn matching_indices_alone_do_not_prove_an_identity() {
    for replacement in [
        LinearOp::LoadP { dst: 0, index: 7 },
        LinearOp::Unary {
            dst: 0,
            arg: 0,
            op: solve::UnaryOp::Neg,
        },
        LinearOp::LoadY { dst: 0, index: 10 },
    ] {
        let mut first = rate(7);
        first.insert(1, replacement);
        let rows = outputs(vec![first, rate(8)], vec![0, 1]);
        assert!(match_columns(&rows, &rows).is_none());
    }
}

#[test]
fn unrelated_initial_rows_need_no_rate_identity() {
    let initial = outputs(
        vec![
            rate(7),
            vec![
                LinearOp::LoadP { dst: 0, index: 7 },
                LinearOp::StoreOutput { src: 0 },
            ],
            rate(8),
        ],
        vec![1, 2, 0],
    );
    let derivatives = outputs(vec![rate(7), rate(8)], vec![0, 1]);
    assert_eq!(&*match_columns(&initial, &derivatives).unwrap(), &[1, 0]);
}

#[test]
fn shift_tracks_row_coordinates_then_returns_to_the_physical_jacobian() {
    let plan = SteadyStateProjection {
        block: 1,
        column_by_row: vec![1, 0].into(),
    };
    let mut step = plan.start();
    let mut jacobian = BlockJacobian::zeros(2, 2);
    jacobian[(0, 0)] = 3.0;
    jacobian[(0, 1)] = -16.0;
    jacobian[(1, 0)] = -1.0;
    assert!(!step.shift(0, &mut jacobian));
    assert!(step.shift(1, &mut jacobian));
    assert_eq!(jacobian[(0, 0)], 3.0);
    assert_eq!(jacobian[(0, 1)], -20.0);
    assert_eq!(jacobian[(1, 0)], -5.0);
    for _ in 1..ALGEBRAIC_PROJECTION_MAX_ITERS / 2 {
        assert!(step.shift(1, &mut jacobian));
    }
    assert!(!step.shift(1, &mut jacobian));
}
