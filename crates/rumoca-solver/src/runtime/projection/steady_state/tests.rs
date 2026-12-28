use super::*;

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
    let matched = steady_columns(&equations(), &initial, &derivatives).unwrap();
    assert_eq!(&*matched, &[1, 0]);
}

#[test]
fn ambiguous_and_non_derivative_rows_do_not_issue_a_shift() {
    let derivatives = outputs(vec![rate(7), rate(9)], vec![0, 1]);
    for slots in [[7, 7], [1, 9], [7, 13]] {
        let initial = outputs(slots.map(rate).into(), vec![0, 1]);
        assert!(steady_columns(&equations(), &initial, &derivatives).is_none());
        assert!(steady_columns(&equations(), &derivatives, &initial).is_none());
    }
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
