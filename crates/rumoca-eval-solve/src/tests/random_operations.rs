//! Random number rows: pure generators, and impure streams kept by a runtime
//! state.

use super::*;
use crate::random_runtime::checked_random_reg_offset;
use rumoca_ir_solve::RandomGenerator;

#[test]
fn projected_random_value_reports_missing_state_lane() {
    let err = projected_random_value(&[10.0, 20.0], 2)
        .expect_err("missing random state lane must be reported");
    assert_eq!(
        err,
        EvalSolveError::RandomStateProjectionOutOfBounds { index: 2, len: 2 }
    );

    let err =
        projected_random_value(&[], 0).expect_err("empty random state projection must be reported");
    assert_eq!(
        err,
        EvalSolveError::RandomStateProjectionOutOfBounds { index: 0, len: 0 }
    );
}

#[test]
fn read_reg_range_rejects_register_offset_overflow() {
    let err = checked_random_reg_offset(u32::MAX, 1)
        .expect_err("overflowing random register range should fail");

    assert!(matches!(err, EvalSolveError::InvalidRow { .. }));
    assert!(
        err.to_string()
            .contains("random register range starting at 4294967295 overflows")
    );
}

#[test]
fn initial_state_values_rejects_impossible_capacity() {
    let err = initial_state_values(RandomGenerator::Xorshift64Star, 1, 2, usize::MAX)
        .expect_err("impossible random state capacity should fail");

    assert!(matches!(err, EvalSolveError::InvalidRow { .. }));
    assert!(
        err.to_string()
            .contains("random initial state value count exceeds host memory limits")
    );
}

#[test]
fn required_registers_reject_random_state_range_overflow() {
    let row = vec![
        LinearOp::RandomResult {
            dst: 1,
            generator: RandomGenerator::Xorshift64Star,
            state_start: u32::MAX,
            state_len: 2,
        },
        LinearOp::StoreOutput { src: 1 },
    ];

    let err = required_registers(&row).expect_err("overflowing random state range should fail");

    assert!(
        matches!(err, EvalSolveError::InvalidRow { .. }),
        "expected invalid row error, got {err:?}"
    );
    assert!(
        err.to_string().contains("RandomResult op 0 register range")
            && err.to_string().contains("overflows"),
        "error should explain random state range overflow: {err}"
    );
}

#[test]
fn eval_row_supports_solve_ir_random_ops() {
    let initial_state = vec![
        LinearOp::Const {
            dst: 0,
            value: 11.0,
        },
        LinearOp::Const {
            dst: 1,
            value: 17.0,
        },
        LinearOp::RandomInitialState {
            dst: 2,
            generator: RandomGenerator::Xorshift64Star,
            local_seed: 0,
            global_seed: 1,
            state_len: 2,
            state_index: 0,
        },
        LinearOp::StoreOutput { src: 2 },
    ];
    let seed0 = eval_row(&initial_state, &[], &[], 0.0, None).expect("initial random state row");
    assert!(seed0.is_finite() && seed0 >= 1.0);

    let random_result = vec![
        LinearOp::Const {
            dst: 0,
            value: seed0,
        },
        LinearOp::Const {
            dst: 1,
            value: 23.0,
        },
        LinearOp::RandomResult {
            dst: 2,
            generator: RandomGenerator::Xorshift64Star,
            state_start: 0,
            state_len: 2,
        },
        LinearOp::StoreOutput { src: 2 },
    ];
    let result = eval_row(&random_result, &[], &[], 0.0, None).expect("random result row");
    assert!(result.is_finite() && result > 0.0 && result <= 1.0);

    let random_state = vec![
        LinearOp::Const {
            dst: 0,
            value: seed0,
        },
        LinearOp::Const {
            dst: 1,
            value: 23.0,
        },
        LinearOp::RandomState {
            dst: 2,
            generator: RandomGenerator::Xorshift64Star,
            state_start: 0,
            state_len: 2,
            state_index: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ];
    let state1 = eval_row(&random_state, &[], &[], 0.0, None).expect("random state row");
    assert!(state1.is_finite() && state1 >= 1.0);
}

#[test]
fn eval_row_supports_event_stable_impure_random_ops() {
    clear_runtime_state();
    let init = vec![
        LinearOp::Const {
            dst: 0,
            value: 67867967.0,
        },
        LinearOp::ImpureRandomInit { dst: 1, seed: 0 },
        LinearOp::StoreOutput { src: 1 },
    ];
    let runtime_state = SimulationRuntimeState::new();
    let id = eval_row(&init, &[], &[], 0.0, None).expect("impure random init row");
    assert!(id.is_finite() && id >= 1.0);

    let draw = vec![
        LinearOp::Const { dst: 0, value: id },
        LinearOp::ImpureRandom {
            dst: 1,
            id: 0,
            call_site: 42,
        },
        LinearOp::StoreOutput { src: 1 },
    ];
    let draw_with_state = |t| {
        eval_row_with_context(
            &draw,
            &[],
            &[],
            t,
            RowEvalContext {
                runtime_state: Some(&runtime_state),
                ..Default::default()
            },
        )
        .expect("impure random draw row")
    };
    let first = draw_with_state(1.0);
    let repeated_same_event = draw_with_state(1.0);
    let next_event = draw_with_state(2.0);

    assert!(first > 0.0 && first <= 1.0);
    assert_eq!(first, repeated_same_event);
    assert_ne!(first, next_event);
}

#[test]
fn simulation_runtime_state_clear_resets_impure_random_streams() {
    let init = vec![
        LinearOp::Const {
            dst: 0,
            value: 67867967.0,
        },
        LinearOp::ImpureRandomInit { dst: 1, seed: 0 },
        LinearOp::StoreOutput { src: 1 },
    ];
    let draw = |runtime_state: &SimulationRuntimeState, id| {
        eval_row_with_context(
            &[
                LinearOp::Const { dst: 0, value: id },
                LinearOp::ImpureRandom {
                    dst: 1,
                    id: 0,
                    call_site: 42,
                },
                LinearOp::StoreOutput { src: 1 },
            ],
            &[],
            &[],
            1.0,
            RowEvalContext {
                runtime_state: Some(runtime_state),
                ..Default::default()
            },
        )
        .expect("impure random draw row")
    };

    let runtime_state = SimulationRuntimeState::new();
    let first_id = eval_row(&init, &[], &[], 0.0, None).expect("first init row");
    let first_draw = draw(&runtime_state, first_id);
    let _advanced_draw = draw(&runtime_state, first_id);

    runtime_state.clear();
    let second_id = eval_row(&init, &[], &[], 0.0, None).expect("second init row");
    let second_draw = draw(&runtime_state, second_id);

    assert_eq!(first_id, second_id);
    assert_eq!(first_draw, second_draw);
}

#[test]
fn simulation_runtime_snapshot_restores_impure_random_continuation() {
    let runtime_state = SimulationRuntimeState::new();
    let id = impure_random_stream_id(17);
    let draw = |time| impure_random_sample(id, 9, time, &runtime_state.impure_random);
    let _first = draw(1.0);
    let saved = runtime_state.snapshot();
    let expected = draw(2.0);
    let _later = draw(3.0);

    runtime_state.restore(&saved);

    assert_eq!(draw(2.0).to_bits(), expected.to_bits());
}

#[test]
fn row_eval_context_keeps_impure_random_state_model_local() {
    let init = vec![
        LinearOp::Const {
            dst: 0,
            value: 67867967.0,
        },
        LinearOp::ImpureRandomInit { dst: 1, seed: 0 },
        LinearOp::StoreOutput { src: 1 },
    ];
    let draw_row = |id| {
        vec![
            LinearOp::Const { dst: 0, value: id },
            LinearOp::ImpureRandom {
                dst: 1,
                id: 0,
                call_site: 42,
            },
            LinearOp::StoreOutput { src: 1 },
        ]
    };
    let draw_at = |runtime_state, id, t| {
        eval_row_with_context(
            &draw_row(id),
            &[],
            &[],
            t,
            RowEvalContext {
                runtime_state: Some(runtime_state),
                ..Default::default()
            },
        )
        .expect("impure random draw row")
    };

    let state_a = SimulationRuntimeState::new();
    let state_b = SimulationRuntimeState::new();
    let id = eval_row(&init, &[], &[], 0.0, None).expect("impure random init row");

    let a1 = draw_at(&state_a, id, 1.0);
    clear_runtime_state();
    let a2 = draw_at(&state_a, id, 2.0);

    let b1 = draw_at(&state_b, id, 1.0);
    let b2 = draw_at(&state_b, id, 2.0);

    assert_eq!(a1, b1);
    assert_eq!(a2, b2);
}

#[test]
fn random_opcode_helper_rejects_non_random_op() {
    let op = LinearOp::Const { dst: 0, value: 1.0 };
    let mut regs = vec![0.0];
    let mut initialized = vec![false];

    let err = apply_random_op(
        &mut regs,
        &mut initialized,
        &op,
        0.0,
        RowEvalContext::default(),
        None,
    )
    .expect_err("random helper should reject non-random op");

    assert!(matches!(
        err,
        EvalSolveError::InvalidLinearOp {
            helper: "random",
            op: "Const",
        }
    ));
}
