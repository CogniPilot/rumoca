use super::host_runtime::{
    rumoca_host_table_bounds_max, rumoca_host_table_bounds_min, rumoca_host_table_lookup,
    rumoca_host_table_lookup_slope, rumoca_host_table_next_event,
};
use super::*;

/// Build a [`RowInputs`] bundle for the interpreter from the loose `y` / `p` /
/// `t` / `seed` / `external_tables` inputs the tests pass.
fn row_inputs<'a>(
    y: &'a [f64],
    p: &'a [f64],
    t: f64,
    seed: Option<&'a [f64]>,
    external_tables: &'a [ExternalTableData],
) -> RowInputs<'a> {
    RowInputs {
        y,
        p,
        t,
        seed,
        external_tables,
    }
}

#[test]
fn plan_row_preserves_input_and_register_bounds_for_residuals() {
    let row = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::LoadP { dst: 1, index: 0 },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ];

    let plan = plan_row(&row).unwrap();
    assert_eq!(plan.register_count(), 3);
    assert_eq!(plan.output_count(), 1);
    assert_eq!(
        row_input_requirements(&plan),
        InputRequirements {
            y_len: 1,
            p_len: 1,
            seed_len: 0,
        }
    );
}

#[test]
fn plan_row_retains_the_seed_requirement() {
    let row = vec![
        LinearOp::LoadSeed { dst: 0, index: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];

    let plan = plan_row(&row).unwrap();
    assert_eq!(plan.output_count(), 1);
    assert_eq!(row_input_requirements(&plan).seed_len, 1);
}

#[test]
fn row_plan_checks_every_range_source_and_rejects_empty_outputs() {
    let mut row = vec![LinearOp::LoadTime { dst: 0 }];
    assert!(plan_row(&row).is_err());
    row.push(LinearOp::StoreOutput { src: 0 });
    for count in [0, 2] {
        row.push(LinearOp::StoreOutputRange {
            start: 0,
            count,
            stride: 1,
        });
        assert!(plan_row(&row).is_err(), "range of length {count}");
        row.pop();
    }
    row.push(LinearOp::StoreOutputRange {
        start: 0,
        count: 2,
        stride: 0,
    });
    assert_eq!(plan_row(&row).unwrap().output_count(), 3);
}

#[test]
fn compile_residual_rows_accepts_linear_solve_component() {
    let row = vec![
        LinearOp::Const { dst: 0, value: 0.0 },
        LinearOp::Const { dst: 1, value: 1.0 },
        LinearOp::Const { dst: 2, value: 2.0 },
        LinearOp::Const { dst: 3, value: 0.0 },
        LinearOp::Const { dst: 4, value: 4.0 },
        LinearOp::Const { dst: 5, value: 6.0 },
        LinearOp::LinearSolveComponent {
            dst: 6,
            matrix_start: 0,
            rhs_start: 4,
            n: 2,
            component: 0,
        },
        LinearOp::StoreOutput { src: 6 },
    ];

    let compiled = compile_residual_rows(&[row]).expect("compiled row");
    let mut out = [0.0];
    compiled.call(&[], &[], 0.0, &mut out).expect("row eval");
    assert!((out[0] - 3.0).abs() <= f64::EPSILON);
    assert_eq!(compiled.jit_call_count(), 1);
}

#[test]
fn compiled_rows_use_ieee_division_semantics() {
    let division_row = |lhs| {
        vec![
            LinearOp::Const { dst: 0, value: lhs },
            LinearOp::Const { dst: 1, value: 0.0 },
            LinearOp::Binary {
                dst: 2,
                op: BinaryOp::Div,
                lhs: 0,
                rhs: 1,
            },
            LinearOp::StoreOutput { src: 2 },
        ]
    };
    let compiled =
        compile_residual_rows(&[division_row(0.0), division_row(-1.0)]).expect("compiled rows");
    let mut out = [0.0; 2];

    compiled.call(&[], &[], 0.0, &mut out).expect("row eval");

    assert!(out[0].is_nan());
    assert_eq!(out[1], f64::NEG_INFINITY);
    assert_eq!(
        compiled.jit_call_count(),
        1,
        "small programs share one JIT batch"
    );
}

#[test]
fn runtime_register_scratch_allocation_failure_is_error() {
    let plan = RowPlan {
        ops: Box::new([]),
        reg_count: usize::MAX,
        output_count: 1,
        input_requirements: InputRequirements::default(),
    };
    let mut scratch = Vec::new();
    let mut out = [0.0];

    let err = execute_row(
        &plan,
        &mut scratch,
        row_inputs(&[], &[], 0.0, None, &[]),
        &mut out,
    )
    .expect_err("oversized register scratch should report an error");

    assert!(
        matches!(&err, CompileError::Backend(message) if message.contains("runtime register scratch allocation overflow")),
        "unexpected error: {err}"
    );
}

#[test]
fn general_runtime_linear_solve_component_rejects_zero_size() {
    let row = vec![
        LinearOp::LinearSolveComponent {
            dst: 0,
            matrix_start: 0,
            rhs_start: 0,
            n: 0,
            component: 0,
        },
        LinearOp::StoreOutput { src: 0 },
    ];
    let plan = plan_row(&row).expect("zero-size linear solve plan should prevalidate");
    let mut scratch = Vec::new();
    let mut out = [0.0];

    let err = execute_row(
        &plan,
        &mut scratch,
        row_inputs(&[], &[], 0.0, None, &[]),
        &mut out,
    )
    .expect_err("zero-size linear solve should report an error");

    assert!(
        matches!(&err, CompileError::Backend(message) if message.contains("zero size")),
        "unexpected error: {err}"
    );
}

#[test]
fn compiled_residual_invokes_jit_and_matches_interpreter_for_representative_row() {
    let row = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::LoadP { dst: 1, index: 0 },
        LinearOp::LoadTime { dst: 2 },
        LinearOp::Binary {
            dst: 3,
            op: BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::Unary {
            dst: 4,
            op: UnaryOp::Sin,
            arg: 2,
        },
        LinearOp::Binary {
            dst: 5,
            op: BinaryOp::Add,
            lhs: 3,
            rhs: 4,
        },
        LinearOp::Compare {
            dst: 6,
            op: CompareOp::Gt,
            lhs: 5,
            rhs: 1,
        },
        LinearOp::Select {
            dst: 7,
            cond: 6,
            if_true: 5,
            if_false: 1,
        },
        LinearOp::StoreOutput { src: 7 },
    ];
    let plan = plan_row(&row).expect("plan row");
    let mut scratch = Vec::new();
    let mut expected = [0.0];
    execute_row(
        &plan,
        &mut scratch,
        row_inputs(&[3.0], &[2.0], 0.5, None, &[]),
        &mut expected,
    )
    .expect("interp");
    let compiled = compile_residual_rows(&[row]).expect("compile row");
    let mut out = [0.0];

    compiled
        .call(&[3.0], &[2.0], 0.5, &mut out)
        .expect("jit row eval");

    assert!((out[0] - expected[0]).abs() <= f64::EPSILON * 64.0);
    assert_eq!(compiled.jit_call_count(), 1);
}

#[test]
fn compiled_compare_equality_is_exact_not_epsilon_based() {
    let row = vec![
        LinearOp::Const { dst: 0, value: 0.0 },
        LinearOp::Const {
            dst: 1,
            value: f64::MIN_POSITIVE,
        },
        LinearOp::Compare {
            dst: 2,
            op: CompareOp::Eq,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::Compare {
            dst: 3,
            op: CompareOp::Ne,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::Binary {
            dst: 4,
            op: BinaryOp::Add,
            lhs: 2,
            rhs: 3,
        },
        LinearOp::StoreOutput { src: 4 },
    ];
    let compiled = compile_residual_rows(&[row]).expect("compiled row");
    let mut out = [0.0];

    compiled.call(&[], &[], 0.0, &mut out).expect("row eval");

    assert_eq!(out[0], 1.0);
}

#[test]
fn compiled_logical_not_inverts_boolean_value() {
    let row = vec![
        LinearOp::Const { dst: 0, value: 1.0 },
        LinearOp::Unary {
            dst: 1,
            op: UnaryOp::Not,
            arg: 0,
        },
        LinearOp::Const { dst: 2, value: 0.0 },
        LinearOp::Unary {
            dst: 3,
            op: UnaryOp::Not,
            arg: 2,
        },
        LinearOp::Binary {
            dst: 4,
            op: BinaryOp::Sub,
            lhs: 3,
            rhs: 1,
        },
        LinearOp::StoreOutput { src: 4 },
    ];
    let compiled = compile_residual_rows(&[row]).expect("compiled row");
    let mut out = [0.0];

    compiled.call(&[], &[], 0.0, &mut out).expect("row eval");

    assert_eq!(out[0], 1.0);
}

#[test]
fn compiled_jacobian_invokes_jit_with_seed_pointer() {
    let row = vec![
        LinearOp::LoadSeed { dst: 0, index: 0 },
        LinearOp::LoadY { dst: 1, index: 0 },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ];
    let compiled = compile_jacobian_rows(&[row]).expect("compiled row");
    let mut out = [0.0];

    compiled
        .call(&[4.0], &[], 0.0, &[3.0], &mut out)
        .expect("jacobian row eval");

    assert_eq!(out[0], 7.0);
    assert_eq!(compiled.jit_call_count(), 1);
}

#[test]
fn compiled_tensor_load_preserves_primal_and_seed_lanes() {
    let row = vec![
        LinearOp::TensorLoad {
            dst_start: 0,
            input: rumoca_ir_solve::TensorInputKind::Y,
            input_start: 1,
            count: 2,
            seed_start: Some(0),
            lanes: 2,
        },
        LinearOp::StoreOutput { src: 0 },
        LinearOp::StoreOutput { src: 1 },
        LinearOp::StoreOutput { src: 2 },
        LinearOp::StoreOutput { src: 3 },
    ];
    let compiled = compile_jacobian_rows(&[row]).expect("compiled tensor load");
    let mut out = [0.0; 4];

    compiled
        .call(&[10.0, 20.0, 30.0], &[], 0.0, &[2.0, 3.0], &mut out)
        .expect("tensor load row eval");

    assert_eq!(out, [20.0, 2.0, 30.0, 3.0]);
    assert_eq!(compiled.jit_call_count(), 1);
}

#[test]
fn compiled_table_row_invokes_jit_with_active_external_tables() {
    let table_id = 7.0;
    let tables = [ExternalTableData {
        id: table_id as u64,
        data: vec![vec![0.0, 10.0], vec![2.0, 14.0]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: table_id,
        },
        LinearOp::Const { dst: 1, value: 1.0 },
        LinearOp::Const { dst: 2, value: 1.0 },
        LinearOp::TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Value,
            dst: 3,
            table_id: 0,
            column: 1,
            input: 2,
        },
        LinearOp::StoreOutput { src: 3 },
    ];
    let compiled = compile_residual_rows(&[row]).expect("compiled row");
    let mut out = [0.0];

    compiled
        .call_with_external_tables(&[], &[], 0.0, &tables, &mut out)
        .expect("table row eval");

    assert!((out[0] - 12.0).abs() <= f64::EPSILON);
    assert_eq!(compiled.jit_call_count(), 1);
}

#[test]
fn general_runtime_table_lookup_failure_is_error_not_silent_zero() {
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: 42.0,
        },
        LinearOp::Const { dst: 1, value: 1.0 },
        LinearOp::Const { dst: 2, value: 1.0 },
        LinearOp::TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Value,
            dst: 3,
            table_id: 0,
            column: 1,
            input: 2,
        },
        LinearOp::StoreOutput { src: 3 },
    ];
    let plan = plan_row(&row).expect("general plan");
    let mut scratch = Vec::new();

    let err = execute_row(
        &plan,
        &mut scratch,
        row_inputs(&[], &[], 0.0, None, &[]),
        &mut [0.0],
    )
    .expect_err("missing table should report an evaluation error");

    assert!(matches!(err, CompileError::SourceOperation {
        kind: crate::NativeSourceFault::ExternalTable, message, ..
    } if message.contains("table id 42")));
}

#[test]
fn general_runtime_table_lookup_invalid_column_is_error_not_clamped() {
    let table_id = 7.0;
    let tables = [ExternalTableData {
        id: table_id as u64,
        data: vec![vec![0.0, 10.0], vec![2.0, 14.0]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: table_id,
        },
        LinearOp::Const { dst: 1, value: 2.0 },
        LinearOp::Const { dst: 2, value: 1.0 },
        LinearOp::TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Value,
            dst: 3,
            table_id: 0,
            column: 1,
            input: 2,
        },
        LinearOp::StoreOutput { src: 3 },
    ];
    let plan = plan_row(&row).expect("general plan");
    let mut scratch = Vec::new();

    let err = execute_row(
        &plan,
        &mut scratch,
        row_inputs(&[], &[], 0.0, None, &tables),
        &mut [0.0],
    )
    .expect_err("invalid table column should report an evaluation error");

    assert!(
        matches!(err, CompileError::SourceOperation {
            kind: crate::NativeSourceFault::ExternalTable, message, ..
        } if message.contains("column 2")),
        "invalid column error should mention the requested column"
    );
}

#[test]
fn simple_runtime_missing_y_input_is_error_not_zero() {
    let row = vec![
        LinearOp::LoadY { dst: 0, index: 1 },
        LinearOp::StoreOutput { src: 0 },
    ];
    let plan = plan_row(&row).expect("simple plan");
    let mut scratch = Vec::new();

    let err = execute_row(
        &plan,
        &mut scratch,
        row_inputs(&[5.0], &[], 0.0, None, &[]),
        &mut [0.0],
    )
    .expect_err("undersized y vector should report an error");

    assert!(matches!(err, CompileError::Input(message) if message.contains("missing y[1]")));
}

#[test]
fn simple_runtime_missing_p_input_is_error_not_zero() {
    let row = vec![
        LinearOp::LoadP { dst: 0, index: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    let plan = plan_row(&row).expect("simple plan");
    let mut scratch = Vec::new();

    let err = execute_row(
        &plan,
        &mut scratch,
        row_inputs(&[], &[], 0.0, None, &[]),
        &mut [0.0],
    )
    .expect_err("undersized p vector should report an error");

    assert!(matches!(err, CompileError::Input(message) if message.contains("missing p[0]")));
}

#[test]
fn general_runtime_missing_seed_input_is_error_not_zero() {
    let row = vec![
        LinearOp::LoadSeed { dst: 0, index: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    let plan = plan_row(&row).expect("general plan");
    let mut scratch = Vec::new();

    let err = execute_row(
        &plan,
        &mut scratch,
        row_inputs(&[], &[], 0.0, None, &[]),
        &mut [0.0],
    )
    .expect_err("missing seed vector should report an error");

    assert!(matches!(err, CompileError::Input(message) if message.contains("missing seed[0]")));
}

#[test]
fn plan_row_rejects_input_requirement_overflow() {
    let row = vec![
        LinearOp::LoadY {
            dst: 0,
            index: usize::MAX,
        },
        LinearOp::StoreOutput { src: 0 },
    ];

    let err = match plan_row(&row) {
        Ok(_) => panic!("input requirement overflow must fail planning"),
        Err(err) => err,
    };

    assert!(
        matches!(err, CompileError::Backend(ref message) if message.contains("y input requirement overflow")),
        "unexpected error: {err}"
    );
}

#[test]
fn plan_row_rejects_random_state_register_range_overflow() {
    let row = vec![
        LinearOp::Const { dst: 0, value: 1.0 },
        LinearOp::RandomResult {
            dst: 1,
            generator: rumoca_ir_solve::RandomGenerator::Xorshift64Star,
            state_start: u32::MAX,
            state_len: 2,
        },
        LinearOp::StoreOutput { src: 1 },
    ];

    let err = match plan_row(&row) {
        Ok(_) => panic!("random state register overflow must fail planning"),
        Err(err) => err,
    };

    assert!(
        matches!(err, CompileError::Backend(ref message) if message.contains("random state register overflow")),
        "unexpected error: {err}"
    );
}

#[test]
fn plan_row_rejects_linear_solve_register_range_overflow() {
    let row = vec![
        LinearOp::LinearSolveComponent {
            dst: 0,
            matrix_start: 0,
            rhs_start: 0,
            n: usize::MAX,
            component: 0,
        },
        LinearOp::StoreOutput { src: 0 },
    ];

    let err = match plan_row(&row) {
        Ok(_) => panic!("linear solve matrix overflow must fail planning"),
        Err(err) => err,
    };

    assert!(
        matches!(err, CompileError::Backend(ref message) if message.contains("linear solve matrix size overflow")),
        "unexpected error: {err}"
    );
}

#[test]
fn compiled_residual_prevalidates_inputs_before_mutating_output() {
    let rows = vec![
        vec![
            LinearOp::Const { dst: 0, value: 1.0 },
            LinearOp::StoreOutput { src: 0 },
        ],
        vec![
            LinearOp::LoadY { dst: 0, index: 1 },
            LinearOp::StoreOutput { src: 0 },
        ],
    ];
    let compiled = compile_residual_rows(&rows).expect("compiled rows");
    let mut out = [9.0, 9.0];

    let err = compiled
        .call(&[5.0], &[], 0.0, &mut out)
        .expect_err("compiled call should validate inputs before row execution");

    assert!(matches!(err, CompileError::Input(message) if message.contains("missing y[1]")));
    assert_eq!(out, [9.0, 9.0]);
}

#[test]
fn compiled_jacobian_prevalidates_seed_before_mutating_output() {
    let rows = vec![vec![
        LinearOp::LoadSeed { dst: 0, index: 1 },
        LinearOp::StoreOutput { src: 0 },
    ]];
    let compiled = compile_jacobian_rows(&rows).expect("compiled rows");
    let mut out = [9.0];

    let err = compiled
        .call(&[], &[], 0.0, &[1.0], &mut out)
        .expect_err("compiled Jacobian call should validate seed length before execution");

    assert!(matches!(err, CompileError::Input(message) if message.contains("missing seed[1]")));
    assert_eq!(out, [9.0]);
}

#[test]
fn compiled_residual_program_writes_multiple_outputs() {
    // One self-contained program with two outputs that share register 0
    // (the operand-once shape produced by the scalarizer for matmul/linsolve).
    let row = vec![
        LinearOp::LoadP { dst: 0, index: 0 }, // shared operand
        LinearOp::Const { dst: 1, value: 2.0 },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        }, // out0 = p0 * 2
        LinearOp::StoreOutput { src: 2 },
        LinearOp::Binary {
            dst: 3,
            op: BinaryOp::Add,
            lhs: 0,
            rhs: 2,
        }, // out1 = p0 + out0
        LinearOp::StoreOutput { src: 3 },
    ];
    let plan = plan_row(&row).expect("plan");
    assert_eq!(plan.output_count(), 2);

    let compiled = compile_residual_rows(&[row]).expect("compiled program");
    assert_eq!(compiled.rows(), 1, "one program, two outputs");
    let mut out = [0.0, 0.0];
    compiled.call(&[], &[5.0], 0.0, &mut out).expect("eval");
    assert_eq!(out[0], 10.0); // 5 * 2
    assert_eq!(out[1], 15.0); // 5 + 10
}

#[test]
fn table_host_trampolines_return_fault_status_without_publishing() {
    let mut value = 99.0;
    // SAFETY: every callback receives one live writable result cell.
    let status = unsafe { rumoca_host_table_bounds_min(42.0, &mut value) };
    assert_table_host_fault(status, value);
    // SAFETY: the result cell remains live across this callback.
    let status = unsafe { rumoca_host_table_bounds_max(42.0, &mut value) };
    assert_table_host_fault(status, value);
    // SAFETY: the result cell remains live across this callback.
    let status = unsafe { rumoca_host_table_lookup(42.0, 1.0, 1.0, &mut value) };
    assert_table_host_fault(status, value);
    // SAFETY: the result cell remains live across this callback.
    let status = unsafe { rumoca_host_table_lookup_slope(42.0, 1.0, 1.0, &mut value) };
    assert_table_host_fault(status, value);
    // SAFETY: the result cell remains live across this callback.
    let status = unsafe { rumoca_host_table_next_event(42.0, 0.0, &mut value) };
    assert_table_host_fault(status, value);
}

fn assert_table_host_fault(status: u8, value: f64) {
    assert_eq!(status, status::TABLE_FAILURE);
    assert!(matches!(
        status::check(status),
        Err(CompileError::SourceOperation {
            kind: crate::NativeSourceFault::ExternalTable,
            ..
        })
    ));
    assert_eq!(value, 99.0);
}

#[test]
fn cranelift_panics_are_typed_backend_errors_at_the_adapter_boundary() {
    let error = catch_cranelift_unwind("oversized relocation", || -> () {
        panic!("relative relocation exceeds i32")
    })
    .expect_err("Cranelift panic must not cross the adapter boundary");
    assert_eq!(
        error.to_string(),
        "cranelift execution error: Cranelift oversized relocation failed: relative relocation exceeds i32"
    );
}

#[test]
fn assignment_table_fault_is_decoded_inside_its_invocation_scope() {
    let tables = [ExternalTableData {
        id: 42,
        data: vec![vec![0.0, 10.0], vec![2.0, 14.0]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    let row = vec![
        LinearOp::LoadP { dst: 0, index: 0 },
        LinearOp::LoadP { dst: 1, index: 1 },
        LinearOp::Const { dst: 2, value: 1.0 },
        LinearOp::TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Value,
            dst: 3,
            table_id: 0,
            column: 1,
            input: 2,
        },
        LinearOp::StoreOutput { src: 3 },
    ];
    let compiled = compile_assignment_schedule(&[row], &[0]).unwrap();
    for p in [[43.0, 1.0], [42.0, 2.0]] {
        let mut y = [99.0];
        let error = compiled
            .call_with_external_tables(&mut y, &p, 0.0, &tables)
            .unwrap_err();
        assert!(
            matches!(
                &error,
                CompileError::SourceOperation {
                    kind: crate::NativeSourceFault::ExternalTable,
                    ..
                }
            ),
            "{error}"
        );
        assert_eq!(y, [99.0], "failed lookup must not publish its assignment");
        compiled
            .call_with_external_tables(&mut y, &[42.0, 1.0], 0.0, &tables)
            .unwrap();
        assert_eq!(
            y,
            [12.0],
            "the next invocation must retain normal lookup semantics"
        );
    }
}

fn tensor_table_dual_row(input: rumoca_ir_solve::TensorInputKind) -> Vec<LinearOp> {
    vec![
        LinearOp::TensorLoad {
            dst_start: 0,
            input,
            input_start: 2,
            count: 2,
            seed_start: Some(3),
            lanes: 2,
        },
        LinearOp::Const {
            dst: 4,
            value: 42.0,
        },
        LinearOp::Const { dst: 5, value: 1.0 },
        LinearOp::TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Value,
            dst: 6,
            table_id: 4,
            column: 5,
            input: 0,
        },
        LinearOp::TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Slope,
            dst: 7,
            table_id: 4,
            column: 5,
            input: 0,
        },
        LinearOp::Binary {
            dst: 8,
            op: BinaryOp::Mul,
            lhs: 7,
            rhs: 1,
        },
        LinearOp::StoreOutput { src: 6 },
        LinearOp::StoreOutput { src: 8 },
        LinearOp::StoreOutput { src: 2 },
        LinearOp::StoreOutput { src: 3 },
    ]
}

#[test]
fn native_curvature_is_read_from_the_active_table() {
    let rows = [vec![
        LinearOp::Const { dst: 0, value: 1.0 },
        LinearOp::LoadY { dst: 1, index: 0 },
        LinearOp::TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Curvature,
            dst: 2,
            table_id: 0,
            column: 0,
            input: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ]];
    let compiled = compile_jacobian_rows(&rows).unwrap();
    for scale in [1., -0.25] {
        let tables = [ExternalTableData {
            id: 1,
            data: (0..5)
                .map(|i| vec![f64::from(i), scale * f64::from(i * i)])
                .collect(),
            columns: vec![2],
            smoothness: 2,
            extrapolation: 2,
            axis: rumoca_core::TableAxis::Abscissa,
        }];
        let mut output = [f64::NAN];
        compiled
            .call_with_external_tables(&[1.25], &[], 0., &[], &tables, &mut output)
            .unwrap();
        assert_eq!(output, [2. * scale]);
    }
}

#[test]
fn native_tensor_table_dual_load_preserves_values_seeds_and_preflight() {
    use rumoca_ir_solve::TensorInputKind;
    let tables = [ExternalTableData {
        id: 42,
        data: vec![vec![0.0, 10.0], vec![2.0, 14.0]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    let input = [0.0, 0.0, 0.5, 1.0];
    let seed = [0.0, 0.0, 0.0, 2.0, 3.0];
    for kind in [TensorInputKind::Y, TensorInputKind::P] {
        let compiled = compile_jacobian_rows(&[tensor_table_dual_row(kind)]).unwrap();
        // This must fail before a before-fix build could invoke undersized pointers.
        let expected = match kind {
            TensorInputKind::Y => InputRequirements {
                y_len: 4,
                p_len: 0,
                seed_len: 5,
            },
            TensorInputKind::P => InputRequirements {
                y_len: 0,
                p_len: 4,
                seed_len: 5,
            },
        };
        assert_eq!(compiled.input_requirements(), expected);
        let (y, p) = match kind {
            TensorInputKind::Y => (input.as_slice(), &[][..]),
            TensorInputKind::P => (&[][..], input.as_slice()),
        };
        let mut output = [99.0; 4];
        compiled
            .call_with_external_tables(y, p, 0.0, &seed, &tables, &mut output)
            .unwrap();
        assert_eq!(output, [11.0, 4.0, 1.0, 3.0]);

        for (bad_y, bad_p, bad_seed, vector) in [
            (
                &[][..],
                &[][..],
                seed.as_slice(),
                match kind {
                    TensorInputKind::Y => "y",
                    TensorInputKind::P => "p",
                },
            ),
            (y, p, &seed[..4], "seed"),
        ] {
            output = [99.0; 4];
            let calls = compiled.jit_call_count();
            let error = compiled
                .call_with_external_tables(bad_y, bad_p, 0.0, bad_seed, &tables, &mut output)
                .unwrap_err();
            assert!(
                matches!(error, CompileError::Input(ref message) if message.contains(&format!("missing {vector}["))),
                "{error}"
            );
            assert_eq!(output, [99.0; 4]);
            assert_eq!(
                compiled.jit_call_count(),
                calls,
                "preflight must precede native entry"
            );
        }
        output = [99.0; 4];
        let error = compiled
            .call_with_external_tables(y, p, 0.0, &seed, &[], &mut output)
            .unwrap_err();
        assert!(
            matches!(
                error,
                CompileError::SourceOperation {
                    kind: crate::NativeSourceFault::ExternalTable,
                    ..
                }
            ),
            "{error}"
        );
        assert_eq!(output, [99.0; 4]);
        compiled
            .call_with_external_tables(y, p, 0.0, &seed, &tables, &mut output)
            .unwrap();
        assert_eq!(output, [11.0, 4.0, 1.0, 3.0]);
    }
}

fn native_table_fault_after_sine_row() -> Vec<LinearOp> {
    vec![
        LinearOp::LoadP { dst: 0, index: 0 },
        LinearOp::Const { dst: 1, value: 1.0 },
        LinearOp::LoadY { dst: 2, index: 0 },
        LinearOp::Unary {
            dst: 3,
            op: UnaryOp::Sin,
            arg: 2,
        },
        LinearOp::TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Value,
            dst: 4,
            table_id: 0,
            column: 1,
            input: 3,
        },
        LinearOp::StoreOutput { src: 4 },
    ]
}

// The native sine callback is an independent invocation witness: the RowPlan
// interpreter evaluates sine directly and cannot increment this counter.
#[test]
fn native_table_fault_is_reported_by_whole_native_entry() {
    let compiled = compile_residual_rows(&[native_table_fault_after_sine_row()]).unwrap();
    super::host_runtime::take_sin_calls();
    let mut output = [99.0];
    let error = compiled
        .call_with_external_tables(&[0.5], &[42.0], 0.0, &[], &mut output)
        .unwrap_err();
    assert!(
        matches!(
            error,
            CompileError::SourceOperation {
                kind: crate::NativeSourceFault::ExternalTable,
                ..
            }
        ),
        "{error}"
    );
    assert_eq!(
        super::host_runtime::take_sin_calls(),
        1,
        "the native entry must reach the table fault"
    );
    assert_eq!(output, [99.0]);
}

#[test]
fn native_table_fault_is_reported_by_selected_native_entry() {
    let compiled =
        super::compile_selectable_residual_rows(&[native_table_fault_after_sine_row()], None)
            .unwrap();
    super::host_runtime::take_sin_calls();
    let mut output = vec![99.0];
    let error = compiled
        .call_program_outputs(0, &[0.5], &[42.0], 0.0, &[], &mut output)
        .unwrap_err();
    assert!(
        matches!(
            error,
            CompileError::SourceOperation {
                kind: crate::NativeSourceFault::ExternalTable,
                ..
            }
        ),
        "{error}"
    );
    assert_eq!(
        super::host_runtime::take_sin_calls(),
        1,
        "selected native entry must reach the table fault"
    );
    assert_eq!(output, [99.0]);
}

#[test]
fn native_table_fault_is_reported_by_directional_native_entry() {
    let compiled = compile_jacobian_rows(&[native_table_fault_after_sine_row()]).unwrap();
    super::host_runtime::take_sin_calls();
    let mut output = [99.0];
    let error = compiled
        .call_with_external_tables(&[0.5], &[42.0], 0.0, &[], &[], &mut output)
        .unwrap_err();
    assert!(
        matches!(
            error,
            CompileError::SourceOperation {
                kind: crate::NativeSourceFault::ExternalTable,
                ..
            }
        ),
        "{error}"
    );
    assert_eq!(
        super::host_runtime::take_sin_calls(),
        1,
        "directional native entry must reach the table fault"
    );
    assert_eq!(output, [99.0]);
}

/// A typed product larger than the static unroll calls the host kernel, and
/// its outputs keep the generated loop's summation order bit for bit.
#[test]
fn a_large_typed_matrix_product_runs_in_the_host_kernel_with_identical_bits() {
    use rumoca_ir_solve as solve;
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("typed_matrix_kernel.mo"),
        0,
        1,
    );
    let domain = solve::SolveIntegerDomain::construct(i64::MIN, i64::MAX).expect("Integer domain");
    let profile =
        solve::SolveArithmeticProfile::construct(solve::SolveRealFormat::Binary64, domain);
    let real = solve::SolveScalarType::real(profile);
    let (rows, inner, columns) = (9_usize, 8_usize, 7_usize);
    let tensor =
        |extents: Vec<u32>| solve::SolveValueType::tensor(real, extents).expect("tensor type");
    let (lhs_type, rhs_type) = (tensor(vec![9, 8]), tensor(vec![8, 7]));
    let product_type = tensor(vec![9, 7]);
    let mut owner_id = None;
    let table = solve::SolvePureCallTable::construct(profile, |table| {
        owner_id = Some(table.add_owner(
            solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(5).expect("nonzero")),
            vec![lhs_type.clone(), rhs_type.clone()],
            vec![solve::SolvePureCallOutput::result(product_type.clone())],
            span,
            |program, inputs, outputs| {
                let lhs = program.load(inputs[0], span)?;
                let rhs = program.load(inputs[1], span)?;
                let product = program.matrix_multiply(lhs, rhs, span)?;
                program.store(outputs[0], product, span)
            },
        )?);
        Ok(())
    })
    .expect("construct typed owner");
    let site = table
        .owner(owner_id.expect("owner issued"))
        .expect("owner resolves")
        .call_site();
    let value = |n: usize, seed: f64| -> Vec<f64> {
        (0..n)
            .map(|i| ((i as f64 + seed) * 0.618_033_988_7).sin() * 10_f64.powi(i as i32 % 5 - 2))
            .collect()
    };
    let (a, b) = (value(rows * inner, 0.3), value(inner * columns, 1.7));
    let inputs: Vec<f64> = a.iter().chain(&b).copied().collect();
    let compiled = crate::compile_pure_call_table(&table).expect("compile typed owner");
    let mut output = vec![f64::NAN; rows * columns];
    let (mut input_cells, mut output_cells) = (Vec::new(), Vec::new());
    super::host_runtime::take_matmul_calls();
    compiled
        .call_scalar_payload(
            rumoca_eval_solve::PureCallInvocation::Primal(&site),
            &inputs,
            &mut output,
            &mut input_cells,
            &mut output_cells,
        )
        .expect("execute typed owner");
    assert_eq!(super::host_runtime::take_matmul_calls(), 1);
    let want: Vec<f64> = (0..rows * columns)
        .map(|output| {
            let (i, j) = (output / columns, output % columns);
            (0..inner)
                .map(|k| a[i * inner + k] * b[k * columns + j])
                .reduce(|sum, term| sum + term)
                .unwrap_or(0.0)
        })
        .collect();
    assert!(
        output
            .iter()
            .zip(&want)
            .all(|(x, y)| x.to_bits() == y.to_bits()),
        "{output:?} vs {want:?}"
    );
}

/// `y[i] * seed[i]` per program when `seeded`, else `y[i] * (i + 1)`.
fn product_rows(count: usize, seeded: bool) -> Vec<Vec<LinearOp>> {
    (0..count)
        .map(|index| {
            vec![
                LinearOp::LoadY { dst: 0, index },
                if seeded {
                    LinearOp::LoadSeed { dst: 1, index }
                } else {
                    LinearOp::Const {
                        dst: 1,
                        value: (index + 1) as f64,
                    }
                },
                LinearOp::Binary {
                    dst: 2,
                    op: BinaryOp::Mul,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ]
        })
        .collect()
}

#[test]
fn selectable_residual_rows_answer_a_whole_call_with_one_batch() {
    let compiled = compile_selectable_residual_rows(&product_rows(5, false), None).unwrap();
    let y = [0.5, -1.25, 3.0, 1e-300, -0.0];
    let mut whole = [f64::NAN; 5];
    compiled.call(&y, &[], 0.0, &mut whole).unwrap();
    assert_eq!(
        compiled.jit_call_count(),
        1,
        "five small programs are one batch"
    );
    for (program, expected) in whole.iter().enumerate() {
        let selected = compiled
            .call_program_output((program, 0), &y, &[], 0.0, &[])
            .unwrap()
            .expect("selectable rows answer one program");
        assert_eq!(selected.to_bits(), expected.to_bits(), "program {program}");
    }
    assert_eq!(
        compiled.jit_call_count(),
        6,
        "a selected call still enters its program"
    );
}

#[test]
fn jacobian_rows_answer_a_whole_call_with_one_batch() {
    let compiled = compile_jacobian_rows(&product_rows(5, true)).unwrap();
    let y = [0.5, -1.25, 3.0, 1e-300, -0.0];
    let seed = [2.0, -0.5, 0.0, 1e300, 7.0];
    let mut whole = [f64::NAN; 5];
    compiled.call(&y, &[], 0.0, &seed, &mut whole).unwrap();
    // The test build also replays each batch through its programs to compare.
    let replayed = compiled.program_call_count();
    assert_eq!(
        replayed,
        1 + 5,
        "one batch, then its five programs as the check"
    );
    for (program, expected) in whole.iter().enumerate() {
        let selected = compiled
            .call_program_output((program, 0), &y, &[], 0.0, &seed, &[])
            .unwrap();
        assert_eq!(selected.to_bits(), expected.to_bits(), "program {program}");
    }
}

/// #683: a whole-call entry lowers no program body a second time. Each program
/// of a selectable residual or Jacobian row set is emitted once, into its own
/// function; whole calls reach it through that function.
#[test]
fn whole_call_entries_lower_each_distinct_body_once() {
    let residual = product_rows(5, false);
    let before = super::lowered_program_bodies_on_this_thread();
    let selectable = compile_selectable_residual_rows(&residual, None).unwrap();
    assert_eq!(
        super::lowered_program_bodies_on_this_thread() - before,
        residual.len(),
        "selectable residual rows"
    );
    let jacobian = product_rows(5, true);
    let before = super::lowered_program_bodies_on_this_thread();
    let directional = compile_jacobian_rows(&jacobian).unwrap();
    assert_eq!(
        super::lowered_program_bodies_on_this_thread() - before,
        1,
        "translated Jacobian rows share a body"
    );
    let y = [0.5, -1.25, 3.0, 1e-300, -0.0];
    let seed = [2.0, -0.5, 0.0, 1e300, 7.0];
    let (mut whole, mut tangent) = ([f64::NAN; 5], [f64::NAN; 5]);
    selectable.call(&y, &[], 0.0, &mut whole).unwrap();
    directional.call(&y, &[], 0.0, &seed, &mut tangent).unwrap();
    for program in 0..5 {
        let value = selectable
            .call_program_output((program, 0), &y, &[], 0.0, &[])
            .unwrap()
            .expect("selectable rows answer one program");
        let derivative = directional
            .call_program_output((program, 0), &y, &[], 0.0, &seed, &[])
            .unwrap();
        assert_eq!(
            whole[program].to_bits(),
            value.to_bits(),
            "program {program}"
        );
        assert_eq!(
            tangent[program].to_bits(),
            derivative.to_bits(),
            "program {program}"
        );
    }
}

/// Every call emitted into JIT code is a far call (`owned_jit_module.rs`): a
/// colocated callee gets a 32-bit displacement, which overflows once a module's
/// code lies far enough apart (seen on x86-64 with #683's whole-call batches).
/// No file but the helper's may declare a callee directly.
#[test]
fn every_emitted_call_declares_its_callee_through_the_far_call_helper() {
    let direct = concat!("declare_func", "_in_func(");
    let mut pending = vec![std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("src")];
    let mut offenders = Vec::new();
    while let Some(dir) = pending.pop() {
        for entry in std::fs::read_dir(&dir).unwrap() {
            let path = entry.unwrap().path();
            if path.is_dir() {
                pending.push(path);
            } else if path.extension().is_some_and(|extension| extension == "rs")
                && path
                    .file_name()
                    .is_some_and(|name| name != "owned_jit_module.rs")
                && std::fs::read_to_string(&path).unwrap().contains(direct)
            {
                offenders.push(path);
            }
        }
    }
    assert!(
        offenders.is_empty(),
        "direct callee declarations: {offenders:?}"
    );
}

/// A slice ends with the segment that reaches the operation bound, never
/// inside a segment, and never holds more segments than its limit.
#[test]
fn assignment_slices_end_on_the_segment_that_reaches_the_operation_bound() {
    let segment = |operations: usize| vec![LinearOp::Const { dst: 0, value: 0.0 }; operations];
    let bound = ASSIGNMENT_SLICE_OPERATIONS;
    let rows = [
        segment(bound - 1),
        segment(1),
        segment(1),
        segment(2 * bound),
    ];
    assert_eq!(assignment_slice_segments(&rows, usize::MAX), 2);
    assert_eq!(assignment_slice_segments(&rows[2..], usize::MAX), 2);
    assert_eq!(assignment_slice_segments(&rows[3..], usize::MAX), 1);
    assert_eq!(assignment_slice_segments(&rows, 1), 1);
    let small = [segment(1), segment(1), segment(1)];
    assert_eq!(assignment_slice_segments(&small, usize::MAX), 3);
    assert_eq!(assignment_slice_segments(&small, 2), 2);
}

/// A schedule past the operation bound compiles as several native functions,
/// and each segment still reads what the segments before it committed, also
/// across a cut.
#[test]
fn a_long_assignment_schedule_is_cut_between_segments_and_keeps_commit_order() {
    const SEGMENT_OPERATIONS: usize = 4;
    let segments = 2 * ASSIGNMENT_SLICE_OPERATIONS / SEGMENT_OPERATIONS + 10;
    let rows = (0..segments)
        .map(|segment| {
            vec![
                LinearOp::LoadY {
                    dst: 0,
                    index: segment,
                },
                LinearOp::Const { dst: 1, value: 1.0 },
                LinearOp::Binary {
                    dst: 2,
                    op: BinaryOp::Add,
                    lhs: 0,
                    rhs: 1,
                },
                LinearOp::StoreOutput { src: 2 },
            ]
        })
        .collect::<Vec<_>>();
    let targets = (1..=segments).collect::<Vec<_>>();
    let compiled = compile_assignment_schedule(&rows, &targets).unwrap();
    assert_eq!(compiled.slices, 3);
    let mut y = vec![f64::NAN; segments + 1];
    y[0] = 5.0;
    compiled.call(&mut y, &[], 0.0).unwrap();
    for (index, value) in y.iter().enumerate() {
        assert_eq!(*value, 5.0 + index as f64, "y[{index}]");
    }
}

#[test]
fn table_clock_is_read_at_each_call_and_selects_the_scheduled_float() {
    use rumoca_core::table_runtime::{TableClock, TableQuantity};

    let mut tables = [ExternalTableData {
        id: 1,
        data: vec![vec![0., 2.], vec![0.5, 2.], vec![0.5, 5.], vec![1., 5.]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 3,
        axis: rumoca_core::TableAxis::TimeParameters,
    }];
    let clock = Some(TableClock { start: 2, shift: 3 });
    let lookup = |dst, quantity| LinearOp::TableLookup {
        clock,
        quantity,
        dst,
        table_id: 0,
        column: 0,
        input: 1,
    };
    let row = vec![
        LinearOp::Const { dst: 0, value: 1. },
        LinearOp::LoadY { dst: 1, index: 0 },
        LinearOp::LoadP { dst: 2, index: 0 },
        LinearOp::LoadP { dst: 3, index: 1 },
        lookup(4, TableQuantity::Value),
        lookup(5, TableQuantity::Slope),
        lookup(6, TableQuantity::Curvature),
        LinearOp::TableNextEvent {
            clock,
            dst: 7,
            table_id: 0,
            time: 1,
        },
        LinearOp::StoreOutputRange {
            start: 4,
            count: 4,
            stride: 1,
        },
    ];
    let plan = plan_row(&row).unwrap();
    let compiled = compile_residual_rows(&[row]).unwrap();
    let check = |tables: &[ExternalTableData], time, p: [f64; 2], expected: [f64; 4]| {
        let mut out = [f64::NAN; 4];
        compiled
            .call_with_external_tables(&[time], &p, 0., tables, &mut out)
            .unwrap();
        assert_eq!(out, expected);
        let mut interpreted = [f64::NAN; 4];
        execute_row(
            &plan,
            &mut Vec::new(),
            row_inputs(&[time], &p, 0., None, tables),
            &mut interpreted,
        )
        .unwrap();
        assert_eq!(interpreted, expected);
    };
    check(&tables, 0.2, [0.3, 0.2], [0., 0., 0., 0.3]);
    check(&tables, 0.2, [0.2, 0.2], [2., 0., 0., 0.7]);
    check(&tables, 0.7_f64.next_down(), [0.2, 0.2], [2., 0., 0., 1.2]);
    check(&tables, 0.7, [0.2, 0.2], [5., 0., 0., 1.2]);

    // Akima reproduces this quadratic. All three quantities follow the
    // shifted origin and remain zero before the independent activation.
    tables[0].smoothness = 2;
    tables[0].data = (0..5)
        .map(|i| vec![f64::from(i), f64::from(i * i)])
        .collect();
    check(&tables, 2.25, [2.5, 1.], [0., 0., 0., 2.5]);
    check(&tables, 2.25, [2., 1.], [1.5625, 2.5, 2., 3.]);
    assert_eq!(compiled.jit_call_count(), 6);
}
