use super::*;

fn time_table() -> (f64, Vec<rumoca_core::ExternalTableData>) {
    let table_id = 1_u64;
    (
        table_id as f64,
        vec![rumoca_core::ExternalTableData {
            id: table_id,
            data: vec![vec![0.0, 10.0], vec![2.0, 14.0]].into(),
            columns: vec![2],
            smoothness: 1,
            extrapolation: 1,
            axis: rumoca_core::TableAxis::Abscissa,
        }],
    )
}

fn table_value_op() -> LinearOp {
    LinearOp::TableLookup {
        clock: None,
        quantity: rumoca_core::table_runtime::TableQuantity::Value,
        dst: 3,
        table_id: 0,
        column: 1,
        input: 2,
    }
}

#[test]
fn eval_row_supports_solve_ir_table_lookup_ops() {
    let (table_id, tables) = time_table();
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: table_id,
        },
        LinearOp::Const { dst: 1, value: 1.0 },
        LinearOp::Const { dst: 2, value: 1.0 },
        table_value_op(),
        LinearOp::StoreOutput { src: 3 },
    ];

    let value = eval_row_with_context(
        &row,
        &[],
        &[],
        0.0,
        RowEvalContext {
            external_tables: Some(&tables),
            ..Default::default()
        },
    )
    .expect("table lookup row should evaluate");

    assert!((value - 12.0).abs() <= 1.0e-12);
}

#[test]
fn eval_row_supports_solve_ir_table_bounds_and_next_event_ops() {
    let (table_id, tables) = time_table();
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: table_id,
        },
        LinearOp::Const { dst: 1, value: 0.0 },
        LinearOp::TableBounds {
            dst: 2,
            table_id: 0,
            max: true,
        },
        LinearOp::TableNextEvent {
            clock: None,
            dst: 3,
            table_id: 0,
            time: 1,
        },
        LinearOp::Binary {
            dst: 4,
            op: BinaryOp::Add,
            lhs: 2,
            rhs: 3,
        },
        LinearOp::StoreOutput { src: 4 },
    ];

    let value = eval_row_with_context(
        &row,
        &[],
        &[],
        0.0,
        RowEvalContext {
            external_tables: Some(&tables),
            ..Default::default()
        },
    )
    .expect("table bounds row should evaluate");

    assert!((value - 4.0).abs() <= 1.0e-12);
}

#[test]
fn eval_row_hydrates_serialized_external_table_data() {
    let table_id = 424_242.0;
    let model = rumoca_ir_solve::SolveModel {
        parameters: vec![table_id].into(),
        external_tables: rumoca_ir_solve::ExternalTables::new(vec![
            rumoca_core::ExternalTableData {
                id: table_id as u64,
                data: vec![vec![1.0, 0.0], vec![3.0, 1.0]].into(),
                columns: vec![2],
                smoothness: 3,
                extrapolation: 1,
                axis: rumoca_core::TableAxis::Abscissa,
            },
        ]),
        ..Default::default()
    };
    let row = vec![
        LinearOp::LoadP { dst: 0, index: 0 },
        LinearOp::Const { dst: 1, value: 0.0 },
        LinearOp::TableNextEvent {
            clock: None,
            dst: 2,
            table_id: 0,
            time: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ];

    let value = eval_row_with_context(
        &row,
        &[],
        &model.parameters,
        0.0,
        RowEvalContext {
            external_tables: Some(model.external_tables.as_slice()),
            ..Default::default()
        },
    )
    .expect("serialized table row should evaluate");

    assert!((value - 1.0).abs() <= 1.0e-12);
}

/// One `TableLookup` of `column` at `abscissa` over `tables`.
fn table_lookup_value(
    tables: &[rumoca_core::ExternalTableData],
    column: f64,
    abscissa: f64,
) -> f64 {
    let row = vec![
        LinearOp::Const { dst: 0, value: 1.0 },
        LinearOp::Const {
            dst: 1,
            value: column,
        },
        LinearOp::Const {
            dst: 2,
            value: abscissa,
        },
        table_value_op(),
        LinearOp::StoreOutput { src: 3 },
    ];
    eval_row_with_context(
        &row,
        &[],
        &[],
        0.0,
        RowEvalContext {
            external_tables: Some(tables),
            ..Default::default()
        },
    )
    .expect("table lookup row evaluates")
}

/// The `TableNextEvent` of `tables` at `time`.
fn table_next_event(tables: &[rumoca_core::ExternalTableData], time: f64) -> f64 {
    let row = vec![
        LinearOp::Const { dst: 0, value: 1.0 },
        LinearOp::Const {
            dst: 1,
            value: time,
        },
        LinearOp::TableNextEvent {
            clock: None,
            dst: 2,
            table_id: 0,
            time: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ];
    eval_row_with_context(
        &row,
        &[],
        &[],
        0.0,
        RowEvalContext {
            external_tables: Some(tables),
            ..Default::default()
        },
    )
    .expect("table next-event row evaluates")
}

#[test]
fn combi_table_1d_linear_segments_matches_omc_reference_values() {
    // Modelica.Blocks.Tables.CombiTable1Ds(table=[0,0; 1,2; 2,3],
    // smoothness=LinearSegments, extrapolation=HoldLastPoint). OpenModelica on
    // the same source reports y = 0, 1, 2, 2.5, 3 at t = 0, 0.5, 1, 1.5, 2 and
    // holds the last point (3) beyond the final abscissa.
    let tables = vec![rumoca_core::ExternalTableData {
        id: 1,
        data: vec![vec![0.0, 0.0], vec![1.0, 2.0], vec![2.0, 3.0]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    for (abscissa, expected) in [
        (0.0, 0.0),
        (0.5, 1.0),
        (1.0, 2.0),
        (1.5, 2.5),
        (2.0, 3.0),
        (2.5, 3.0),
    ] {
        let value = table_lookup_value(&tables, 1.0, abscissa);
        assert!(
            (value - expected).abs() <= 1.0e-12,
            "t={abscissa}: interpolated {value}, expected {expected}"
        );
    }
}

#[test]
fn combi_time_table_constant_segments_reports_knot_time_events_and_values() {
    // Modelica.Blocks.Sources.CombiTimeTable(table=[0,0; 1,1; 2,0],
    // smoothness=ConstantSegments, extrapolation=HoldLastPoint). OpenModelica on
    // the same source schedules time events at the knots t=1 and t=2, holds the
    // left segment value between them, and reports no further event past the
    // last knot.
    let tables = vec![rumoca_core::ExternalTableData {
        id: 1,
        data: vec![vec![0.0, 0.0], vec![1.0, 1.0], vec![2.0, 0.0]].into(),
        columns: vec![2],
        smoothness: 3,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];
    for (time, expected) in [(0.0, 1.0), (0.5, 1.0), (1.0, 2.0), (1.5, 2.0)] {
        let event = table_next_event(&tables, time);
        assert!(
            (event - expected).abs() <= 1.0e-12,
            "getNextTimeEvent at t={time}: {event}, expected knot {expected}"
        );
    }
    assert_eq!(
        table_next_event(&tables, 2.0),
        f64::MAX,
        "no time event is scheduled beyond the final knot"
    );
    for (time, expected) in [(0.5, 0.0), (1.0, 1.0), (1.5, 1.0), (2.0, 0.0)] {
        let value = table_lookup_value(&tables, 1.0, time);
        assert!(
            (value - expected).abs() <= 1.0e-12,
            "constant-segment value at t={time}: {value}, expected {expected}"
        );
    }
}

#[test]
fn eval_row_uses_context_external_tables() {
    let table_id = 515_151.0;
    let local_tables = vec![rumoca_core::ExternalTableData {
        id: table_id as u64,
        data: vec![vec![1.0, 10.0], vec![3.0, 30.0]].into(),
        columns: vec![2],
        smoothness: 3,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::Abscissa,
    }];

    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: table_id,
        },
        LinearOp::Const { dst: 1, value: 1.0 },
        LinearOp::Const { dst: 2, value: 2.0 },
        table_value_op(),
        LinearOp::StoreOutput { src: 3 },
    ];

    let value = eval_row_with_context(
        &row,
        &[],
        &[],
        0.0,
        RowEvalContext {
            external_tables: Some(&local_tables),
            ..Default::default()
        },
    )
    .expect("context table row should evaluate");

    assert!(
        (value - 10.0).abs() <= 1.0e-12,
        "expected local table value 10.0, got {value}"
    );
}

#[test]
fn eval_row_table_lookup_failure_is_error_not_silent_zero() {
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: 42.0,
        },
        LinearOp::Const { dst: 1, value: 1.0 },
        LinearOp::Const { dst: 2, value: 1.0 },
        table_value_op(),
        LinearOp::StoreOutput { src: 3 },
    ];

    let err = eval_row_with_context(
        &row,
        &[],
        &[],
        0.0,
        RowEvalContext {
            external_tables: Some(&[]),
            ..Default::default()
        },
    )
    .expect_err("missing table should report an evaluation error");

    let diagnostic = err.to_string();
    assert!(diagnostic.contains("external table lookup failed for table id 42 column 1:"));
    assert!(diagnostic.contains("was not provided"));
    let EvalSolveError::ExternalTable {
        operation,
        table_id,
        column,
        reason,
    } = err
    else {
        panic!("missing table should report an external table error");
    };
    assert_eq!(operation, "lookup");
    assert_eq!(table_id, 42.0);
    assert_eq!(column, Some(1.0));
    assert!(reason.contains("was not provided"));
}

#[test]
fn eval_row_missing_table_next_event_preserves_diagnostic_without_a_column() {
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: 42.0,
        },
        LinearOp::Const { dst: 1, value: 0.0 },
        LinearOp::TableNextEvent {
            clock: None,
            dst: 2,
            table_id: 0,
            time: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ];
    let error = eval_row_with_context(&row, &[], &[], 0.0, RowEvalContext::default())
        .expect_err("missing next-event table must fail");
    let diagnostic = error.to_string();
    let EvalSolveError::ExternalTable {
        operation,
        table_id,
        column,
        reason,
    } = error
    else {
        panic!("missing table must retain the external-table diagnostic");
    };
    assert_eq!(operation, "next event");
    assert_eq!(table_id, 42.0);
    assert_eq!(column, None);
    assert_eq!(
        diagnostic,
        format!("external table next event failed for table id 42: {reason}")
    );
    assert!(reason.contains("was not provided"));
}

#[test]
fn eval_row_table_lookup_invalid_column_is_error_not_clamped() {
    let (table_id, tables) = time_table();
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: table_id,
        },
        LinearOp::Const { dst: 1, value: 2.0 },
        LinearOp::Const { dst: 2, value: 1.0 },
        table_value_op(),
        LinearOp::StoreOutput { src: 3 },
    ];

    let err = eval_row_with_context(
        &row,
        &[],
        &[],
        0.0,
        RowEvalContext {
            external_tables: Some(&tables),
            ..Default::default()
        },
    )
    .expect_err("invalid table column should report an evaluation error");

    let EvalSolveError::ExternalTable {
        operation,
        table_id: err_table_id,
        column,
        reason,
    } = err
    else {
        panic!("invalid table column should report an external table error");
    };
    assert_eq!(operation, "lookup");
    assert_eq!(err_table_id, table_id);
    assert_eq!(column, Some(2.0));
    assert!(reason.contains("expected an integer in 1..=1"));
}

#[test]
fn eval_row_table_lookup_invalid_table_column_metadata_is_error_not_clamped() {
    let table_id = 616_161.0;
    let tables = vec![rumoca_core::ExternalTableData {
        id: table_id as u64,
        data: vec![vec![0.0, 10.0], vec![1.0, 20.0]].into(),
        columns: vec![3],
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
        LinearOp::Const { dst: 2, value: 0.0 },
        table_value_op(),
        LinearOp::StoreOutput { src: 3 },
    ];

    let err = eval_row_with_context(
        &row,
        &[],
        &[],
        0.0,
        RowEvalContext {
            external_tables: Some(&tables),
            ..Default::default()
        },
    )
    .expect_err("invalid table metadata column should report an evaluation error");

    let EvalSolveError::ExternalTable {
        operation,
        table_id: err_table_id,
        column,
        reason,
    } = err
    else {
        panic!("invalid table metadata should report an external table error");
    };
    assert_eq!(operation, "lookup");
    assert_eq!(err_table_id, table_id);
    assert_eq!(column, Some(1.0));
    assert!(reason.contains("maps output column 1 outside 2 data columns"));
}

#[test]
fn eval_row_table_lookup_invalid_table_id_is_error_not_saturating_cast() {
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: 18_446_744_073_709_551_616.0,
        },
        LinearOp::Const { dst: 1, value: 1.0 },
        LinearOp::Const { dst: 2, value: 1.0 },
        table_value_op(),
        LinearOp::StoreOutput { src: 3 },
    ];

    let err = eval_row_with_context(
        &row,
        &[],
        &[],
        0.0,
        RowEvalContext {
            external_tables: Some(&[]),
            ..Default::default()
        },
    )
    .expect_err("invalid table id should report an evaluation error");

    let EvalSolveError::ExternalTable {
        operation,
        table_id,
        column,
        reason,
    } = err
    else {
        panic!("invalid table id should report an external table error");
    };
    assert_eq!(operation, "lookup");
    assert_eq!(table_id, 18_446_744_073_709_551_616.0);
    assert_eq!(column, Some(1.0));
    assert!(reason.contains("invalid external table id"));
}

#[test]
fn table_opcode_helper_rejects_non_table_op() {
    let op = LinearOp::Const { dst: 0, value: 1.0 };
    let mut regs = vec![0.0];
    let mut initialized = vec![false];

    let err = apply_table_op(
        &mut regs,
        &mut initialized,
        &op,
        RowEvalContext::default(),
        None,
    )
    .expect_err("table helper should reject non-table op");

    assert!(matches!(
        err,
        EvalSolveError::InvalidLinearOp {
            helper: "table",
            op: "Const",
        }
    ));
}
