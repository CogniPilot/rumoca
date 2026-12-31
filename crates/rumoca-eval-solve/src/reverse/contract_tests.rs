//! Strict requests, register versions and continuous-table derivatives.
use super::*;
use rumoca_ir_solve::{LinearOp::*, TensorIndex};

fn span() -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name(file!()), 10, 20)
}

fn pullback(
    block: &ScalarProgramBlock,
    y: &[f64],
    context: RowEvalContext<'_>,
    weights: &[f64],
    gradient: &mut [f64],
    seeds: &mut [f64],
) -> Result<(), EvalSolveError> {
    let registers = block
        .programs()
        .iter()
        .map(|row| crate::required_registers(row))
        .collect::<Result<Vec<_>, _>>()?;
    reverse_scalar_block_vjp(
        &ScalarVjpProgram {
            block,
            row_registers: &registers,
            requirements: crate::scalar_program_block_input_requirements(block)?,
        },
        &ReverseInputs {
            y,
            p: &[],
            t: 0.,
            context,
        },
        weights,
        &mut ReverseCotangents {
            y: gradient,
            p: &mut [],
            seed: seeds,
        },
        &mut ReverseScratch::default(),
    )
}

#[test]
fn a_missing_rule_fails_before_an_earlier_row_can_publish_a_partial_gradient() {
    let rows = vec![
        vec![LoadY { dst: 0, index: 0 }, StoreOutput { src: 0 }],
        vec![
            Const { dst: 0, value: 1. },
            ImpureRandomInit { dst: 1, seed: 0 },
            StoreOutput { src: 1 },
        ],
    ];
    let block = ScalarProgramBlock::with_output_indices(rows, vec![span(); 2], vec![0, 1]).unwrap();
    let mut gradient = [4.];
    let error = pullback(
        &block,
        &[2.],
        Default::default(),
        &[2., 1.],
        &mut gradient,
        &mut [],
    )
    .unwrap_err();
    assert_eq!(gradient, [4.]);
    assert_eq!(error.source_span(), Some(span()));
    assert!(
        error
            .to_string()
            .contains("ImpureRandomInit at row 1, instruction 1"),
        "{error}"
    );
}

#[test]
fn output_written_before_a_register_is_reused_keeps_its_own_seed() {
    let row = vec![
        LoadY { dst: 0, index: 0 },
        StoreOutput { src: 0 },
        Binary {
            dst: 0,
            op: BinaryOp::Mul,
            lhs: 0,
            rhs: 0,
        },
        StoreOutputRange {
            start: 0,
            count: 1,
            stride: 1,
        },
    ];
    let block =
        ScalarProgramBlock::with_output_indices(vec![row], vec![span()], vec![0, 1]).unwrap();
    let mut gradient = [0.];
    pullback(
        &block,
        &[3.],
        Default::default(),
        &[4., 5.],
        &mut gradient,
        &mut [],
    )
    .unwrap();
    assert_eq!(gradient, [34.]);
}

#[test]
fn indexed_read_selects_one_strided_register_and_one_seed() {
    let row = vec![
        LoadY { dst: 0, index: 0 },
        Const { dst: 1, value: 0. },
        LoadY { dst: 2, index: 1 },
        Const { dst: 3, value: 2. },
        LoadIndexedRegister {
            dst: 4,
            base: 0,
            stride: 2,
            dimensions: vec![2].into(),
            indices: vec![TensorIndex::Runtime(3)].into(),
        },
        LoadIndexedSeed {
            dst: 5,
            base: 0,
            count: 2,
            index: 3,
        },
        Binary {
            dst: 6,
            op: BinaryOp::Mul,
            lhs: 4,
            rhs: 5,
        },
        StoreOutput { src: 6 },
    ];
    let block = ScalarProgramBlock::with_output_indices(vec![row], vec![span()], vec![0]).unwrap();
    let mut gy = [0.; 2];
    let mut gs = [0.; 2];
    pullback(
        &block,
        &[2., 3.],
        RowEvalContext {
            seed: Some(&[4., 5.]),
            ..Default::default()
        },
        &[1.],
        &mut gy,
        &mut gs,
    )
    .unwrap();
    assert_eq!(gy, [0., 5.]);
    assert_eq!(gs, [0., 3.]);
}

#[test]
fn akima_value_and_slope_pullbacks_follow_the_actual_interpolant() {
    let table = rumoca_core::ExternalTableData {
        id: 1,
        data: (0..5).map(|i| vec![i as f64, (i * i) as f64]).collect(),
        columns: vec![2],
        smoothness: 2,
        extrapolation: 2,
        axis: rumoca_core::TableAxis::Abscissa,
    };
    let tables = [table];
    let context = RowEvalContext {
        external_tables: Some(&tables),
        ..Default::default()
    };
    let row = vec![
        LoadY { dst: 0, index: 0 },
        Const { dst: 1, value: 1. },
        TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Value,
            dst: 2,
            table_id: 1,
            column: 1,
            input: 0,
        },
        TableLookup {
            clock: None,
            quantity: rumoca_core::table_runtime::TableQuantity::Slope,
            dst: 3,
            table_id: 1,
            column: 1,
            input: 0,
        },
        StoreOutputRange {
            start: 2,
            count: 2,
            stride: 1,
        },
    ];
    let block =
        ScalarProgramBlock::with_output_indices(vec![row], vec![span()], vec![0, 1]).unwrap();
    for (x, expected) in [(1.5, 11.), (-0.5, 0.), (4.5, 8.)] {
        let mut gy = [0.];
        pullback(&block, &[x], context, &[1., 4.], &mut gy, &mut []).unwrap();
        assert!((gy[0] - expected).abs() < 1e-10, "x={x}, gradient={gy:?}");
    }
}

#[test]
fn duplicated_dense_output_uses_the_last_writer_and_checks_gradient_capacity() {
    let rows = vec![
        vec![LoadY { dst: 0, index: 0 }, StoreOutput { src: 0 }],
        vec![LoadY { dst: 0, index: 1 }, StoreOutput { src: 0 }],
    ];
    let block = ScalarProgramBlock::with_output_indices(rows, vec![span(); 2], vec![0, 0]).unwrap();
    let mut gy = [0.; 2];
    pullback(
        &block,
        &[5., 6.],
        Default::default(),
        &[3.],
        &mut gy,
        &mut [],
    )
    .unwrap();
    assert_eq!(gy, [0., 3.]);
    let mut short = [11.];
    assert!(
        pullback(
            &block,
            &[5., 6.],
            Default::default(),
            &[3.],
            &mut short,
            &mut []
        )
        .is_err()
    );
    assert_eq!(short, [11.]);
}

#[test]
fn a_missing_runtime_table_is_atomic_across_rows() {
    let rows = vec![
        vec![LoadY { dst: 0, index: 0 }, StoreOutput { src: 0 }],
        vec![
            Const { dst: 0, value: 1. },
            LoadY { dst: 1, index: 0 },
            TableLookup {
                clock: None,
                quantity: rumoca_core::table_runtime::TableQuantity::Value,
                dst: 2,
                table_id: 0,
                column: 0,
                input: 1,
            },
            StoreOutput { src: 2 },
        ],
    ];
    let block = ScalarProgramBlock::with_output_indices(rows, vec![span(); 2], vec![0, 1]).unwrap();
    let mut gy = [17.];
    let error = pullback(
        &block,
        &[1.],
        Default::default(),
        &[1., 1.],
        &mut gy,
        &mut [],
    )
    .unwrap_err();
    assert!(matches!(
        error,
        EvalSolveError::ExternalTable {
            operation: "lookup",
            ..
        }
    ));
    assert_eq!(gy, [17.]);
}

/// `f(a, b) = (a·b + sin a, a / b)`: the row's pullback through the call is
/// one evaluation of its reverse owner and equals the analytic gradient.
#[test]
fn a_typed_call_pulls_back_through_its_reverse_owner() {
    use rumoca_ir_solve::{
        SolveArithmeticProfile, SolveBinaryOperator, SolveIntegerDomain, SolvePureCallIdentity,
        SolvePureCallOutput, SolvePureCallTable, SolveRealFormat, SolveScalarType,
        SolveUnaryOperator, SolveValueType,
    };
    let arithmetic = SolveArithmeticProfile::construct(
        SolveRealFormat::Binary64,
        SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
    );
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![real.clone(), real.clone()],
            vec![
                SolvePureCallOutput::result(real.clone()),
                SolvePureCallOutput::result(real.clone()),
            ],
            span(),
            |builder, inputs, outputs| {
                let a = builder.load(inputs[0], span())?;
                let b = builder.load(inputs[1], span())?;
                let product = builder.binary(SolveBinaryOperator::Multiply, a, b, span())?;
                let sine = builder.unary(SolveUnaryOperator::Sin, a, span())?;
                let first = builder.binary(SolveBinaryOperator::Add, product, sine, span())?;
                builder.store(outputs[0], first, span())?;
                let second = builder.binary(SolveBinaryOperator::Divide, a, b, span())?;
                builder.store(outputs[1], second, span())
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert!(table.owners()[0].reverse().is_some());
    let site = table.owners()[0].call_site();
    let rows = vec![vec![
        LoadY { dst: 0, index: 0 },
        LoadY { dst: 1, index: 1 },
        PureCall {
            dst_start: 2,
            input_starts: Box::new([0, 1]),
            site,
        },
        StoreOutputRange {
            start: 2,
            count: 2,
            stride: 1,
        },
    ]];
    let block = ScalarProgramBlock::with_program_spans(rows, vec![span()]).unwrap();
    let (a, b) = (0.8_f64, 1.7_f64);
    let weights = [1.3, -0.6];
    let mut gradient = [0.0; 2];
    pullback(
        &block,
        &[a, b],
        RowEvalContext {
            pure_calls: Some(&table),
            ..Default::default()
        },
        &weights,
        &mut gradient,
        &mut [],
    )
    .unwrap();
    let expected = [
        weights[0] * (b + a.cos()) + weights[1] / b,
        weights[0] * a - weights[1] * a / (b * b),
    ];
    for (actual, expected) in gradient.iter().zip(expected) {
        assert!(
            (actual - expected).abs() <= 1e-15 * expected.abs().max(1.0),
            "{actual:e} vs {expected:e}"
        );
    }
}

/// `f(a) = (exp a, a)`; the row returns `if true then f(a)[2] else f(a)[1]`
/// at `a = 1000`, where `exp a` overflows. The unselected output's zero
/// cotangent must pass nothing back, as the scalar sweep's untaken rule and
/// the column sweep both do: the gradient is 1.
#[test]
fn an_unselected_call_output_passes_nothing_back_through_the_reverse_owner() {
    use rumoca_ir_solve::{
        SolveArithmeticProfile, SolveIntegerDomain, SolvePureCallIdentity, SolvePureCallOutput,
        SolvePureCallTable, SolveRealFormat, SolveScalarType, SolveUnaryOperator, SolveValueType,
    };
    let arithmetic = SolveArithmeticProfile::construct(
        SolveRealFormat::Binary64,
        SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
    );
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![real.clone()],
            vec![
                SolvePureCallOutput::result(real.clone()),
                SolvePureCallOutput::result(real.clone()),
            ],
            span(),
            |builder, inputs, outputs| {
                let a = builder.load(inputs[0], span())?;
                let grown = builder.unary(SolveUnaryOperator::Exp, a, span())?;
                builder.store(outputs[0], grown, span())?;
                builder.store(outputs[1], a, span())
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert!(table.owners()[0].reverse().is_some());
    let site = table.owners()[0].call_site();
    let rows = vec![vec![
        LoadY { dst: 0, index: 0 },
        PureCall {
            dst_start: 1,
            input_starts: Box::new([0]),
            site,
        },
        Const { dst: 3, value: 1.0 },
        Select {
            dst: 4,
            cond: 3,
            if_true: 2,
            if_false: 1,
        },
        StoreOutput { src: 4 },
    ]];
    let block = ScalarProgramBlock::with_program_spans(rows, vec![span()]).unwrap();
    let mut gradient = [0.0];
    pullback(
        &block,
        &[1000.0],
        RowEvalContext {
            pure_calls: Some(&table),
            ..Default::default()
        },
        &[1.0],
        &mut gradient,
        &mut [],
    )
    .unwrap();
    assert_eq!(gradient, [1.0]);
}

#[test]
fn parameterized_table_time_and_origin_have_opposite_derivatives() {
    use rumoca_core::table_runtime::{TableClock, TableQuantity};

    let tables = [rumoca_core::ExternalTableData {
        id: 1,
        data: vec![vec![0., 10.], vec![2., 14.]].into(),
        columns: vec![2],
        smoothness: 1,
        extrapolation: 1,
        axis: rumoca_core::TableAxis::TimeParameters,
    }];
    let context = RowEvalContext {
        seed: Some(&[3., 11., 2.]),
        external_tables: Some(&tables),
        ..Default::default()
    };
    let rows = vec![vec![
        Const { dst: 0, value: 1. },
        LoadY { dst: 1, index: 0 },
        LoadY { dst: 2, index: 1 },
        LoadY { dst: 3, index: 2 },
        TableLookup {
            clock: Some(TableClock { start: 2, shift: 3 }),
            quantity: TableQuantity::Value,
            dst: 4,
            table_id: 0,
            column: 0,
            input: 1,
        },
        StoreOutput { src: 4 },
    ]];
    let tangent = crate::ad::lower_scalar_program_block_ad(&rows).unwrap();
    let block =
        |rows| ScalarProgramBlock::with_output_indices(rows, vec![span()], vec![0]).unwrap();
    let (primal, tangent) = (block(rows), block(tangent));
    for (start, slope) in [(3., 2.), (5., 0.)] {
        let y = [4., start, 3.];
        let mut derivative = [0.];
        crate::eval_scalar_program_block_with_context(
            &tangent,
            &y,
            &[],
            0.,
            context,
            &mut derivative,
        )
        .unwrap();
        assert_eq!(derivative, [slope]);
        let mut gradient = [0.; 3];
        pullback(&primal, &y, context, &[1.], &mut gradient, &mut []).unwrap();
        assert_eq!(gradient, [slope, 0., -slope]);
    }
}
