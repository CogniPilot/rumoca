use super::*;
use rumoca_ir_solve as solve;

#[test]
fn seeded_tensor_call_argument_packs_both_planes_with_one_transpose() {
    const WIDTH: usize = 193;
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("tensor_call_tangent.mo"),
        0,
        1,
    );
    let arithmetic = solve::SolveArithmeticProfile::BINARY64;
    let tensor =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(arithmetic), vec![WIDTH as u32])
            .unwrap();
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::MIN),
            vec![tensor.clone()],
            vec![solve::SolvePureCallOutput::result(tensor)],
            span,
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], span)?;
                builder.store(outputs[0], value, span)
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut builder = AdBuilder::new_with_span(SeedMode::SolverYAndP { p_seed_offset: 0 }, span);
    builder.store_output_mode = StoreOutputMode::Dual;
    for operation in [
        LinearOp::TensorLoad {
            dst_start: 0,
            input: solve::TensorInputKind::P,
            input_start: 0,
            count: WIDTH,
            seed_start: None,
            lanes: 1,
        },
        LinearOp::PureCall {
            dst_start: WIDTH as Reg,
            input_starts: Box::new([0]),
            site: table.owners()[0].call_site(),
        },
    ] {
        builder.lower_op(operation).unwrap();
    }
    assert!(matches!(
        builder.ops.as_slice(),
        [
            LinearOp::TensorLoad { lanes: 2, .. },
            LinearOp::TensorTranspose { columns: WIDTH, .. },
            LinearOp::PureCallDirectional { .. }
        ]
    ));
    builder
        .lower_op(LinearOp::StoreOutputRange {
            start: WIDTH as Reg,
            count: WIDTH,
            stride: 1,
        })
        .unwrap();
    let block = ScalarProgramBlock::with_source_span(
        vec![builder.ops],
        span.require_provenance("tensor call tangent control")
            .unwrap(),
    )
    .unwrap();
    let primal: Vec<_> = (0..WIDTH).map(|i| -(i as f64)).collect();
    let tangent: Vec<_> = (0..WIDTH).map(|i| (2 * i + 1) as f64).collect();
    let mut output = vec![f64::NAN; 2 * WIDTH];
    crate::eval_scalar_program_block_with_context(
        &block,
        &[],
        &primal,
        0.0,
        crate::RowEvalContext {
            seed: Some(&tangent),
            pure_calls: Some(&table),
            ..Default::default()
        },
        &mut output,
    )
    .unwrap();
    for ((dual, primal), tangent) in output.as_chunks::<2>().0.iter().zip(primal).zip(tangent) {
        assert_eq!(dual[0].to_bits(), primal.to_bits());
        assert_eq!(dual[1].to_bits(), tangent.to_bits());
    }
}

#[test]
fn a_captured_assertion_owner_gets_a_directional_relation_for_a_real_input() {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("real_call_tangent.mo"),
        0,
        1,
    );
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic));
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![real.clone()],
            vec![
                solve::SolvePureCallOutput::result(real),
                solve::SolvePureCallOutput::assertion_predicate(),
                solve::SolvePureCallOutput::assertion_message_value(
                    solve::SolveValueType::scalar(solve::SolveScalarType::integer(arithmetic)),
                    1,
                ),
            ],
            span,
            |builder, inputs, outputs| {
                let condition = builder.constant(solve::SolveValue::boolean(true), span)?;
                let assertion = builder.assertion_output(1, span)?;
                let message =
                    builder.check_assertion(assertion, condition, &[], span, |b, _, out| {
                        let value =
                            b.constant(solve::SolveValue::integer(arithmetic, 17).unwrap(), span)?;
                        b.store(out[0], value, span)
                    })?;
                let value = builder.load(inputs[0], span)?;
                builder.store(outputs[0], value, span)?;
                builder.store(outputs[1], condition, span)?;
                builder.store(outputs[2], message[0], span)
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut builder = AdBuilder::new_with_span(SeedMode::SolverYAndP { p_seed_offset: 0 }, span);
    builder
        .lower_op(LinearOp::LoadP { dst: 0, index: 0 })
        .unwrap();
    let site = table.owners()[0].call_site();
    assert!(site.directional().is_some());
    builder
        .lower_op(LinearOp::PureCall {
            dst_start: 1,
            input_starts: Box::new([0]),
            site,
        })
        .unwrap();
}

#[test]
fn seeded_discrete_arguments_preserve_primals_through_the_directional_owner() {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("discrete_call_tangent.mo"),
        0,
        1,
    );
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic));
    let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![
                solve::SolveValueType::scalar(solve::SolveScalarType::Boolean),
                solve::SolveValueType::scalar(solve::SolveScalarType::integer(arithmetic)),
            ],
            vec![
                solve::SolvePureCallOutput::result(real),
                solve::SolvePureCallOutput::assertion_predicate(),
                solve::SolvePureCallOutput::assertion_message_value(
                    solve::SolveValueType::scalar(solve::SolveScalarType::integer(arithmetic)),
                    1,
                ),
            ],
            span,
            |builder, inputs, outputs| {
                let valid = builder.constant(solve::SolveValue::boolean(true), span)?;
                let assertion = builder.assertion_output(1, span)?;
                let message =
                    builder.check_assertion(assertion, valid, &[], span, |b, _, out| {
                        let value =
                            b.constant(solve::SolveValue::integer(arithmetic, 17).unwrap(), span)?;
                        b.store(out[0], value, span)
                    })?;
                let condition = builder.load(inputs[0], span)?;
                let integer = builder.load(inputs[1], span)?;
                let converted = builder.convert(
                    solve::SolveConversionOperator::IntegerToReal,
                    integer,
                    span,
                )?;
                let zero = builder.constant(solve::SolveValue::real(arithmetic, 0.0), span)?;
                let result = builder.select(condition, converted, zero, span)?;
                builder.store(outputs[0], result, span)?;
                builder.store(outputs[1], valid, span)?;
                builder.store(outputs[2], message[0], span)
            },
        )?;
        Ok(())
    })
    .unwrap();
    let site = table.owners()[0].call_site();
    assert!(site.directional().is_some());
    let mut builder = AdBuilder::new_with_span(SeedMode::SolverYAndP { p_seed_offset: 0 }, span);
    builder.store_output_mode = StoreOutputMode::Dual;
    for operation in [
        LinearOp::LoadP { dst: 0, index: 0 },
        LinearOp::LoadP { dst: 1, index: 1 },
        LinearOp::PureCall {
            dst_start: 2,
            input_starts: Box::new([0, 1]),
            site,
        },
        LinearOp::StoreOutputRange {
            start: 2,
            count: 2,
            stride: 1,
        },
    ] {
        builder.lower_op(operation).unwrap();
    }
    let block = ScalarProgramBlock::with_source_span(
        vec![builder.ops],
        span.require_provenance("discrete input tangent control")
            .unwrap(),
    )
    .unwrap();
    for (condition, expected) in [(0.0, 0.0), (1.0, 17.0)] {
        let mut output = [91.0, 92.0, 93.0, 94.0];
        crate::eval_scalar_program_block_with_context(
            &block,
            &[],
            &[condition, 17.0],
            0.0,
            crate::RowEvalContext {
                seed: Some(&[3.0, 5.0]),
                pure_calls: Some(&table),
                ..Default::default()
            },
            &mut output,
        )
        .unwrap();
        assert_eq!(output, [expected, 0.0, 1.0, 0.0]);
    }
}
