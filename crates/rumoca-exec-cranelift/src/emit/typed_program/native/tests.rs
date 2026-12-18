use super::*;
use rumoca_eval_solve::{TypedValue, eval_pure_call};

/// One owner wrapping the xorshift128+ row with the Modelica output order
/// `(result, stateOut)`, which differs from the catalog's interface order.
fn table() -> solve::SolvePureCallTable {
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let state = solve::SolveValueType::tensor(solve::SolveScalarType::integer(arithmetic), vec![4])
        .unwrap();
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic));
    let at = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("native_body.mo"),
        1,
        2,
    );
    solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(902).unwrap()),
            vec![state.clone()],
            vec![
                solve::SolvePureCallOutput::result(real),
                solve::SolvePureCallOutput::result(state),
            ],
            at,
            |builder, inputs, outputs| {
                let state_in = builder.load(inputs[0], at)?;
                let values = builder.native(NativeBody::Xorshift128Plus, &[state_in], at)?;
                builder.store(outputs[0], values[1], at)?;
                builder.store(outputs[1], values[0], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// The compiled host call and the typed evaluator compute the catalog row's
/// value bit for bit, including a state element outside the C `int` range.
#[test]
fn native_body_matches_the_definitional_evaluator() {
    let table = table();
    let compiled = CompiledPureCallTable::compile(&table).unwrap();
    let site = table.owners()[0].call_site();
    let state = [17_i64, -3, 1 << 40, i64::from(i32::MIN)];
    let mut outputs = [0_u64; 5];
    compiled
        .call_cells(
            rumoca_eval_solve::PureCallInvocation::Primal(&site),
            &state.map(|value| value as u64),
            &mut outputs,
        )
        .unwrap();
    let operands = state.map(NativeScalar::Integer);
    let expected = NativeBody::Xorshift128Plus.evaluate(&[&operands]).unwrap();
    let [NativeScalar::Real(result)] = expected[1].as_slice() else {
        panic!("one Real result");
    };
    assert_eq!(outputs[0], result.to_bits());
    let state_out = expected[0]
        .iter()
        .map(|value| match value {
            NativeScalar::Integer(value) => *value,
            NativeScalar::Real(_) => panic!("Integer state"),
        })
        .collect::<Vec<_>>();
    let cells = state_out
        .iter()
        .map(|value| *value as u64)
        .collect::<Vec<_>>();
    assert_eq!(&outputs[1..], cells.as_slice());

    let owner = &table.owners()[0];
    let argument = TypedValue::construct(
        owner.inputs()[0].clone(),
        state.map(solve::SolveValueKind::Integer).to_vec(),
    )
    .unwrap();
    let evaluated = eval_pure_call(&table, owner.id(), &[argument]).unwrap();
    assert_eq!(
        evaluated[0].elements(),
        &[solve::SolveValueKind::Real64(result.to_bits())]
    );
    let integers = state_out
        .into_iter()
        .map(solve::SolveValueKind::Integer)
        .collect::<Vec<_>>();
    assert_eq!(evaluated[1].elements(), integers.as_slice());
}

#[test]
fn host_entry_refuses_an_unknown_body_code() {
    let input = [0_u64; 4];
    let mut output = [0_u64; 5];
    // SAFETY: both tapes are large enough for every catalog row used here.
    let status = unsafe { rumoca_host_native(-1, input.as_ptr(), output.as_mut_ptr()) };
    assert_eq!(status, status::NATIVE_BODY_FAILURE);
    assert_eq!(native_body_code(NativeBody::Xorshift1024Star), 2);
}

/// An owner drawing from the threaded `ModelicaRandom` cell.
fn draw_table() -> solve::SolvePureCallTable {
    let arithmetic = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    );
    let integer = solve::SolveScalarType::integer(arithmetic);
    let cell = solve::SolveValueType::tensor(integer, vec![34]).unwrap();
    let id = solve::SolveValueType::scalar(integer);
    let real = solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic));
    let at = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("native_draw.mo"),
        1,
        2,
    );
    solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(903).unwrap()),
            vec![id, cell.clone()],
            vec![
                solve::SolvePureCallOutput::result(real),
                solve::SolvePureCallOutput::result(cell),
            ],
            at,
            |builder, inputs, outputs| {
                let id = builder.load(inputs[0], at)?;
                let cell = builder.load(inputs[1], at)?;
                let native_at = rumoca_core::Span::from_offsets(at.source, 3, 5);
                let values = builder.native(
                    NativeBody::Xorshift1024StarImpureDraw,
                    &[id, cell],
                    native_at,
                )?;
                builder.store(outputs[0], values[0], at)?;
                builder.store(outputs[1], values[1], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// The foreign body's error is a typed failure in both the compiled host call
/// and the typed evaluator, never a value.
#[test]
fn a_foreign_error_fails_the_call_in_every_evaluator() {
    let table = draw_table();
    let compiled = CompiledPureCallTable::compile(&table).unwrap();
    let site = table.owners()[0].call_site();
    let expected_span = table.owners()[0]
        .body()
        .operations()
        .iter()
        .find(|operation| {
            matches!(
                operation.operation(),
                solve::SolveOperation::Native {
                    body: NativeBody::Xorshift1024StarImpureDraw,
                    ..
                }
            )
        })
        .expect("fixture retains the original foreign operation")
        .provenance();
    let mut inputs = vec![7_u64];
    inputs.extend([0_u64; 34]);
    let mut outputs = [0_u64; 35];
    let error = compiled
        .call_cells(
            rumoca_eval_solve::PureCallInvocation::Primal(&site),
            &inputs,
            &mut outputs,
        )
        .unwrap_err();
    assert!(
        matches!(&error, CompileError::SourceOperation {
        kind: crate::NativeSourceFault::ForeignBody,
        message,
        span: Some(span),
    } if message == "Function impureRandom not initialized with function initializeImpureRandom"
        && *span == expected_span),
        "{error}"
    );

    let owner = &table.owners()[0];
    let arguments = [
        TypedValue::construct(
            owner.inputs()[0].clone(),
            vec![solve::SolveValueKind::Integer(7)],
        )
        .unwrap(),
        TypedValue::construct(
            owner.inputs()[1].clone(),
            vec![solve::SolveValueKind::Integer(0); 34],
        )
        .unwrap(),
    ];
    let error = eval_pure_call(&table, owner.id(), &arguments).unwrap_err();
    assert!(error.to_string().contains("not initialized"), "{error}");
    assert_eq!(error.source_span(), Some(expected_span));
}

#[test]
fn fused_multiply_add_keeps_one_rounding_for_each_real_format() {
    use solve::{SolveRealFormat as Format, SolveValueKind as Kind};
    let delta32 = f32::EPSILON;
    let delta64 = f64::EPSILON;
    for (format, inputs, expected) in [
        (
            Format::Binary32,
            [1.0 + delta32, 1.0 - delta32, -1.0].map(|v| Kind::Real32(v.to_bits())),
            Kind::Real32((-(delta32 * delta32)).to_bits()),
        ),
        (
            Format::Binary64,
            [1.0 + delta64, 1.0 - delta64, -1.0].map(|v| Kind::Real64(v.to_bits())),
            Kind::Real64((-(delta64 * delta64)).to_bits()),
        ),
    ] {
        let arithmetic =
            solve::SolveArithmeticProfile::construct(format, solve::SolveIntegerDomain::FULL);
        let value_type = solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic));
        let at = rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("fused.mo"),
            1,
            2,
        );
        let table = solve::SolvePureCallTable::construct(arithmetic, |table| {
            table.add_owner(
                solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(909).unwrap()),
                vec![value_type.clone(); 3],
                vec![solve::SolvePureCallOutput::result(value_type.clone())],
                at,
                |builder, inputs, outputs| {
                    let operands = inputs
                        .iter()
                        .map(|i| builder.load(*i, at))
                        .collect::<Result<Vec<_>, _>>()?;
                    let values = builder.native(NativeBody::FusedMultiplyAdd, &operands, at)?;
                    builder.store(outputs[0], values[0], at)
                },
            )?;
            Ok(())
        })
        .unwrap();
        let bits = |value| match value {
            Kind::Real32(bits) => u64::from(bits),
            Kind::Real64(bits) => bits,
            _ => unreachable!(),
        };
        let args =
            inputs.map(|value| TypedValue::construct(value_type.clone(), vec![value]).unwrap());
        let owner = &table.owners()[0];
        let evaluated = eval_pure_call(&table, owner.id(), &args).unwrap();
        assert_eq!(evaluated[0].elements(), &[expected]);

        let compiled = CompiledPureCallTable::compile(&table).unwrap();
        let site = owner.call_site();
        let mut outputs = [0];
        compiled
            .call_cells(
                rumoca_eval_solve::PureCallInvocation::Primal(&site),
                &inputs.map(bits),
                &mut outputs,
            )
            .unwrap();
        assert_eq!(outputs[0], bits(expected));

        let (zero, one) = match format {
            Format::Binary32 => (Kind::Real32(0), Kind::Real32(1.0_f32.to_bits())),
            Format::Binary64 => (Kind::Real64(0), Kind::Real64(1.0_f64.to_bits())),
        };
        let seeded = [inputs[0], one, inputs[1], zero, inputs[2], zero];
        let mut directional = [0; 2];
        compiled
            .call_cells(
                rumoca_eval_solve::PureCallInvocation::Directional(site.directional().unwrap()),
                &seeded.map(bits),
                &mut directional,
            )
            .unwrap();
        assert_eq!(directional, [bits(expected), bits(inputs[1])]);
    }
}
