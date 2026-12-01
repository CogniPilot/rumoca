use super::*;

struct Fixture {
    table: solve::SolvePureCallTable,
    child: solve::SolvePureCallOwnerId,
    forward: solve::SolvePureCallOwnerId,
    fixed: solve::SolvePureCallSite,
    mixed: solve::SolvePureCallSite,
    fixed_true: solve::SolvePureCallSite,
}

fn fixture() -> Fixture {
    let p = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::construct(-10, 10).unwrap(),
    );
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let real_ty = solve::SolveValueType::scalar(solve::SolveScalarType::real(p));
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(p));
    let result = solve::SolvePureCallOutput::result(integer.clone());
    let inputs = vec![real_ty, boolean];
    let mut table = solve::SolvePureCallTable::builder(p);
    let child = table
        .add_owner(
            identity(180),
            inputs.clone(),
            vec![result.clone()],
            span(180),
            |b, input, output| {
                let value = b.load(input[0], span(181))?;
                let guard = b.load(input[1], span(182))?;
                let selected = b.conditional(
                    guard,
                    &[value],
                    vec![integer],
                    span(183),
                    |r, input, output| {
                        let value = r.load(input[0], span(184))?;
                        let converted = r.convert(
                            solve::SolveConversionOperator::RealToIntegerTowardZero,
                            value,
                            span(185),
                        )?;
                        r.store(output[0], converted, span(186))
                    },
                    |r, _, output| {
                        let seven =
                            r.constant(solve::SolveValue::integer(p, 7).unwrap(), span(187))?;
                        r.store(output[0], seven, span(188))
                    },
                )?;
                b.store(output[0], selected[0], span(189))
            },
        )
        .unwrap();
    let forward = table
        .add_owner(
            identity(190),
            inputs.clone(),
            vec![result.clone()],
            span(190),
            |b, input, output| {
                let value = b.load(input[0], span(191))?;
                let flag = b.load(input[1], span(192))?;
                let converted = b.call(child, &[value, flag], span(193))?;
                b.store(output[0], converted[0], span(194))
            },
        )
        .unwrap();
    let mut root = |identity_id, flag_value, call_dynamic| {
        table
            .add_owner(
                identity(identity_id),
                inputs.clone(),
                vec![result.clone()],
                span(195),
                |b, input, output| {
                    let value = b.load(input[0], span(196))?;
                    let fixed = b.constant(solve::SolveValue::boolean(flag_value), span(197))?;
                    let result = b.call(forward, &[value, fixed], span(198))?;
                    if call_dynamic {
                        // A second, discarded result can still fault on conversion.
                        let flag = b.load(input[1], span(199))?;
                        b.call(child, &[value, flag], span(200))?;
                    }
                    b.store(output[0], result[0], span(201))
                },
            )
            .unwrap()
    };
    let fixed = root(195, false, false);
    let mixed = root(196, false, true);
    let fixed_true = root(197, true, false);
    let fixed_true = table.call_site(fixed_true).unwrap();
    let fixed = table.call_site(fixed).unwrap();
    let mixed = table.call_site(mixed).unwrap();
    Fixture {
        table: table.finish(),
        child,
        forward,
        fixed,
        mixed,
        fixed_true,
    }
}

#[test]
fn closed_link_folds_forwarded_boolean_and_preserves_dynamic_calls() {
    let Fixture {
        table,
        child,
        forward,
        fixed,
        mixed,
        ..
    } = fixture();
    let shared_roots = table
        .linked_boolean_bodies(&[fixed.owner(), child], false)
        .unwrap();
    assert!(shared_roots.contains_key(&forward.index()));
    assert!(!shared_roots.contains_key(&child.index()));
    let fixed_module = compile_pure_call_wasm(&table, &fixed).unwrap();
    let mixed_module = compile_pure_call_wasm(&table, &mixed).unwrap();
    let can_fault = |compiled: &CompiledTypedCallWasm| {
        compiled
            .faults()
            .iter()
            .find(|fault| fault.provenance == span(185))
            .map(|fault| fault.status)
    };
    assert_eq!(can_fault(&fixed_module), None);
    let mixed_fault = can_fault(&mixed_module).unwrap();
    let mut fixed_runner = Runner::new(&fixed_module);
    let mut mixed_runner = Runner::new(&mixed_module);
    for flag in [false, true, false] {
        let flag = solve::SolveValueKind::Boolean(flag);
        let input = cells([real(f64::INFINITY), flag]);
        assert_eq!(
            fixed_runner.run(&input),
            (
                0,
                oracle(&table, &fixed, &[vec![real(f64::INFINITY)], vec![flag]]).unwrap()
            )
        );
        let mixed_actual = mixed_runner.run(&input);
        match oracle(&table, &mixed, &[vec![real(f64::INFINITY)], vec![flag]]) {
            Ok(expected) => assert_eq!(mixed_actual, (0, expected)),
            Err(_) => assert_eq!(mixed_actual, (mixed_fault as i32, vec![0xa5; 8])),
        }
    }
}

#[test]
fn cranelift_inlines_a_solve_bound_body_at_a_proved_call() {
    let Fixture {
        table,
        fixed,
        mixed,
        fixed_true,
        ..
    } = fixture();
    let (native, report) = rumoca_exec_cranelift::record_expansion_report(|| {
        rumoca_exec_cranelift::compile_pure_call_table(&table)
    });
    let native = native.unwrap();
    assert!(report.entries.iter().any(|entry| {
        entry.span == Some(span(182))
            && entry.kind == "Constant"
            && entry.phase == "definition"
            && entry.succeeded
    }));
    drop(table);
    for flag in [false, true, false] {
        let call = |site, input| {
            let mut output = [0.0_f64];
            native.call_scalar_payload(
                rumoca_eval_solve::PureCallInvocation::Primal(site),
                &[input, f64::from(u8::from(flag))],
                &mut output,
                &mut Vec::new(),
                &mut Vec::new(),
            )?;
            Ok::<_, rumoca_exec_cranelift::CompileError>(output[0])
        };
        assert_eq!(call(&fixed, f64::INFINITY).unwrap(), 7.0);
        if flag {
            assert!(call(&mixed, f64::INFINITY).is_err());
        } else {
            assert_eq!(call(&mixed, f64::INFINITY).unwrap(), 7.0);
        }
        for invalid in [
            f64::INFINITY,
            f64::NEG_INFINITY,
            f64::NAN,
            9_223_372_036_854_775_808.0,
            -11.0,
            11.0,
        ] {
            assert!(matches!(
                call(&fixed_true, invalid),
                Err(rumoca_exec_cranelift::CompileError::SourceOperation {
                    kind: rumoca_exec_cranelift::NativeSourceFault::IntegerConversion,
                    span: Some(source),
                    ..
                }) if source == span(185)
            ));
        }
        assert_eq!(call(&fixed_true, -2.75).unwrap(), -2.0);
        assert_eq!(call(&fixed_true, 10.75).unwrap(), 10.0);
    }
}
