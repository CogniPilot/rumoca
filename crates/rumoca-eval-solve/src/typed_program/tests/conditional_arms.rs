//! A conditional's `elseif` arms: each guard runs only when every earlier
//! test failed, and each capture it rebinds keeps that value for every
//! region after it, whatever the guard decided. Every region of a
//! conditional, arms included, carries the conditional's provenance.

use rumoca_ir_solve::{SolveIntegerDomain, SolveOperation};

use super::*;

/// `if c then x elseif <guard 0> then .. elseif true then x else -1`, where
/// guard 0 converts `x` to an Integer (which faults outside the profile's
/// domain), returns false and rebinds `x` to `that Integer + 100`; guard 1
/// only decides, so the body it selects reads the rebound `x`.
fn chain_table() -> (SolvePureCallTable, SolveValueType, SolveValueType) {
    let arithmetic = SolveArithmeticProfile::construct(
        SolveRealFormat::Binary64,
        SolveIntegerDomain::construct(-10, 10).unwrap(),
    );
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(9),
            vec![boolean.clone(), real.clone()],
            vec![SolvePureCallOutput::result(real.clone())],
            span(60),
            |builder, inputs, outputs| {
                let condition = builder.load(inputs[0], span(61))?;
                let x = builder.load(inputs[1], span(62))?;
                let writing = builder.conditional_arm(
                    &[x],
                    &[0],
                    vec![real.clone()],
                    span(81),
                    |region, inputs, outputs| {
                        let x = region.load(inputs[0], span(64))?;
                        let whole = region.convert(
                            SolveConversionOperator::RealToIntegerTowardZero,
                            x,
                            span(65),
                        )?;
                        let back = region.convert(
                            SolveConversionOperator::IntegerToReal,
                            whole,
                            span(66),
                        )?;
                        let hundred =
                            region.constant(SolveValue::real(arithmetic, 100.0), span(67))?;
                        let written =
                            region.binary(SolveBinaryOperator::Add, back, hundred, span(68))?;
                        let taken = region.constant(SolveValue::boolean(false), span(69))?;
                        outputs.decide(region, taken, span(70))?;
                        outputs.rebind(region, 0, written, span(71))
                    },
                    |region, _inputs, outputs| {
                        let never = region.constant(SolveValue::real(arithmetic, 0.0), span(72))?;
                        region.store(outputs[0], never, span(73))
                    },
                )?;
                let reading = builder.conditional_arm(
                    &[x],
                    &[],
                    vec![real.clone()],
                    span(81),
                    |region, _inputs, outputs| {
                        let taken = region.constant(SolveValue::boolean(true), span(76))?;
                        outputs.decide(region, taken, span(77))
                    },
                    |region, inputs, outputs| {
                        let x = region.load(inputs[0], span(79))?;
                        region.store(outputs[0], x, span(80))
                    },
                )?;
                let selected = builder.conditional_chain(
                    condition,
                    &[x],
                    (vec![writing, reading], vec![real.clone()]),
                    span(81),
                    |region, inputs, outputs| {
                        let x = region.load(inputs[0], span(82))?;
                        region.store(outputs[0], x, span(83))
                    },
                    |region, _inputs, outputs| {
                        let fallback =
                            region.constant(SolveValue::real(arithmetic, -1.0), span(84))?;
                        region.store(outputs[0], fallback, span(85))
                    },
                )?;
                builder.store(outputs[0], selected[0], span(86))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let json = serde_json::to_string(&table).unwrap();
    let replayed: SolvePureCallTable = serde_json::from_str(&json).unwrap();
    assert_eq!(replayed, table);
    (replayed, boolean, real)
}

fn call(condition: bool, x: f64) -> Result<Vec<SolveValueKind>, TypedProgramEvalError> {
    let (table, boolean, real) = chain_table();
    let owner = table.owners()[0].id();
    let condition =
        TypedValue::construct(boolean, vec![SolveValueKind::Boolean(condition)]).unwrap();
    let x = TypedValue::construct(real, vec![real_kind(SolveRealFormat::Binary64, x)]).unwrap();
    eval_pure_call(&table, owner, &[condition, x]).map(|values| values[0].elements().to_vec())
}

#[test]
fn one_operation_carries_every_arm_and_marks_only_the_writing_guard() {
    let (table, _, _) = chain_table();
    let body = table.owners()[0].body();
    let arms = body
        .operations()
        .iter()
        .find_map(|op| match op.operation() {
            SolveOperation::Conditional { else_ifs, .. } => Some(else_ifs),
            _ => None,
        })
        .expect("the chain is one conditional");
    assert_eq!(arms.len(), 2);
    assert_eq!(arms[0].rebinds(), [0]);
    assert_eq!(arms[0].guard().outputs().len(), 2);
    assert!(arms[1].guard_is_transparent());
    assert_eq!(arms[1].guard().outputs().len(), 1);
}

/// The table's JSON with the first arm's rebinds replaced by `rebinds`.
fn with_rebinds(rebinds: &str) -> String {
    let (table, _, _) = chain_table();
    let json = serde_json::to_string(&table).unwrap();
    assert_eq!(json.matches("\"rebinds\":[0]").count(), 1);
    json.replacen("\"rebinds\":[0]", &format!("\"rebinds\":{rebinds}"), 1)
}

#[test]
fn replay_refuses_rebinds_that_do_not_name_the_guard_outputs() {
    // Out of range, repeated, and fewer or more positions than the guard
    // returns values for.
    for rebinds in ["[1]", "[0,0]", "[]", "[0,1]"] {
        assert!(
            serde_json::from_str::<SolvePureCallTable>(&with_rebinds(rebinds)).is_err(),
            "{rebinds} replayed"
        );
    }
}

/// A one-capture arm declaring `rebinds` whose guard runs `guard`.
fn arm_with(
    rebinds: &[usize],
    guard: impl for<'r> FnOnce(
        &mut TypedProgramBuilder<'r>,
        &[ProgramSlot<'r>],
        &mut rumoca_ir_solve::SolveGuardOutputs<'r>,
    ) -> Result<(), SolveProgramConstructionError>,
) -> Result<(), SolveProgramConstructionError> {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(11),
            vec![real.clone()],
            vec![SolvePureCallOutput::result(boolean.clone())],
            span(110),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(111))?;
                builder.conditional_arm(
                    &[x],
                    rebinds,
                    vec![real.clone()],
                    span(112),
                    guard,
                    |region, inputs, outputs| {
                        let x = region.load(inputs[0], span(114))?;
                        region.store(outputs[0], x, span(114))
                    },
                )?;
                let done = builder.constant(SolveValue::boolean(true), span(115))?;
                builder.store(outputs[0], done, span(115))
            },
        )?;
        Ok(())
    })
    .map(|_| ())
}

/// Rebind capture `position` to the first input, unchanged.
fn rebind_input<'r>(
    region: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &mut rumoca_ir_solve::SolveGuardOutputs<'r>,
    position: usize,
) -> Result<(), SolveProgramConstructionError> {
    let x = region.load(inputs[0], span(116))?;
    outputs.rebind(region, position, x, span(116))
}

/// A region returning its first input.
fn pass<'r>(
    region: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
) -> Result<(), SolveProgramConstructionError> {
    let value = region.load(inputs[0], span(121))?;
    region.store(outputs[0], value, span(121))
}

/// A guard that decides false.
fn decide_false<'r>(
    region: &mut TypedProgramBuilder<'r>,
    outputs: &mut rumoca_ir_solve::SolveGuardOutputs<'r>,
) -> Result<(), SolveProgramConstructionError> {
    let taken = region.constant(SolveValue::boolean(false), span(113))?;
    outputs.decide(region, taken, span(113))
}

#[test]
fn construction_holds_a_guard_to_its_declared_rebinds() {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let refused = [
        // A declared position rebound twice.
        arm_with(&[0], |region, inputs, outputs| {
            decide_false(region, outputs)?;
            rebind_input(region, inputs, outputs, 0)?;
            rebind_input(region, inputs, outputs, 0)
        }),
        // A position it did not declare.
        arm_with(&[], |region, inputs, outputs| {
            decide_false(region, outputs)?;
            rebind_input(region, inputs, outputs, 0)
        }),
        // A declared position it never writes.
        arm_with(&[0], |region, _inputs, outputs| {
            decide_false(region, outputs)
        }),
        // No decision, and a decision written twice.
        arm_with(&[0], |region, inputs, outputs| {
            rebind_input(region, inputs, outputs, 0)
        }),
        arm_with(&[], |region, _inputs, outputs| {
            decide_false(region, outputs)?;
            decide_false(region, outputs)
        }),
        // A declaration out of range or not strictly ascending.
        arm_with(&[1], |region, _inputs, outputs| {
            decide_false(region, outputs)
        }),
        arm_with(&[0, 0], |region, _inputs, outputs| {
            decide_false(region, outputs)
        }),
        // A value not of the capture's type.
        arm_with(&[0], |region, _inputs, outputs| {
            decide_false(region, outputs)?;
            let flag = region.constant(SolveValue::boolean(true), span(118))?;
            outputs.rebind(region, 0, flag, span(118))
        }),
    ];
    for (case, result) in refused.iter().enumerate() {
        assert!(result.is_err(), "case {case} was built");
    }
    let well_formed = arm_with(&[0], |region, _inputs, outputs| {
        decide_false(region, outputs)?;
        let one = region.constant(SolveValue::real(arithmetic, 1.0), span(119))?;
        outputs.rebind(region, 0, one, span(119))
    });
    assert!(well_formed.is_ok());
}

/// A guard whose condition is itself an `elseif` chain whose guard is
/// another, `depth` deep, counting every time a guard is built and stopping
/// at the first build past `limit`.
fn nested_guard<'r>(
    region: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &mut rumoca_ir_solve::SolveGuardOutputs<'r>,
    depth: usize,
    built: &std::cell::Cell<usize>,
    limit: usize,
) -> Result<(), SolveProgramConstructionError> {
    built.set(built.get() + 1);
    assert!(built.get() <= limit, "guard built {} times", built.get());
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let c = region.load(inputs[0], span(120))?;
    let taken = if depth == 0 {
        c
    } else {
        let arm = region.conditional_arm(
            &[c],
            &[],
            vec![boolean.clone()],
            span(121),
            |region, inputs, outputs| {
                nested_guard(region, inputs, outputs, depth - 1, built, limit)
            },
            pass,
        )?;
        region.conditional_chain(c, &[c], (vec![arm], vec![boolean]), span(121), pass, pass)?[0]
    };
    outputs.decide(region, taken, span(122))
}

#[test]
fn a_guard_nested_in_guards_is_built_once_per_level() {
    const DEPTH: usize = 24;
    let built = std::cell::Cell::new(0);
    let arithmetic = profile(SolveRealFormat::Binary64);
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(12),
            vec![boolean.clone()],
            vec![SolvePureCallOutput::result(boolean.clone())],
            span(123),
            |builder, inputs, outputs| {
                let c = builder.load(inputs[0], span(124))?;
                let arm = builder.conditional_arm(
                    &[c],
                    &[],
                    vec![boolean.clone()],
                    span(121),
                    |region, inputs, outputs| {
                        nested_guard(region, inputs, outputs, DEPTH, &built, DEPTH + 1)
                    },
                    pass,
                )?;
                let selected = builder.conditional_chain(
                    c,
                    &[c],
                    (vec![arm], vec![boolean.clone()]),
                    span(121),
                    pass,
                    pass,
                )?;
                builder.store(outputs[0], selected[0], span(125))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert_eq!(built.get(), DEPTH + 1);
    for c in [false, true] {
        let value = TypedValue::scalar(&SolveValue::boolean(c));
        let result =
            eval_pure_call(&table, table.owners()[0].id(), std::slice::from_ref(&value)).unwrap();
        assert_eq!(result[0], value);
    }
}

#[test]
fn a_false_guard_hands_what_it_wrote_to_the_next_arm() {
    assert_eq!(
        call(false, 3.5).unwrap(),
        [real_kind(SolveRealFormat::Binary64, 103.0)]
    );
}

#[test]
fn an_untaken_guard_that_would_fault_is_not_evaluated() {
    assert_eq!(
        call(true, 11.0).unwrap(),
        [real_kind(SolveRealFormat::Binary64, 11.0)]
    );
    assert_eq!(
        call(false, 11.0).unwrap_err(),
        TypedProgramEvalError::InvalidIntegerConversion {
            provenance: span(65)
        }
    );
}

/// The value region `k` of a chain selects: `x * (k + 1)` for the true region
/// and arm `k - 1`, `-x` for the final `else`.
fn region_value<'r>(
    region: &mut TypedProgramBuilder<'r>,
    arithmetic: SolveArithmeticProfile,
    x: ProgramRegister<'r>,
    k: Option<usize>,
) -> Result<ProgramRegister<'r>, SolveProgramConstructionError> {
    match k {
        Some(k) => {
            let scale = region.constant(SolveValue::real(arithmetic, (k + 1) as f64), span(90))?;
            region.binary(SolveBinaryOperator::Multiply, x, scale, span(91))
        }
        None => region.unary(SolveUnaryOperator::Negate, x, span(92)),
    }
}

/// The value region `k` stores, reading `x` from the first capture.
fn store_region<'r>(
    region: &mut TypedProgramBuilder<'r>,
    arithmetic: SolveArithmeticProfile,
    inputs: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
    k: Option<usize>,
) -> Result<(), SolveProgramConstructionError> {
    let x = region.load(inputs[0], span(93))?;
    let value = region_value(region, arithmetic, x, k)?;
    region.store(outputs[0], value, span(94))
}

/// `if c0 .. elseif c1 .. else ..` as nested binary conditionals: the false
/// region of test `k` holds the conditional of test `k + 1`. Captures are
/// `[x, c1, .., cn]`.
fn nested<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    arithmetic: SolveArithmeticProfile,
    real: &SolveValueType,
    condition: ProgramRegister<'p>,
    captures: &[ProgramRegister<'p>],
    k: usize,
    tests: usize,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let values = builder.conditional(
        condition,
        captures,
        vec![real.clone()],
        span(95),
        |region, inputs, outputs| store_region(region, arithmetic, inputs, outputs, Some(k)),
        |region, inputs, outputs| {
            if k + 1 == tests {
                return store_region(region, arithmetic, inputs, outputs, None);
            }
            let loaded = inputs
                .iter()
                .map(|input| region.load(*input, span(96)))
                .collect::<Result<Vec<_>, _>>()?;
            let value = nested(
                region,
                arithmetic,
                real,
                loaded[k + 1],
                &loaded,
                k + 1,
                tests,
            )?;
            region.store(outputs[0], value, span(97))
        },
    )?;
    Ok(values[0])
}

/// The same selection expressed directly as one N-arm conditional.
fn arm_chain<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    arithmetic: SolveArithmeticProfile,
    real: &SolveValueType,
    condition: ProgramRegister<'p>,
    captures: &[ProgramRegister<'p>],
    tests: usize,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let arms = (1..tests)
        .map(|k| {
            builder.conditional_arm(
                captures,
                &[],
                vec![real.clone()],
                span(105),
                move |region, inputs, outputs| {
                    let taken = region.load(inputs[k], span(101))?;
                    outputs.decide(region, taken, span(102))
                },
                move |region, inputs, outputs| {
                    store_region(region, arithmetic, inputs, outputs, Some(k))
                },
            )
        })
        .collect::<Result<Vec<_>, _>>()?;
    let value = builder.conditional_chain(
        condition,
        captures,
        (arms, vec![real.clone()]),
        span(105),
        |region, inputs, outputs| store_region(region, arithmetic, inputs, outputs, Some(0)),
        |region, inputs, outputs| store_region(region, arithmetic, inputs, outputs, None),
    )?[0];
    Ok(value)
}

/// One owner over `[c0, .., cn, x]` selecting through `tests` conditions,
/// lowered as one N-arm conditional or as nested binary ones.
fn select_table(tests: usize, as_arms: bool) -> SolvePureCallTable {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let mut inputs = vec![boolean; tests];
    inputs.push(real.clone());
    SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(10),
            inputs,
            vec![SolvePureCallOutput::result(real.clone())],
            span(98),
            |builder, inputs, outputs| {
                let loaded = inputs
                    .iter()
                    .map(|input| builder.load(*input, span(99)))
                    .collect::<Result<Vec<_>, _>>()?;
                let (x, conditions) = loaded.split_last().expect("x is the last input");
                let captures = std::iter::once(*x)
                    .chain(conditions[1..].iter().copied())
                    .collect::<Vec<_>>();
                let value = if as_arms {
                    arm_chain(builder, arithmetic, &real, conditions[0], &captures, tests)?
                } else {
                    nested(
                        builder,
                        arithmetic,
                        &real,
                        conditions[0],
                        &captures,
                        0,
                        tests,
                    )?
                };
                builder.store(outputs[0], value, span(106))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn scalar_pure_call_expansion_selects_each_transparent_elseif_arm() {
    use rumoca_ir_solve::{LinearOp, ScalarProgramBlock};

    let table = select_table(3, true);
    let mut row = (0..4)
        .map(|dst| LinearOp::LoadP {
            dst,
            index: dst as usize,
        })
        .collect::<Vec<_>>();
    row.extend([
        LinearOp::PureCall {
            dst_start: 4,
            input_starts: vec![0, 1, 2, 3].into(),
            site: table.owners()[0].call_site(),
        },
        LinearOp::StoreOutput { src: 4 },
    ]);
    let lowered = crate::lower_scalar_ops(&row, Some(&table), crate::AssertionLowering::TypedCall)
        .expect("transparent guards can be projected to scalar predicates");
    assert!(lowered.iter().any(|op| matches!(
        op,
        LinearOp::FunctionConditional { program, .. } if program.arms.len() == 3
    )));
    assert!(
        !lowered
            .iter()
            .any(|op| matches!(op, LinearOp::PureCall { .. }))
    );
    let block = ScalarProgramBlock::with_output_indices(vec![lowered], vec![span(107)], vec![0])
        .expect("the expanded scalar row is computable");
    for (parameters, expected) in [
        ([1.0, 1.0, 1.0, 2.0], 2.0),
        ([0.0, 1.0, 1.0, 2.0], 4.0),
        ([0.0, 0.0, 1.0, 2.0], 6.0),
        ([0.0, 0.0, 0.0, 2.0], -2.0),
    ] {
        let mut output = [f64::NAN];
        crate::eval_scalar_program_block(&block, &[], &parameters, 0.0, None, &mut output).unwrap();
        assert_eq!(output, [expected]);
    }
}

proptest::proptest! {
    /// An N-arm conditional selects what the nested binary conditionals it
    /// replaces select, for every chain length and every assignment of its
    /// tests, and every guard of an arm that only tests is transparent.
    #[test]
    fn an_arm_chain_selects_as_the_nested_conditionals_do(
        tests in 1usize..6,
        bits in proptest::collection::vec(proptest::bool::ANY, 6),
        x in -1.0e3f64..1.0e3,
    ) {
        let arms = select_table(tests, true);
        let nested = select_table(tests, false);
        if let Some(SolveOperation::Conditional { else_ifs, .. }) = arms.owners()[0]
            .body()
            .operations()
            .iter()
            .map(|op| op.operation())
            .find(|op| matches!(op, SolveOperation::Conditional { .. }))
        {
            proptest::prop_assert_eq!(else_ifs.len(), tests - 1);
            proptest::prop_assert!(else_ifs.iter().all(|arm| arm.guard_is_transparent()));
        } else {
            proptest::prop_assert!(false, "the chain is one conditional");
        }
        let mut inputs = bits[..tests]
            .iter()
            .map(|bit| TypedValue::scalar(&SolveValue::boolean(*bit)))
            .collect::<Vec<_>>();
        inputs.push(TypedValue::scalar(&SolveValue::real(
            profile(SolveRealFormat::Binary64),
            x,
        )));
        let selected = eval_pure_call(&arms, arms.owners()[0].id(), &inputs).unwrap();
        let expected = eval_pure_call(&nested, nested.owners()[0].id(), &inputs).unwrap();
        proptest::prop_assert_eq!(selected[0].elements(), expected[0].elements());
    }
}
