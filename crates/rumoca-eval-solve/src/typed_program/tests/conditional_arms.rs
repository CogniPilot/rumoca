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
                    vec![writing, reading],
                    vec![real.clone()],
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

/// A one-capture arm whose guard runs `guard` after deciding false.
fn arm_with(
    guard: impl for<'r> Fn(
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
                    vec![real.clone()],
                    span(112),
                    |region, inputs, outputs| {
                        let taken = region.constant(SolveValue::boolean(false), span(113))?;
                        outputs.decide(region, taken, span(113))?;
                        guard(region, inputs, outputs)
                    },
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

#[test]
fn construction_refuses_a_repeated_absent_or_mistyped_rebind() {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let twice = arm_with(|region, inputs, outputs| {
        let x = region.load(inputs[0], span(116))?;
        outputs.rebind(region, 0, x, span(116))?;
        outputs.rebind(region, 0, x, span(116))
    });
    assert!(twice.is_err());
    let absent = arm_with(|region, inputs, outputs| {
        let x = region.load(inputs[0], span(117))?;
        outputs.rebind(region, 1, x, span(117))
    });
    assert!(absent.is_err());
    let mistyped = arm_with(|region, _inputs, outputs| {
        let flag = region.constant(SolveValue::boolean(true), span(118))?;
        outputs.rebind(region, 0, flag, span(118))
    });
    assert!(mistyped.is_err());
    let well_formed = arm_with(|region, _inputs, outputs| {
        let one = region.constant(SolveValue::real(arithmetic, 1.0), span(119))?;
        outputs.rebind(region, 0, one, span(119))
    });
    assert!(well_formed.is_ok());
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
                    let arms = (1..tests)
                        .map(|k| {
                            builder.conditional_arm(
                                &captures,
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
                    builder.conditional_chain(
                        conditions[0],
                        &captures,
                        arms,
                        vec![real.clone()],
                        span(105),
                        |region, inputs, outputs| {
                            store_region(region, arithmetic, inputs, outputs, Some(0))
                        },
                        |region, inputs, outputs| {
                            store_region(region, arithmetic, inputs, outputs, None)
                        },
                    )?[0]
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
