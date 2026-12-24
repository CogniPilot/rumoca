use super::*;
use crate::SolveIntegerDomain;

#[test]
fn integer_quotients_require_integer_operands_and_replay_checked_wire() {
    let arithmetic =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
    for operator in [
        SolveBinaryOperator::IntegerQuotient,
        SolveBinaryOperator::IntegerModulo,
        SolveBinaryOperator::IntegerRemainder,
    ] {
        let program = TypedProgram::construct(arithmetic, |b| {
            let lhs = b.constant(
                SolveValue::integer(arithmetic, 9_007_199_254_740_993).unwrap(),
                span(0),
            )?;
            let rhs = b.constant(SolveValue::integer(arithmetic, 7).unwrap(), span(1))?;
            let result = b.binary(operator, lhs, rhs, span(2))?;
            assert_eq!(
                b.register_type(result, span(3))?.element_type(),
                SolveScalarType::integer(arithmetic)
            );
            for value in [SolveValue::real(arithmetic, 7.0), SolveValue::boolean(true)] {
                let value = b.constant(value, span(4))?;
                let count = b.operations.len();
                assert_eq!(
                    b.binary(operator, value, value, span(5)),
                    Err(SolveProgramConstructionError::TypeMismatch {
                        provenance: span(5)
                    })
                );
                assert_eq!(b.operations.len(), count);
            }
            Ok(())
        })
        .unwrap();
        let json = serde_json::to_string(&program).unwrap();
        let decoded: TypedProgram = serde_json::from_str(&json).unwrap();
        assert_eq!(decoded, program);
        assert_eq!(serde_json::to_string(&decoded).unwrap(), json);
    }
}

#[test]
fn forged_real_integer_quotient_cannot_enter_through_wire() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |b| {
        // Use an unknown Real so issue-time constant folding cannot remove
        // the valid Divide operation this negative wire control mutates.
        let input = b.declare_slot(
            SolveValueType::scalar(SolveScalarType::real(arithmetic)),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let real = b.load(input, span(0))?;
        b.binary(SolveBinaryOperator::Divide, real, real, span(1))?;
        Ok(())
    })
    .unwrap();
    let wire = serde_json::to_string(&program).unwrap();
    for operator in ["integer_divide", "integer_modulo", "integer_remainder"] {
        let forged = wire.replace(
            "\"operator\":\"divide\"",
            &format!("\"operator\":\"{operator}\""),
        );
        assert_ne!(forged, wire);
        assert!(serde_json::from_str::<TypedProgram>(&forged).is_err());
    }
}

#[test]
fn integer_arithmetic_width_covers_operands_and_successful_results() {
    use crate::{SolveIntegerDeployment as Target, SolveIntegerWidth as Width};
    use SolveBinaryOperator::{Add, IntegerQuotient, Subtract};

    let arithmetic = SolveArithmeticProfile::BINARY64;
    for (operator, alternatives, rhs, expected) in [
        (Add, [i64::from(i32::MIN), 4], 1, Some(Width::I32)),
        (Add, [i64::from(i32::MAX), 4], 1, Some(Width::I64)),
        (Add, [i64::MAX, 4], 1, None),
        (
            Subtract,
            [1 << 42, (1 << 42) + 1],
            1 << 42,
            Some(Width::I64),
        ),
        (
            IntegerQuotient,
            [i64::from(i32::MIN), 4],
            2,
            Some(Width::I32),
        ),
        (IntegerQuotient, [1, 4], 0, None),
    ] {
        let program = TypedProgram::construct(arithmetic, |b| {
            let input = b.declare_slot(
                SolveValueType::scalar(SolveScalarType::Boolean),
                SolveStorageClass::Input,
                SolveSlotAccess::ReadOnly,
                span(0),
            )?;
            let flag = b.load(input, span(1))?;
            let [first, second] = alternatives.map(|i| SolveValue::integer(arithmetic, i).unwrap());
            let first = b.constant(first, span(2))?;
            let second = b.constant(second, span(3))?;
            let lhs = b.select(flag, first, second, span(4))?;
            let rhs = b.constant(SolveValue::integer(arithmetic, rhs).unwrap(), span(5))?;
            b.binary(operator, lhs, rhs, span(6))?;
            Ok(())
        })
        .unwrap();
        let index = program.operations().len() - 1;
        let facts = program.integer_intervals();
        assert_eq!(facts.integer_binary_width(index, Target::Compact), expected);
        assert_eq!(
            facts.integer_binary_width(index, Target::Wide),
            expected.map(|_| Width::I64),
        );
    }
}

#[test]
fn floor_shift_requires_the_same_dividend_and_positive_power_of_two() {
    use crate::SolveIntegerDeployment as Target;
    use SolveBinaryOperator::{IntegerModulo, IntegerQuotient, IntegerRemainder, Subtract};

    let arithmetic = SolveArithmeticProfile::BINARY64;
    for (modulo, radix, modulo_radix, reuse_dividend, expected) in [
        (IntegerModulo, 1 << 32, 1 << 32, true, Some(32)),
        (IntegerModulo, 1 << 62, 1 << 62, true, Some(62)),
        (IntegerModulo, 1 << 32, 1 << 32, false, None),
        (IntegerModulo, 1 << 32, 1 << 31, true, None),
        (IntegerModulo, 3, 3, true, None),
        (IntegerModulo, -2, -2, true, None),
        (IntegerRemainder, 1 << 32, 1 << 32, true, None),
    ] {
        let program = TypedProgram::construct(arithmetic, |b| {
            let ty = SolveValueType::scalar(SolveScalarType::integer(arithmetic));
            let slot = b.declare_slot(
                ty,
                SolveStorageClass::Input,
                SolveSlotAccess::ReadOnly,
                span(0),
            )?;
            let input = b.load(slot, span(0))?;
            let other = if reuse_dividend {
                input
            } else {
                b.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(1))?
            };
            let divisor = b.constant(SolveValue::integer(arithmetic, radix).unwrap(), span(2))?;
            let remainder_divisor = b.constant(
                SolveValue::integer(arithmetic, modulo_radix).unwrap(),
                span(3),
            )?;
            let residue = b.binary(modulo, other, remainder_divisor, span(4))?;
            let multiple = b.binary(Subtract, input, residue, span(5))?;
            b.binary(IntegerQuotient, multiple, divisor, span(6))?;
            Ok(())
        })
        .unwrap();
        let last = program.operations().len() - 1;
        let shifts = program.integer_floor_shifts(Target::Word);
        assert_eq!(shifts.len(), usize::from(expected.is_some()));
        let view = shifts.get(&last).map(|shift| {
            let value = serde_json::to_value(shift).unwrap();
            assert_eq!(value["source"], 0);
            value["bits"].as_u64().unwrap()
        });
        assert_eq!(view, expected);
        assert!(program.integer_floor_shifts(Target::Wide).is_empty());
    }
}

#[test]
fn low_word_mask_requires_the_complete_radix_digit() {
    use crate::SolveIntegerDeployment as Target;
    use SolveBinaryOperator::{Add, IntegerModulo, IntegerRemainder};
    let arithmetic = SolveArithmeticProfile::BINARY64;
    for (operator, literal, reverse, expected) in [
        (IntegerModulo, 1, false, true),
        (IntegerModulo, 2, false, false),
        (IntegerModulo, 1, true, false),
        (IntegerRemainder, 1, false, false),
    ] {
        let program = TypedProgram::construct(arithmetic, |b| {
            let ty = SolveValueType::scalar(SolveScalarType::integer(arithmetic));
            let word = b.declare_slot(
                ty.clone(),
                SolveStorageClass::Input,
                SolveSlotAccess::ReadOnly,
                span(0),
            )?;
            let mask = b.declare_slot(
                ty.clone(),
                SolveStorageClass::Input,
                SolveSlotAccess::ReadOnly,
                span(1),
            )?;
            let out = b.declare_slot(
                ty,
                SolveStorageClass::Output,
                SolveSlotAccess::ReadWrite,
                span(2),
            )?;
            let word = b.load(word, span(0))?;
            let mask = b.load(mask, span(1))?;
            let one = b.constant(SolveValue::integer(arithmetic, literal).unwrap(), span(3))?;
            let radix = b.binary(Add, if reverse { word } else { mask }, one, span(4))?;
            let value = b.binary(operator, if reverse { mask } else { word }, radix, span(5))?;
            b.store(out, value, span(6))
        })
        .unwrap();
        assert_eq!(program.proves_low_word_mask(Target::Word), expected);
        assert!(!program.proves_low_word_mask(Target::Wide));
    }
}
