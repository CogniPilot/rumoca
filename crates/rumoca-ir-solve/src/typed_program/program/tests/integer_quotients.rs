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
