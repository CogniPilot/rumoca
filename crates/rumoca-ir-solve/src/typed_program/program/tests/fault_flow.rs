use super::*;
use crate::{FaultClass, FaultKind, SolveIntegerDomain};

fn integer(arithmetic: SolveArithmeticProfile) -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::integer(arithmetic))
}

fn class_of_last(program: &TypedProgram) -> FaultClass {
    program.fault_class(program.operations().len() - 1)
}

#[test]
fn integer_arithmetic_over_constants_inside_the_domain_cannot_fault() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let two = builder.constant(SolveValue::integer(arithmetic, 2).unwrap(), span(0))?;
        let three = builder.constant(SolveValue::integer(arithmetic, 3).unwrap(), span(1))?;
        builder.binary(SolveBinaryOperator::Multiply, two, three, span(2))?;
        Ok(())
    })
    .unwrap();
    assert_eq!(class_of_last(&program), FaultClass::CannotFault);
    assert!(program.is_prunable(program.operations().len() - 1));
}

#[test]
fn integer_arithmetic_leaving_the_integer_domain_may_fault_even_when_it_fits_i64() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let large = builder.constant(
            SolveValue::integer(arithmetic, 2_000_000_000).unwrap(),
            span(0),
        )?;
        builder.binary(SolveBinaryOperator::Add, large, large, span(1))?;
        Ok(())
    })
    .unwrap();
    assert_eq!(
        class_of_last(&program),
        FaultClass::MayFault(FaultKind::IntegerArithmetic)
    );
    assert!(!program.is_prunable(program.operations().len() - 1));
}

#[test]
fn integer_arithmetic_over_an_unbounded_input_may_fault() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let input = builder.declare_slot(
            integer(arithmetic),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let value = builder.load(input, span(1))?;
        let one = builder.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(2))?;
        builder.binary(SolveBinaryOperator::Add, value, one, span(3))?;
        Ok(())
    })
    .unwrap();
    assert_eq!(
        class_of_last(&program),
        FaultClass::MayFault(FaultKind::IntegerArithmetic)
    );
}

#[test]
fn scalar_domain_proof_checks_intermediates_even_when_the_result_fits() {
    let arithmetic =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
    let program = TypedProgram::construct(arithmetic, |builder| {
        let input = builder.declare_slot(
            integer(arithmetic),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let value = builder.load(input, span(1))?;
        let one = builder.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(2))?;
        let next = builder.binary(SolveBinaryOperator::Add, value, one, span(3))?;
        builder.binary(SolveBinaryOperator::Subtract, next, one, span(4))?;
        Ok(())
    })
    .unwrap();
    let maximum = i64::from(i32::MAX);
    let word = SolveIntegerDomain::construct(i32::MIN.into(), maximum).unwrap();
    assert!(program.proves_scalar_integer_domain(&[[0, maximum - 1]], word));
    assert!(!program.proves_scalar_integer_domain(&[[0, maximum]], word));
    assert!(program.proves_scalar_integer_domain(&[[0, maximum]], SolveIntegerDomain::FULL));
    assert!(!program.proves_scalar_integer_domain(&[[1, 0]], word));
}

#[test]
fn real_arithmetic_cannot_fault_and_a_store_always_runs() {
    let arithmetic = profile();
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let program = TypedProgram::construct(arithmetic, |builder| {
        let output = builder.declare_slot(
            real,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(0),
        )?;
        let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span(1))?;
        let sum = builder.binary(SolveBinaryOperator::Divide, zero, zero, span(2))?;
        builder.store(output, sum, span(3))
    })
    .unwrap();
    assert_eq!(program.fault_class(1), FaultClass::CannotFault);
    assert_eq!(program.fault_class(2), FaultClass::HasEffect);
    assert_eq!(program.region_fault_class(), FaultClass::CannotFault);
}

fn map_squaring_binder(upper: i64) -> TypedProgram {
    let arithmetic = profile();
    let domain = StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper,
            step: 1,
        }],
    };
    TypedProgram::construct(arithmetic, |builder| {
        builder.map(
            domain.clone(),
            &[],
            integer(arithmetic),
            span(0),
            |region, _, binders, output| {
                let binder = region.load(binders[0], span(1))?;
                let square =
                    region.binary(SolveBinaryOperator::Multiply, binder, binder, span(2))?;
                region.store(output, square, span(3))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn the_interval_of_a_loop_binder_is_its_domain() {
    // 1..=4 squared is at most 16: the body cannot fault, so the map is prunable.
    let program = map_squaring_binder(4);
    assert_eq!(program.fault_class(0), FaultClass::CannotFault);
    // 1..=100000 squared leaves the i32 domain: the map may fault and always runs.
    let program = map_squaring_binder(100_000);
    assert_eq!(
        program.fault_class(0),
        FaultClass::MayFault(FaultKind::IntegerArithmetic)
    );
}

#[test]
fn a_binder_bound_outside_the_integer_domain_has_no_interval() {
    let domain = SolveIntegerDomain::construct(-8, 8).unwrap();
    assert!(crate::SolveIntegerInterval::span(domain, 1, 9).is_none());
    assert!(crate::SolveIntegerInterval::point(domain, -9).is_none());
    let interval = crate::SolveIntegerInterval::span(domain, 8, 1).unwrap();
    assert_eq!((interval.low(), interval.high()), (1, 8));
    assert!(interval.multiply(interval, domain).is_none());
    assert_eq!(
        interval.negate(domain).map(|n| (n.low(), n.high())),
        Some((-8, -1))
    );
}

#[test]
fn scalar_folds_agree_with_point_intervals() {
    use crate::{SolveIntegerInterval, fold_scalar_binary};
    let domain = SolveIntegerDomain::construct(-1000, 1000).unwrap();
    let integer = SolveScalarType::Integer(domain);
    for operator in [
        SolveBinaryOperator::Add,
        SolveBinaryOperator::Subtract,
        SolveBinaryOperator::Multiply,
        SolveBinaryOperator::Min,
        SolveBinaryOperator::Max,
    ] {
        for (lhs, rhs) in [(-40, 25), (31, 31), (999, 2), (-1000, 1), (0, -7)] {
            let folded = fold_scalar_binary(integer, operator, (lhs, rhs));
            let interval = SolveIntegerInterval::point(domain, lhs).unwrap().binary(
                operator,
                SolveIntegerInterval::point(domain, rhs).unwrap(),
                domain,
            );
            let point = interval.map(|interval| (interval.low(), interval.high()));
            assert_eq!(
                folded.map(|value| (value, value)),
                point,
                "{operator:?}({lhs}, {rhs})"
            );
        }
    }
}

#[test]
fn bounded_fold_keeps_an_integer_fault_and_prunes_a_proven_total_transition() {
    let arithmetic = profile();
    for (upper, expected) in [
        (10, FaultClass::CannotFault),
        (100_000, FaultClass::MayFault(FaultKind::IntegerArithmetic)),
    ] {
        let domain = StructuredIndexDomain {
            binders: vec![StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id: 0,
                display_name: "i".to_string(),
                lower: 1,
                upper,
                step: 1,
            }],
        };
        let program = TypedProgram::construct(arithmetic, |builder| {
            let initial = builder.constant(SolveValue::integer(arithmetic, 0).unwrap(), span(0))?;
            builder.fold(
                domain.clone(),
                &[initial],
                &[],
                span(1),
                |body, _, _, binders, outputs| {
                    let value = body.load(binders[0], span(2))?;
                    let square =
                        body.binary(SolveBinaryOperator::Multiply, value, value, span(3))?;
                    body.store(outputs[0], square, span(4))
                },
            )?;
            Ok(())
        })
        .unwrap();
        assert_eq!(class_of_last(&program), expected);
    }
}

fn destination_of(operation: &SolveOperation) -> SolveRegisterId {
    let mut found = None;
    operation.visit_output_registers(|register| found = Some(register));
    found.expect("operation defines a register")
}

fn interval_of_last(program: &TypedProgram) -> Option<(i64, i64)> {
    let last = program.operations().last().unwrap().operation();
    program
        .integer_intervals()
        .register(destination_of(last))
        .map(|interval| (interval.low(), interval.high()))
}

#[test]
fn a_quotient_by_a_positive_divisor_cannot_fault_and_has_its_interval() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let seven = builder.constant(SolveValue::integer(arithmetic, 7).unwrap(), span(0))?;
        let two = builder.constant(SolveValue::integer(arithmetic, 2).unwrap(), span(1))?;
        builder.binary(SolveBinaryOperator::IntegerQuotient, seven, two, span(2))?;
        Ok(())
    })
    .unwrap();
    assert_eq!(class_of_last(&program), FaultClass::CannotFault);
    assert_eq!(interval_of_last(&program), Some((3, 3)));
}

#[test]
fn a_quotient_by_a_divisor_that_may_be_zero_may_fault_and_has_no_interval() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let seven = builder.constant(SolveValue::integer(arithmetic, 7).unwrap(), span(0))?;
        let zero = builder.constant(SolveValue::integer(arithmetic, 0).unwrap(), span(1))?;
        builder.binary(SolveBinaryOperator::IntegerQuotient, seven, zero, span(2))?;
        Ok(())
    })
    .unwrap();
    assert_eq!(
        class_of_last(&program),
        FaultClass::MayFault(FaultKind::IntegerArithmetic)
    );
    assert_eq!(interval_of_last(&program), None);
}

#[test]
fn a_select_between_bounded_integers_has_the_hull_of_both() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let two = builder.constant(SolveValue::integer(arithmetic, 2).unwrap(), span(0))?;
        let nine = builder.constant(SolveValue::integer(arithmetic, 9).unwrap(), span(1))?;
        let less = builder.compare(SolveCompareOperator::Less, two, nine, span(2))?;
        builder.select(less, two, nine, span(3))?;
        Ok(())
    })
    .unwrap();
    assert_eq!(interval_of_last(&program), Some((2, 9)));
}

#[test]
fn a_region_body_sees_the_intervals_of_its_binders_as_entered() {
    // 1..=4 squared: inside the map body, the binder spans 1..=4 and its
    // square 1..=16; the body's own construction alone knows neither.
    let program = map_squaring_binder(4);
    let SolveOperation::Map { body, .. } = program.operations()[0].operation() else {
        panic!("operation 0 is the map");
    };
    let body = body.body();
    let square = destination_of(body.operations()[1].operation());
    let entered = program.integer_intervals().region(0, 0).unwrap();
    let interval = entered.register(square).unwrap();
    assert_eq!((interval.low(), interval.high()), (1, 16));
    assert_eq!(body.integer_intervals().register(square), None);
    assert!(program.integer_intervals().region(0, 1).is_none());
}

#[test]
fn a_local_store_proves_an_in_range_update_until_overwritten() {
    let arithmetic = profile();
    let real = SolveScalarType::real(arithmetic);
    let program = TypedProgram::construct(arithmetic, |builder| {
        let aggregate_slot = builder.declare_slot(
            SolveValueType::tensor(real, vec![2]).unwrap(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let unknown_slot = builder.declare_slot(
            integer(arithmetic),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(1),
        )?;
        let local = builder.declare_slot(
            integer(arithmetic),
            SolveStorageClass::MethodLocal,
            SolveSlotAccess::ReadWrite,
            span(2),
        )?;
        let aggregate = builder.load(aggregate_slot, span(3))?;
        let value = builder.constant(SolveValue::real(arithmetic, 7.0), span(4))?;
        let in_range = builder.constant(SolveValue::integer(arithmetic, 2).unwrap(), span(5))?;
        let out_of_range =
            builder.constant(SolveValue::integer(arithmetic, 3).unwrap(), span(6))?;
        let unknown = builder.load(unknown_slot, span(7))?;
        for stored in [in_range, unknown, out_of_range] {
            builder.store(local, stored, span(8))?;
            let index = builder.load(local, span(9))?;
            builder.update_element(aggregate, value, &[index], span(10))?;
        }
        Ok(())
    })
    .unwrap();
    let updates = program
        .operations()
        .iter()
        .enumerate()
        .filter(|(_, op)| matches!(op.operation(), SolveOperation::UpdateElement { .. }))
        .map(|(ordinal, _)| program.fault_class(ordinal))
        .collect::<Vec<_>>();
    assert_eq!(
        updates,
        [
            FaultClass::CannotFault,
            FaultClass::MayFault(FaultKind::IndexBounds),
            FaultClass::MayFault(FaultKind::IndexBounds),
        ],
    );
}

#[test]
fn an_overflowing_narrow_integer_result_clears_the_local_index_proof() {
    let arithmetic = SolveArithmeticProfile::construct(
        SolveRealFormat::Binary64,
        SolveIntegerDomain::construct(-128, 127).unwrap(),
    );
    let program = TypedProgram::construct(arithmetic, |builder| {
        let local = builder.declare_slot(
            integer(arithmetic),
            SolveStorageClass::MethodLocal,
            SolveSlotAccess::ReadWrite,
            span(0),
        )?;
        let known = builder.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(1))?;
        builder.store(local, known, span(2))?;
        let max = builder.constant(SolveValue::integer(arithmetic, 127).unwrap(), span(3))?;
        let overflow = builder.binary(SolveBinaryOperator::Add, max, known, span(4))?;
        let apparent_index =
            builder.binary(SolveBinaryOperator::Subtract, overflow, max, span(5))?;
        builder.store(local, apparent_index, span(6))?;
        builder.load(local, span(7))?;
        Ok(())
    })
    .unwrap();
    assert_eq!(
        program.fault_class(3),
        FaultClass::MayFault(FaultKind::IntegerArithmetic)
    );
    let SolveOperation::Load { destination, .. } = program.operations().last().unwrap().operation()
    else {
        panic!("the final operation loads the local index");
    };
    assert_eq!(program.integer_intervals().register(*destination), None);
}
