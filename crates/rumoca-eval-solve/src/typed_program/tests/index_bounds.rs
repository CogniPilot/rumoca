use super::*;

#[test]
fn dynamic_tensor_index_preserves_source_bounds_and_provenance() {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let matrix = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![2, 3]).unwrap();
    let integer = SolveValueType::scalar(SolveScalarType::integer(arithmetic));
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(3),
            vec![matrix.clone(), integer.clone(), integer.clone()],
            vec![SolvePureCallOutput::result(real)],
            span(20),
            |builder, inputs, outputs| {
                let matrix = builder.load(inputs[0], span(21))?;
                let row = builder.load(inputs[1], span(22))?;
                let column = builder.load(inputs[2], span(23))?;
                let selected = builder.project_element_dynamic(matrix, &[row, column], span(25))?;
                builder.store(outputs[0], selected, span(26))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let matrix = TypedValue::construct(
        matrix,
        (1..=6)
            .map(|value| real_kind(SolveRealFormat::Binary64, f64::from(value)))
            .collect(),
    )
    .unwrap();
    let integer_value = |value| {
        TypedValue::construct(integer.clone(), vec![SolveValueKind::Integer(value)]).unwrap()
    };
    let owner = table.owners()[0].id();
    let selected = eval_pure_call(
        &table,
        owner,
        &[matrix.clone(), integer_value(2), integer_value(3)],
    )
    .unwrap();
    assert_eq!(
        selected[0].elements(),
        [real_kind(SolveRealFormat::Binary64, 6.0)]
    );
    for (row, column, axis, index, extent) in [
        (0, 1, 1, 0, 2),
        (-1, 1, 1, -1, 2),
        (3, 1, 1, 3, 2),
        (i64::MIN, 1, 1, i64::MIN, 2),
        (i64::MAX, 1, 1, i64::MAX, 2),
        (1, 4, 2, 4, 3),
        (1, i64::MAX, 2, i64::MAX, 3),
    ] {
        let error = eval_pure_call(
            &table,
            owner,
            &[matrix.clone(), integer_value(row), integer_value(column)],
        )
        .unwrap_err();
        assert_eq!(
            error,
            TypedProgramEvalError::TensorIndexOutOfBounds {
                axis,
                index,
                extent,
                provenance: span(25),
            }
        );
        assert!(matches!(crate::EvalSolveError::from(error),
            crate::EvalSolveError::TensorIndexOutOfBounds {
                axis: actual_axis, index: actual_index, extent: actual_extent, span: Some(actual_span)
            } if (actual_axis, actual_index, actual_extent, actual_span) == (axis, index, extent, span(25))
        ));
    }
}

#[test]
fn a_stored_local_index_uses_its_live_execution_frame_value() {
    check_stored_local_index(false);
    check_stored_local_index(true);
}

fn check_stored_local_index(overwritten: bool) {
    use rumoca_ir_solve::{
        FaultClass, FaultKind, SolveOperation, SolveSlotAccess, SolveStorageClass,
    };

    let arithmetic = profile(SolveRealFormat::Binary64);
    let vector = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![2]).unwrap();
    let integer = SolveValueType::scalar(SolveScalarType::integer(arithmetic));
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(7),
            vec![vector.clone(), integer.clone()],
            vec![SolvePureCallOutput::result(vector.clone())],
            span(0),
            |builder, inputs, outputs| {
                let local = builder.declare_slot(
                    integer.clone(),
                    SolveStorageClass::MethodLocal,
                    SolveSlotAccess::ReadWrite,
                    span(1),
                )?;
                let in_range =
                    builder.constant(SolveValue::integer(arithmetic, 2).unwrap(), span(2))?;
                builder.store(local, in_range, span(3))?;
                if overwritten {
                    let supplied = builder.load(inputs[1], span(4))?;
                    builder.store(local, supplied, span(5))?;
                }
                let index = builder.load(local, span(6))?;
                let vector = builder.load(inputs[0], span(7))?;
                let value = builder.constant(SolveValue::real(arithmetic, 9.0), span(8))?;
                let updated = builder.update_element(vector, value, &[index], span(9))?;
                builder.store(outputs[0], updated, span(10))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    let body = owner.body();
    let update = body
        .operations()
        .iter()
        .position(|op| matches!(op.operation(), SolveOperation::UpdateElement { .. }))
        .unwrap();
    assert_eq!(
        body.fault_class(update),
        if overwritten {
            FaultClass::MayFault(FaultKind::IndexBounds)
        } else {
            FaultClass::CannotFault
        },
    );
    let inputs = [
        TypedValue::construct(
            vector.clone(),
            [1.0, 2.0]
                .map(|value| real_kind(SolveRealFormat::Binary64, value))
                .to_vec(),
        )
        .unwrap(),
        TypedValue::construct(integer.clone(), vec![SolveValueKind::Integer(3)]).unwrap(),
    ];
    let result = eval_pure_call(&table, owner.id(), &inputs);
    if overwritten {
        assert_eq!(
            result,
            Err(TypedProgramEvalError::TensorIndexOutOfBounds {
                axis: 1,
                index: 3,
                extent: 2,
                provenance: span(9),
            }),
        );
    } else {
        assert_eq!(
            result.unwrap()[0].elements(),
            [1.0, 9.0].map(|value| real_kind(SolveRealFormat::Binary64, value)),
        );
    }
}

#[test]
fn a_nested_region_store_preserves_the_callers_local_index() {
    use rumoca_ir_solve::{FaultClass, SolveOperation, SolveSlotAccess, SolveStorageClass};

    let arithmetic = profile(SolveRealFormat::Binary64);
    let vector = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![2]).unwrap();
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let integer = SolveValueType::scalar(SolveScalarType::integer(arithmetic));
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(8),
            vec![vector.clone(), boolean],
            vec![SolvePureCallOutput::result(vector.clone())],
            span(30),
            |builder, inputs, outputs| {
                let local = builder.declare_slot(
                    integer.clone(),
                    SolveStorageClass::MethodLocal,
                    SolveSlotAccess::ReadWrite,
                    span(31),
                )?;
                let two =
                    builder.constant(SolveValue::integer(arithmetic, 2).unwrap(), span(32))?;
                builder.store(local, two, span(33))?;
                let array = builder.load(inputs[0], span(34))?;
                let condition = builder.load(inputs[1], span(35))?;
                // Two captures and one output place the child local at the same slot ID.
                let values = builder.conditional(
                    condition,
                    &[array, condition],
                    vec![integer.clone()],
                    span(36),
                    |region, _, output| {
                        let local = region.declare_slot(
                            integer.clone(),
                            SolveStorageClass::MethodLocal,
                            SolveSlotAccess::ReadWrite,
                            span(37),
                        )?;
                        let three = region
                            .constant(SolveValue::integer(arithmetic, 3).unwrap(), span(38))?;
                        region.store(local, three, span(39))?;
                        let result = region.load(local, span(40))?;
                        region.store(output[0], result, span(41))
                    },
                    |region, _, output| {
                        let zero = region
                            .constant(SolveValue::integer(arithmetic, 0).unwrap(), span(42))?;
                        region.store(output[0], zero, span(43))
                    },
                )?;
                let index = builder.load(local, span(44))?;
                let value =
                    builder.convert(SolveConversionOperator::IntegerToReal, values[0], span(45))?;
                let result = builder.update_element(array, value, &[index], span(46))?;
                builder.store(outputs[0], result, span(47))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let owner = &table.owners()[0];
    let body = owner.body();
    let branch = body
        .operations()
        .iter()
        .find_map(|op| match op.operation() {
            SolveOperation::Conditional { if_true, .. } => Some(if_true.body()),
            _ => None,
        })
        .unwrap();
    assert_eq!(
        body.slots().last().unwrap().id(),
        branch.slots().last().unwrap().id()
    );
    let (ordinal, index) = body
        .operations()
        .iter()
        .enumerate()
        .find_map(|(ordinal, op)| match op.operation() {
            SolveOperation::UpdateElement { indices, .. } => Some((ordinal, indices[0])),
            _ => None,
        })
        .unwrap();
    let interval = body.integer_intervals().register(index).unwrap();
    assert_eq!((interval.low(), interval.high()), (2, 2));
    assert_eq!(body.fault_class(ordinal), FaultClass::CannotFault);

    let array = TypedValue::construct(
        vector,
        [1.0, 2.0]
            .map(|value| real_kind(SolveRealFormat::Binary64, value))
            .to_vec(),
    )
    .unwrap();
    let result = eval_pure_call(
        &table,
        owner.id(),
        &[array, TypedValue::scalar(&SolveValue::boolean(true))],
    )
    .unwrap();
    assert_eq!(
        result[0].elements(),
        [1.0, 3.0].map(|value| real_kind(SolveRealFormat::Binary64, value))
    );
}
