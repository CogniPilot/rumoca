use rumoca_core::ExtentConstraint;
use rumoca_ir_solve::{SolveFunctionTarget, SolveRuntimeTensorType};

use super::*;

fn checked_sample() -> SolvePureCallTable {
    let arithmetic = SolveArithmeticProfile::BINARY64;
    let points_type = SolveRuntimeTensorType::construct(
        SolveScalarType::real(arithmetic),
        Box::new([ExtentConstraint::Flexible, ExtentConstraint::Fixed(3)]),
    )
    .unwrap();
    let offsets_type = SolveRuntimeTensorType::construct(
        SolveScalarType::integer(arithmetic),
        Box::new([ExtentConstraint::Flexible]),
    )
    .unwrap();
    SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(998),
            vec![SolveValueType::scalar(SolveScalarType::integer(arithmetic))],
            vec![SolvePureCallOutput::result(SolveValueType::scalar(
                SolveScalarType::real(arithmetic),
            ))],
            span(0),
            |builder, inputs, outputs| {
                let n = builder.load(inputs[0], span(1))?;
                let three =
                    builder.constant(SolveValue::integer(arithmetic, 3).unwrap(), span(2))?;
                let two = builder.constant(SolveValue::real(arithmetic, 2.0), span(3))?;
                let points = builder.runtime_fill(points_type, two, &[n, three], span(4))?;
                let one = builder.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(5))?;
                let next = builder.binary(SolveBinaryOperator::Add, n, one, span(6))?;
                let offsets = builder.runtime_fill(offsets_type, one, &[next], span(7))?;
                let size = builder.runtime_size(offsets, one, span(8))?;
                let size =
                    builder.convert(SolveConversionOperator::IntegerToReal, size, span(9))?;
                let sum = builder.runtime_sum(points, span(10))?;
                let result = builder.binary(SolveBinaryOperator::Add, sum, size, span(11))?;
                builder.store(outputs[0], result, span(12))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn runtime_tensors_in_one_frame_leave_the_scalar_interface_fixed() {
    let table = checked_sample();
    let owner = &table.owners()[0];
    let site = owner.call_site();
    assert_eq!(site.output_dependencies()[0][0].inputs(), 0..1);
    assert_eq!(site.execution_reads(), [0]);
    for (n, expected) in [(2, 15.0), (3, 22.0), (0, 1.0)] {
        let input =
            TypedValue::construct(owner.inputs()[0].clone(), vec![SolveValueKind::Integer(n)])
                .unwrap();
        let result = stopping_call(&table, owner.id(), &[input]).unwrap();
        assert_eq!(
            result[0].elements(),
            [real_kind(SolveRealFormat::Binary64, expected)]
        );
    }
    assert_eq!(owner.body().runtime_tensor_count(), 2);
    for target in [SolveFunctionTarget::CFmi, SolveFunctionTarget::Wasm] {
        let refused = target.admit_finite_domain(owner.body()).unwrap_err();
        assert_eq!(refused.opcode(), "runtime_tensor");
        assert_eq!(refused.provenance(), span(4));
    }
}

#[test]
fn runtime_tensor_wire_replays_and_refuses_a_forged_descriptor() {
    let table = checked_sample();
    let mut wire = serde_json::to_value(&table).unwrap();
    let replayed: SolvePureCallTable = serde_json::from_value(wire.clone()).unwrap();
    assert_eq!(table, replayed);
    let operations = wire["owners"][0]["body"]["operations"]
        .as_array_mut()
        .unwrap();
    let sum = operations
        .iter_mut()
        .find(|row| row["operation"]["tensor"]["tensor_operation"] == "sum")
        .unwrap();
    sum["operation"]["tensor"]["tensor"] = serde_json::json!(99);
    assert!(serde_json::from_value::<SolvePureCallTable>(wire).is_err());
}

#[test]
fn runtime_result_publications_match_the_declared_owner_interface() {
    let arithmetic = SolveArithmeticProfile::BINARY64;
    let declared = SolveRuntimeTensorType::construct(
        SolveScalarType::integer(arithmetic),
        Box::new([ExtentConstraint::Flexible]),
    )
    .unwrap();
    let provenance = span(1);
    let mut table = SolvePureCallTable::builder(arithmetic);
    let error = table
        .add_owner_with_runtime_tensors(
            identity(998),
            vec![],
            vec![],
            (&[], &[declared]),
            provenance,
            |_, _, _| Ok(()),
        )
        .unwrap_err();
    assert_eq!(
        error,
        rumoca_ir_solve::SolveProgramConstructionError::InvalidCallOutput { provenance }
    );
}

#[test]
fn runtime_record_result_crosses_typed_owner_boundary() {
    let arithmetic = SolveArithmeticProfile::BINARY64;
    let integer = SolveScalarType::integer(arithmetic);
    let real = SolveScalarType::real(arithmetic);
    let points_type = SolveRuntimeTensorType::construct(
        real,
        Box::new([ExtentConstraint::Flexible, ExtentConstraint::Fixed(3)]),
    )
    .unwrap();
    let offsets_type =
        SolveRuntimeTensorType::construct(integer, Box::new([ExtentConstraint::Flexible])).unwrap();
    let runtime_results = [points_type.clone(), offsets_type.clone()];
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        let maker = table.add_owner_with_runtime_tensors(
            identity(998),
            vec![SolveValueType::scalar(integer)],
            vec![],
            (&[], &runtime_results),
            span(0),
            |builder, inputs, _| {
                let n = builder.load(inputs[0], span(1))?;
                let three =
                    builder.constant(SolveValue::integer(arithmetic, 3).unwrap(), span(2))?;
                let two = builder.constant(SolveValue::real(arithmetic, 2.0), span(3))?;
                let points = builder.runtime_fill(points_type, two, &[n, three], span(4))?;
                let one = builder.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(5))?;
                let next = builder.binary(SolveBinaryOperator::Add, n, one, span(6))?;
                let offsets = builder.runtime_fill(offsets_type, one, &[next], span(7))?;
                assert_eq!(builder.publish_runtime_tensor(points, span(8))?, 0);
                assert_eq!(builder.publish_runtime_tensor(offsets, span(9))?, 1);
                Ok(())
            },
        )?;
        table.add_owner(
            identity(999),
            vec![SolveValueType::scalar(integer)],
            vec![SolvePureCallOutput::result(SolveValueType::scalar(real))],
            span(10),
            |builder, inputs, outputs| {
                let n = builder.load(inputs[0], span(11))?;
                let call = builder.emit_call(maker, &[n], span(12))?;
                assert!(call.registers().is_empty());
                let [points, offsets] = call.runtime_tensors() else {
                    panic!("two record fields")
                };
                let one =
                    builder.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(13))?;
                let size = builder.runtime_size(*offsets, one, span(14))?;
                let size =
                    builder.convert(SolveConversionOperator::IntegerToReal, size, span(15))?;
                let sum = builder.runtime_sum(*points, span(16))?;
                let result = builder.binary(SolveBinaryOperator::Add, sum, size, span(17))?;
                builder.store(outputs[0], result, span(18))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut wire = serde_json::to_value(&table).unwrap();
    let replayed: SolvePureCallTable = serde_json::from_value(wire.clone()).unwrap();
    assert_eq!(table, replayed);
    let maker = &replayed.owners()[0];
    assert!(maker.scalar_boundary().is_err());
    let reader = &replayed.owners()[1];
    let site = reader.call_site();
    assert_eq!(site.output_dependencies()[0][0].inputs(), 0..1);
    assert_eq!(site.execution_reads(), [0]);
    for (n, expected) in [(2, 15.0), (3, 22.0), (0, 1.0)] {
        let input =
            TypedValue::construct(reader.inputs()[0].clone(), vec![SolveValueKind::Integer(n)])
                .unwrap();
        let result = stopping_call(&replayed, reader.id(), &[input]).unwrap();
        assert_eq!(
            result[0].elements(),
            [real_kind(SolveRealFormat::Binary64, expected)]
        );
    }
    wire["owners"][1]["body"]["operations"][1]["operation"]["runtime_destinations"]
        .as_array_mut()
        .unwrap()
        .swap(0, 1);
    assert!(serde_json::from_value::<SolvePureCallTable>(wire).is_err());
}

#[test]
fn runtime_tensor_arguments_keep_their_type_and_order_when_replayed() {
    let arithmetic = SolveArithmeticProfile::BINARY64;
    let integer = SolveScalarType::integer(arithmetic);
    let real = SolveScalarType::real(arithmetic);
    let points = SolveRuntimeTensorType::construct(
        real,
        Box::new([ExtentConstraint::Flexible, ExtentConstraint::Fixed(3)]),
    )
    .unwrap();
    let offsets =
        SolveRuntimeTensorType::construct(integer, Box::new([ExtentConstraint::Flexible])).unwrap();
    let runtime_inputs = [points.clone(), offsets.clone()];
    let scalar_result = || vec![SolvePureCallOutput::result(SolveValueType::scalar(real))];
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        let receiver = table.add_owner_with_runtime_tensors(
            identity(9980),
            vec![],
            scalar_result(),
            (&runtime_inputs, &[]),
            span(0),
            |builder, _, outputs| {
                let points = builder.runtime_tensor_input(0, span(1))?;
                let result = builder.runtime_sum(points, span(2))?;
                builder.store(outputs[0], result, span(3))
            },
        )?;
        table.add_owner(
            identity(9981),
            vec![SolveValueType::scalar(integer)],
            scalar_result(),
            span(4),
            |builder, inputs, outputs| {
                let n = builder.load(inputs[0], span(5))?;
                let three =
                    builder.constant(SolveValue::integer(arithmetic, 3).unwrap(), span(6))?;
                let two = builder.constant(SolveValue::real(arithmetic, 2.0), span(7))?;
                let points = builder.runtime_fill(points, two, &[n, three], span(8))?;
                let offsets = builder.runtime_fill(offsets, three, &[n], span(9))?;
                let call = builder.emit_call_with_arguments(
                    receiver,
                    &[],
                    (&[], &[points, offsets]),
                    span(10),
                )?;
                builder.store(outputs[0], call.registers()[0], span(11))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut wire = serde_json::to_value(&table).unwrap();
    let replayed: SolvePureCallTable = serde_json::from_value(wire.clone()).unwrap();
    let caller = &replayed.owners()[1];
    let input = TypedValue::construct(caller.inputs()[0].clone(), vec![SolveValueKind::Integer(2)])
        .unwrap();
    let result = stopping_call(&replayed, caller.id(), &[input]).unwrap();
    assert_eq!(
        result[0].elements(),
        [real_kind(SolveRealFormat::Binary64, 12.0)]
    );
    let arguments = wire["owners"][1]["body"]["operations"]
        .as_array_mut()
        .unwrap()
        .iter_mut()
        .find_map(|entry| entry["operation"].get_mut("runtime_arguments"))
        .unwrap();
    arguments.as_array_mut().unwrap().swap(0, 1);
    assert!(serde_json::from_value::<SolvePureCallTable>(wire).is_err());
}
