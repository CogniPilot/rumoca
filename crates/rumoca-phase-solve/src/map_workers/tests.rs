use super::*;
use rumoca_core::native_body::PtxArithmetic;
use rumoca_core::{IndexBinderProvenance, SourceId, Span, StructuredIndexBinder};
use rumoca_ir_solve::{
    SolveArithmeticProfile, SolveIntegerDomain, SolvePureCallIdentity, SolvePureCallOutput,
    SolvePureCallTableBuilder, SolveRealFormat, SolveScalarType, SolveTargetProfile,
    SolveUnaryOperator, SolveValueType,
};
use std::num::NonZeroU64;

#[derive(Clone, Copy)]
enum PointBody {
    Total,
    CheckedGather,
    DeviceArithmetic,
}

fn identity(index: u64) -> SolvePureCallIdentity {
    SolvePureCallIdentity::issued(NonZeroU64::new(index).unwrap())
}

fn table(point_body: PointBody, consumer_width: Option<i64>) -> SolvePureCallTable {
    let source = Span::from_offsets(SourceId::from_source_name("worker.mo"), 1, 2);
    let profile =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary32, SolveIntegerDomain::FULL);
    let real_type = SolveScalarType::real(profile);
    let real = SolveValueType::scalar(real_type);
    let integer = SolveValueType::scalar(SolveScalarType::integer(profile));
    let data = SolveValueType::tensor(real_type, vec![4]).unwrap();
    let mut table = SolvePureCallTable::builder(profile);
    let point = table
        .add_owner(
            identity(1),
            vec![data.clone(), integer.clone()],
            vec![SolvePureCallOutput::result(real.clone())],
            source,
            |builder, inputs, outputs| {
                let data = builder.load(inputs[0], source)?;
                let value = match point_body {
                    PointBody::Total => {
                        let first = builder.project_element(data, vec![0], source)?;
                        builder.unary(SolveUnaryOperator::Abs, first, source)?
                    }
                    PointBody::CheckedGather => {
                        let index = builder.load(inputs[1], source)?;
                        builder.project_element_dynamic(data, &[index], source)?
                    }
                    PointBody::DeviceArithmetic => {
                        let first = builder.project_element(data, vec![0], source)?;
                        builder.native(
                            NativeBody::Ptx(PtxArithmetic::ReciprocalSquareRoot),
                            &[first],
                            source,
                        )?[0]
                    }
                };
                builder.store(outputs[0], value, source)
            },
        )
        .unwrap();
    let wrapper = table
        .add_owner(
            identity(2),
            vec![data.clone(), integer],
            vec![SolvePureCallOutput::result(real.clone())],
            source,
            |builder, inputs, outputs| {
                let data = builder.load(inputs[0], source)?;
                let index = builder.load(inputs[1], source)?;
                let result = builder.call(point, &[data, index], source)?;
                builder.store(outputs[0], result[0], source)
            },
        )
        .unwrap();
    let result_type = SolveValueType::tensor(real_type, vec![8]).unwrap();
    let consumer = consumer_width.map(|_| add_consumer(&mut table, &result_type, profile, source));
    table
        .add_owner(
            identity(3),
            vec![data],
            vec![SolvePureCallOutput::result(result_type)],
            source,
            |builder, inputs, outputs| {
                let data = builder.load(inputs[0], source)?;
                let domain = StructuredIndexDomain {
                    binders: vec![StructuredIndexBinder {
                        provenance: IndexBinderProvenance::Generated,
                        id: 0,
                        display_name: "point".into(),
                        lower: 1,
                        upper: 8,
                        step: 1,
                    }],
                };
                let mapped = builder.map(
                    domain,
                    &[data],
                    real,
                    source,
                    |point, captures, binders, out| {
                        let data = point.load(captures[0], source)?;
                        let index = point.load(binders[0], source)?;
                        let value = point.call(wrapper, &[data, index], source)?;
                        point.store(out, value[0], source)
                    },
                )?;
                let result = if let Some((width, consumer)) = consumer_width.zip(consumer) {
                    let width = builder.constant(
                        rumoca_ir_solve::SolveValue::integer(profile, width).unwrap(),
                        source,
                    )?;
                    builder.call(consumer, &[mapped, width], source)?[0]
                } else {
                    mapped
                };
                builder.store(outputs[0], result, source)
            },
        )
        .unwrap();
    table.finish()
}

fn add_consumer(
    table: &mut SolvePureCallTableBuilder,
    result_type: &SolveValueType,
    profile: SolveArithmeticProfile,
    source: Span,
) -> SolvePureCallOwnerId {
    table
        .add_owner(
            identity(4),
            vec![
                result_type.clone(),
                SolveValueType::scalar(SolveScalarType::integer(profile)),
            ],
            vec![SolvePureCallOutput::result(result_type.clone())],
            source,
            |builder, inputs, outputs| {
                let aggregate = builder.load(inputs[0], source)?;
                builder.store(outputs[0], aggregate, source)
            },
        )
        .unwrap()
}

#[test]
fn linked_maps_retain_exact_sites_and_require_an_ordered_join_for_faults() {
    let target = SolveTargetProfile::current_dense_host();
    for (point, completion) in [
        (PointBody::Total, SolveMapCompletion::Infallible),
        (PointBody::CheckedGather, SolveMapCompletion::OrderedFault),
    ] {
        let table = table(point, None);
        let proofs = prove_map_workers(&table, &target);
        let [proof] = proofs.as_slice() else {
            panic!("expected one map")
        };
        let (owner, enclosing, index) = proof.site();
        assert_eq!(owner, table.owners()[2].id());
        assert!(std::ptr::eq(enclosing, table.owners()[2].body()));
        assert!(
            !enclosing
                .independent_passes(index)
                .unwrap()
                .admits_scalar_workers()
        );
        assert_eq!(proof.domain().scalar_count(), Ok(8));
        assert_eq!(proof.device_arithmetic(), target.device_arithmetic());
        assert_eq!(proof.completion(), completion);
    }
}

#[test]
fn native_device_workers_require_the_selected_arithmetic() {
    let table = table(PointBody::DeviceArithmetic, None);
    let target = SolveTargetProfile::current_dense_host();
    assert!(prove_map_workers(&table, &target).is_empty());
    let mut declaration = serde_json::to_value(target).unwrap();
    declaration["device_arithmetic"] = serde_json::json!("nvptx-f32");
    let target: SolveTargetProfile = serde_json::from_value(declaration).unwrap();
    let proofs = prove_map_workers(&table, &target);
    assert_eq!(proofs.len(), 1);
    assert_eq!(
        proofs[0].device_arithmetic(),
        SolveDeviceArithmetic::NvptxF32
    );
    assert_eq!(proofs[0].completion(), SolveMapCompletion::Infallible);
}

#[test]
fn binds_only_a_sole_call_consumer_with_the_complete_point_count() {
    let target = SolveTargetProfile::current_dense_host();
    let table_with_consumer = table(PointBody::Total, Some(8));
    let proofs = prove_map_workers(&table_with_consumer, &target);
    let (_, _, index) = proofs[0].site();
    assert_eq!(
        proofs[0].full_domain_consumer(),
        Some((index + 2, table_with_consumer.owners()[2].id()))
    );

    let partial_count = table(PointBody::Total, Some(7));
    assert!(
        prove_map_workers(&partial_count, &target)[0]
            .full_domain_consumer()
            .is_none()
    );
}
