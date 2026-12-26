use super::*;
use rumoca_core::native_body::PtxArithmetic;
use rumoca_core::{IndexBinderProvenance, SourceId, Span, StructuredIndexBinder};
use rumoca_ir_solve::{
    ProgramTensorViewAxis, SolveArithmeticProfile, SolveBinaryOperator, SolveIntegerDomain,
    SolvePureCallIdentity, SolvePureCallOutput, SolvePureCallTableBuilder, SolveRealFormat,
    SolveScalarType, SolveTargetProfile, SolveUnaryOperator, SolveValue, SolveValueType,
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

fn reduction_table(reverse_operands: bool, reuse_map: bool) -> SolvePureCallTable {
    let source = Span::from_offsets(SourceId::from_source_name("reduction.mo"), 1, 2);
    let profile = SolveArithmeticProfile::BINARY64;
    let real = SolveScalarType::real(profile);
    let values = SolveValueType::tensor(real, vec![32, 3]).unwrap();
    let column_sums = SolveValueType::tensor(real, vec![3]).unwrap();
    let mut table = SolvePureCallTable::builder(profile);
    let reduction = table
        .add_owner(
            identity(1),
            vec![values.clone()],
            vec![SolvePureCallOutput::result(column_sums.clone())],
            source,
            |builder, inputs, outputs| {
                let mut rows = builder.load(inputs[0], source)?;
                for offset in [16, 8, 4, 2] {
                    let left = builder.project_slice(rows, vec![0, 0], vec![offset, 3], source)?;
                    let right =
                        builder.project_slice(rows, vec![offset, 0], vec![offset, 3], source)?;
                    rows = builder.binary(SolveBinaryOperator::Add, left, right, source)?;
                }
                let mut row = |index| {
                    let index =
                        builder.constant(SolveValue::integer(profile, index).unwrap(), source)?;
                    builder.project_view(
                        rows,
                        &[
                            ProgramTensorViewAxis::Index(index),
                            ProgramTensorViewAxis::Span {
                                origin: 0,
                                extent: 3,
                            },
                        ],
                        source,
                    )
                };
                let left = row(1)?;
                let right = row(2)?;
                let (left, right) = if reverse_operands {
                    (right, left)
                } else {
                    (left, right)
                };
                let result = builder.binary(SolveBinaryOperator::Add, left, right, source)?;
                builder.store(outputs[0], result, source)
            },
        )
        .unwrap();
    let mut outputs = vec![SolvePureCallOutput::result(column_sums.clone())];
    if reuse_map {
        outputs.push(SolvePureCallOutput::result(values));
    }
    table
        .add_owner(
            identity(2),
            vec![column_sums.clone()],
            outputs,
            source,
            |builder, inputs, outputs| {
                let columns = builder.load(inputs[0], source)?;
                let domain = StructuredIndexDomain {
                    binders: vec![StructuredIndexBinder {
                        provenance: IndexBinderProvenance::Generated,
                        id: 0,
                        display_name: "point".into(),
                        lower: 1,
                        upper: 32,
                        step: 1,
                    }],
                };
                let mapped = builder.map(
                    domain,
                    &[columns],
                    column_sums,
                    source,
                    |worker, captures, _, out| {
                        let row = worker.load(captures[0], source)?;
                        worker.store(out, row, source)
                    },
                )?;
                let result = builder.call(reduction, &[mapped], source)?[0];
                builder.store(outputs[0], result, source)?;
                if let Some(output) = outputs.get(1) {
                    builder.store(*output, mapped, source)?;
                }
                Ok(())
            },
        )
        .unwrap();
    table.finish()
}

#[test]
fn links_the_exact_ordered_reduction_to_its_only_map_use() {
    let table = reduction_table(false, false);
    let proofs = prove_map_workers(&table, &SolveTargetProfile::current_dense_host());
    let [worker] = proofs.as_slice() else {
        panic!("expected one checked map");
    };
    let reduction = worker.ordered_lane_reduction().unwrap();
    assert_eq!(reduction.offsets(), &[16, 8, 4, 2, 1]);
    assert_eq!(reduction.columns(), 3);
    let (ordinal, owner) = reduction.consumer();
    assert_eq!(ordinal, worker.site().2 + 1);
    assert!(std::ptr::eq(owner, &table.owners()[0]));
}

#[test]
fn refuses_reordered_addition_and_maps_with_an_additional_use() {
    for (reverse_operands, reuse_map) in [(true, false), (false, true)] {
        let table = reduction_table(reverse_operands, reuse_map);
        let proofs = prove_map_workers(&table, &SolveTargetProfile::current_dense_host());
        let [worker] = proofs.as_slice() else {
            panic!("expected independent map points");
        };
        assert!(worker.ordered_lane_reduction().is_none());
    }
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

#[test]
fn issues_standalone_stages_only_for_complete_maps_with_their_completion() {
    let total = table(PointBody::Total, None);
    let (plans, _) = prepare_map_stages(&total);
    let [plan] = plans.as_slice() else {
        panic!("one standalone map must be issued");
    };
    assert_eq!(plan.owner(), total.owners()[2].id());
    assert_eq!(plan.operation(), 1);
    assert_eq!(plan.points(), 8);
    assert_eq!(plan.completion(), SolveMapCompletion::Infallible);
    // A map that may fault is still a complete stage, since its in-call join
    // replays an ordered fault. It carries that completion, so consumers that
    // need a total map (graph edges, compositions) leave it out.
    let gather = table(PointBody::CheckedGather, None);
    let (plans, _) = prepare_map_stages(&gather);
    let [plan] = plans.as_slice() else {
        panic!("one standalone checked map must be issued");
    };
    assert_eq!(plan.owner(), gather.owners()[2].id());
    assert_eq!(plan.completion(), SolveMapCompletion::OrderedFault);
    assert!(
        prepare_map_stages(&table(PointBody::Total, Some(8)))
            .0
            .is_empty()
    );
    assert!(
        prepare_map_stages(&table(PointBody::DeviceArithmetic, None))
            .0
            .is_empty()
    );
}

#[test]
fn composition_binds_invocations_and_publications_by_value() {
    let source = Span::from_offsets(SourceId::from_source_name("composition.mo"), 1, 2);
    let profile = SolveArithmeticProfile::BINARY64;
    let real = SolveScalarType::real(profile);
    let values = SolveValueType::tensor(real, vec![4]).unwrap();
    let mut builder = SolvePureCallTable::builder(profile);
    let stage = builder
        .add_owner(
            identity(1),
            vec![values.clone(), values.clone()],
            vec![SolvePureCallOutput::result(values.clone())],
            source,
            |body, inputs, outputs| {
                let domain = StructuredIndexDomain {
                    binders: vec![StructuredIndexBinder {
                        provenance: IndexBinderProvenance::Generated,
                        id: 0,
                        display_name: "point".into(),
                        lower: 1,
                        upper: 4,
                        step: 1,
                    }],
                };
                let left = body.load(inputs[0], source)?;
                let right = body.load(inputs[1], source)?;
                let mapped = body.map(
                    domain,
                    &[left, right],
                    SolveValueType::scalar(real),
                    source,
                    |point, captures, binders, out| {
                        let index = point.load(binders[0], source)?;
                        let left = point.load(captures[0], source)?;
                        let left = point.project_element_dynamic(left, &[index], source)?;
                        let right = point.load(captures[1], source)?;
                        let right = point.project_element_dynamic(right, &[index], source)?;
                        let sum = point.binary(SolveBinaryOperator::Add, left, right, source)?;
                        point.store(out, sum, source)
                    },
                )?;
                body.store(outputs[0], mapped, source)
            },
        )
        .unwrap();
    let root = builder
        .add_owner(
            identity(2),
            vec![values.clone(), values.clone()],
            vec![
                SolvePureCallOutput::result(values.clone()),
                SolvePureCallOutput::result(values),
            ],
            source,
            |body, inputs, outputs| {
                let left = body.load(inputs[0], source)?;
                let right = body.load(inputs[1], source)?;
                let shared = body.call(stage, &[right, left], source)?[0];
                let second = body.call(stage, &[shared, right], source)?[0];
                body.store(outputs[1], second, source)?;
                let first = body.call(stage, &[shared, second], source)?[0];
                body.store(outputs[0], first, source)
            },
        )
        .unwrap();
    let table = builder.finish();
    let (stages, compositions) = prepare_map_stages(&table);
    let profile = stages[0].resources();
    assert_eq!(profile.instructions, 7);
    assert_eq!(profile.indexed_reads, 2);
    assert_eq!(profile.edges, 7);
    assert_eq!(profile.reuses, 1);
    assert_eq!(profile.dependency_depth, 4);
    assert_eq!(profile.peak_scalar_bits, 128);
    assert_eq!(profile.peak_input_bits, 256);
    assert_eq!(profile.peak_temporary_bits, 0);
    assert_eq!(profile.additions, 1);
    assert!(profile.simple_arithmetic);
    let [composition] = compositions.as_slice() else {
        panic!("expected one composition");
    };
    use SolveMapInput::{Argument, Stage};
    assert_eq!(composition.owner(), root);
    assert_eq!(composition.results(), [2, 1]);
    let inputs: Vec<_> = composition
        .stages()
        .iter()
        .map(SolveMapInvocation::inputs)
        .collect();
    assert_eq!(
        inputs,
        [
            &[Argument(1), Argument(0)],
            &[Stage(0), Argument(1)],
            &[Stage(0), Stage(1)]
        ]
    );
}

/// `y[i] := 2 * y[i]` over `i` in `1..=4`, a fold whose passes each write
/// their own element of the carry.
fn doubling_fold_table() -> SolvePureCallTable {
    let source = Span::from_offsets(SourceId::from_source_name("fold.mo"), 1, 2);
    let profile =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
    let data = SolveValueType::tensor(SolveScalarType::real(profile), vec![4]).unwrap();
    let mut table = SolvePureCallTable::builder(profile);
    table
        .add_owner(
            identity(1),
            vec![data.clone()],
            vec![SolvePureCallOutput::result(data)],
            source,
            |builder, inputs, outputs| {
                let y = builder.load(inputs[0], source)?;
                let domain = StructuredIndexDomain {
                    binders: vec![StructuredIndexBinder {
                        provenance: IndexBinderProvenance::Generated,
                        id: 0,
                        display_name: "i".into(),
                        lower: 1,
                        upper: 4,
                        step: 1,
                    }],
                };
                let doubled = builder.fold(
                    domain,
                    &[y],
                    &[],
                    source,
                    |pass, carried, _, binders, out| {
                        let y = pass.load(carried[0], source)?;
                        let i = pass.load(binders[0], source)?;
                        let own = pass.project_element_dynamic(y, &[i], source)?;
                        let twice = pass.binary(SolveBinaryOperator::Add, own, own, source)?;
                        let next = pass.update_element(y, twice, &[i], source)?;
                        pass.store(out[0], next, source)
                    },
                )?;
                builder.store(outputs[0], doubled[0], source)
            },
        )
        .unwrap();
    table.finish()
}

#[test]
fn a_fold_writing_its_own_elements_runs_on_infallible_workers() {
    let table = doubling_fold_table();
    let proofs = prove_fold_workers(&table, &SolveTargetProfile::current_dense_host());
    let [fold] = &proofs[..] else {
        panic!("the fold is proven: {} proofs", proofs.len());
    };
    assert_eq!(fold.passes(), 4);
    // y[i] with i in 1..=4 is inside y's extent, so no pass can fail.
    assert_eq!(fold.completion(), SolveMapCompletion::Infallible);
    assert!(!fold.nested());
}
