mod coordinate_precision;
mod regions;

use super::*;
use crate::SolveBinaryOperator;
use std::collections::BTreeSet;

#[test]
fn aggregate_presence_forwarded_to_a_scalar_call_keeps_scalar_coordinates() {
    // One complete assigned payload has one scalar Boolean presence flag.
    // Its payload rank must not become that Boolean's dependency rank.
    for dimensions in [vec![], vec![3], vec![3, 17]] {
        let payload = real_shape(dimensions);
        let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
        let table = SolvePureCallTable::construct(profile(), |table| {
            let child = add_passthrough_owner(table, identity(950), &boolean, span(950))?;
            table.add_owner(
                identity(951),
                vec![payload.clone(), payload.clone()],
                vec![SolvePureCallOutput::result(boolean.clone())],
                span(951),
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span(952))?;
                    let assigned = builder.present_assigned_state(value, span(953))?;
                    let present = builder.assigned_state_is_present(assigned, span(954))?;
                    let result = builder.call(child, &[present], span(955))?;
                    builder.store(outputs[0], result[0], span(956))
                },
            )?;
            Ok(())
        })
        .expect("a scalar presence predicate has a valid scalar call interface");
        for checked in [
            table.clone(),
            serde_json::from_value(serde_json::to_value(&table).unwrap()).unwrap(),
        ] {
            let coordinates = output_coordinates(checked.owners()[1].call_site(), false);
            assert_eq!(
                coordinates,
                vec![(0..payload.scalar_count() as usize).collect()],
                "presence must conservatively depend on the used payload only"
            );
        }
    }
}

#[test]
fn selected_presence_forwarded_to_a_scalar_call_keeps_only_selected_coordinates() {
    for slice in [false, true] {
        let table = selected_presence_table(slice);
        for checked in [
            table.clone(),
            serde_json::from_value(serde_json::to_value(&table).unwrap()).unwrap(),
        ] {
            let expected = if slice { vec![19, 20, 21] } else { vec![19] };
            assert_eq!(
                output_coordinates(checked.owners()[1].call_site(), false),
                vec![expected.into_iter().collect()],
                "presence must not widen a selection or include the unused input"
            );
        }
    }
}

fn selected_presence_table(slice: bool) -> SolvePureCallTable {
    let payload = real_shape(vec![3, 17]);
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    SolvePureCallTable::construct(profile(), |table| {
        let child = add_passthrough_owner(table, identity(960), &boolean, span(960))?;
        table.add_owner(
            identity(961),
            vec![payload.clone(), payload],
            vec![SolvePureCallOutput::result(boolean.clone())],
            span(961),
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], span(962))?;
                let selected = if slice {
                    builder.project_slice(value, vec![1, 2], vec![1, 3], span(963))?
                } else {
                    builder.project_element(value, vec![1, 2], span(963))?
                };
                let assigned = builder.present_assigned_state(selected, span(964))?;
                let present = builder.assigned_state_is_present(assigned, span(965))?;
                let result = builder.call(child, &[present], span(966))?;
                builder.store(outputs[0], result[0], span(967))
            },
        )?;
        Ok(())
    })
    .expect("selected presence has a scalar call interface")
}

fn output_coordinates(site: SolvePureCallSite, directional: bool) -> Vec<BTreeSet<usize>> {
    use crate::{LinearOp, StructuralPattern, TensorInputKind};
    let inputs = if directional {
        site.directional().unwrap().inputs()
    } else {
        site.inputs()
    };
    let mut count = 0;
    let starts = inputs
        .iter()
        .map(|input| {
            let start = count;
            count += input.scalar_count();
            start
        })
        .collect::<Vec<_>>()
        .into_boxed_slice();
    let (call, output_count) = if directional {
        let site = site.directional().unwrap().clone();
        let output_count = site.output_scalar_count().unwrap();
        (
            LinearOp::PureCallDirectional {
                dst_start: count,
                input_starts: starts,
                site,
            },
            output_count,
        )
    } else {
        let output_count = site.output_scalar_count().unwrap();
        (
            LinearOp::PureCall {
                dst_start: count,
                input_starts: starts,
                site,
            },
            output_count,
        )
    };
    StructuralPattern::derive_output_y_dependencies(
        &[
            LinearOp::TensorLoad {
                dst_start: 0,
                input: TensorInputKind::Y,
                input_start: 0,
                count: count as usize,
                seed_start: None,
                lanes: 1,
            },
            call,
            LinearOp::StoreOutputRange {
                start: count,
                count: output_count,
                stride: 1,
            },
        ],
        Some(span(0)),
    )
    .unwrap()
}

fn real_shape(dimensions: Vec<u32>) -> SolveValueType {
    if dimensions.is_empty() {
        SolveValueType::scalar(SolveScalarType::real(profile()))
    } else {
        SolveValueType::tensor(SolveScalarType::real(profile()), dimensions).unwrap()
    }
}

fn input_leaves(outputs: &[Box<[crate::SolveCallDependency]>]) -> Vec<Box<[usize]>> {
    outputs
        .iter()
        .map(|dependencies| {
            dependencies
                .iter()
                .flat_map(crate::SolveCallDependency::inputs)
                .collect::<std::collections::BTreeSet<_>>()
                .into_iter()
                .collect()
        })
        .collect()
}

pub(super) fn separated_outputs(width: u32) -> SolvePureCallTable {
    let vector = SolveValueType::tensor(SolveScalarType::real(profile()), vec![width]).unwrap();
    let inputs = vec![vector.clone(), vector.clone()];
    let outputs = vec![
        SolvePureCallOutput::result(vector.clone()),
        SolvePureCallOutput::result(vector),
        SolvePureCallOutput::assertion_predicate(),
    ];
    SolvePureCallTable::construct(profile(), |table| {
        let inner = table.add_owner(
            identity(1),
            inputs.clone(),
            outputs.clone(),
            span(0),
            |builder, inputs, outputs| {
                let first = builder.load(inputs[0], span(1))?;
                let second = builder.load(inputs[1], span(2))?;
                let safe = builder.constant(SolveValue::boolean(true), span(3))?;
                builder.store(outputs[0], first, span(4))?;
                builder.store(outputs[1], second, span(5))?;
                builder.store(outputs[2], safe, span(6))
            },
        )?;
        table.add_owner(
            identity(2),
            inputs,
            outputs,
            span(7),
            |builder, inputs, outputs| {
                let first = builder.load(inputs[0], span(8))?;
                let second = builder.load(inputs[1], span(9))?;
                let values = builder.call(inner, &[second, first], span(10))?;
                for (&output, &value) in outputs.iter().zip(&values) {
                    builder.store(output, value, span(11))?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn issued_call_sites_share_immutable_owner_interfaces() {
    let table = separated_outputs(32);
    let owner = &table.owners()[1];
    let first = owner.call_site();
    for site in [owner.call_site(), first.clone()] {
        assert!(table.matches_site(&site));
        assert!(std::ptr::eq(owner.inputs(), site.inputs()));
        assert!(std::ptr::eq(owner.outputs(), site.outputs()));
        assert!(std::ptr::eq(
            first.output_dependencies(),
            site.output_dependencies(),
        ));
        let directional_owner = owner.directional().unwrap();
        let directional_site = site.directional().unwrap();
        assert!(table.matches_directional_site(directional_site));
        assert!(std::ptr::eq(
            directional_owner.inputs(),
            directional_site.inputs(),
        ));
        assert!(std::ptr::eq(
            directional_owner.outputs(),
            directional_site.outputs(),
        ));
        assert!(std::ptr::eq(
            first.directional().unwrap().output_dependencies(),
            directional_site.output_dependencies(),
        ));
    }
}

#[test]
fn nested_vector_copy_has_no_cross_component_dependencies() {
    use crate::{LinearOp, StructuralPattern, TensorInputKind};
    let table = separated_outputs(3);
    let site = table.owners()[1].call_site();
    let program = vec![
        LinearOp::TensorLoad {
            dst_start: 0,
            input: TensorInputKind::Y,
            input_start: 0,
            count: 6,
            seed_start: None,
            lanes: 1,
        },
        LinearOp::PureCall {
            dst_start: 6,
            input_starts: vec![0, 3].into_boxed_slice(),
            site,
        },
        LinearOp::StoreOutputRange {
            start: 6,
            count: 7,
            stride: 1,
        },
    ];
    let actual = StructuralPattern::derive_output_y_dependencies(&program, Some(span(0))).unwrap();
    let expected = [Some(3), Some(4), Some(5), Some(0), Some(1), Some(2), None]
        .into_iter()
        .map(|index| index.into_iter().collect())
        .collect::<Vec<_>>();
    assert_eq!(actual, expected);
}

#[test]
fn vector_copy_directional_outputs_preserve_each_primal_and_tangent_coordinate() {
    let table = separated_outputs(3);
    let actual = output_coordinates(table.owners()[1].call_site(), true);
    let expected = (6..12)
        .chain(0..6)
        .map(|index| BTreeSet::from([index]))
        .chain(std::iter::once(BTreeSet::new()))
        .collect::<Vec<_>>();
    assert_eq!(actual, expected);
}

#[test]
fn matrix_product_dependencies_follow_rows_columns_and_the_inner_axis() {
    for (lhs, rhs, output, expected) in [
        (vec![2], vec![2], vec![], vec![vec![0, 1, 2, 3]]),
        (
            vec![2, 2],
            vec![2],
            vec![2],
            vec![vec![0, 1, 4, 5], vec![2, 3, 4, 5]],
        ),
        (
            vec![2],
            vec![2, 2],
            vec![2],
            vec![vec![0, 1, 2, 4], vec![0, 1, 3, 5]],
        ),
        (
            vec![2, 2],
            vec![2, 3],
            vec![2, 3],
            vec![
                vec![0, 1, 4, 7],
                vec![0, 1, 5, 8],
                vec![0, 1, 6, 9],
                vec![2, 3, 4, 7],
                vec![2, 3, 5, 8],
                vec![2, 3, 6, 9],
            ],
        ),
    ] {
        let table = SolvePureCallTable::construct(profile(), |table| {
            table.add_owner(
                identity(1),
                vec![real_shape(lhs), real_shape(rhs)],
                vec![SolvePureCallOutput::result(real_shape(output))],
                span(0),
                |builder, inputs, outputs| {
                    let lhs = builder.load(inputs[0], span(1))?;
                    let rhs = builder.load(inputs[1], span(2))?;
                    let result = builder.matrix_multiply(lhs, rhs, span(3))?;
                    builder.store(outputs[0], result, span(4))
                },
            )?;
            Ok(())
        })
        .unwrap();
        assert_eq!(
            output_coordinates(table.owners()[0].call_site(), false),
            expected
                .into_iter()
                .map(|indices| indices.into_iter().collect())
                .collect::<Vec<_>>()
        );
    }
}

#[test]
fn transpose_slice_and_nested_call_maps_compose_without_expanding_tensors() {
    let table = SolvePureCallTable::construct(profile(), |table| {
        let inner = table.add_owner(
            identity(1),
            vec![real_shape(vec![3, 2])],
            vec![SolvePureCallOutput::result(real_shape(vec![2, 3]))],
            span(0),
            |builder, inputs, outputs| {
                let input = builder.load(inputs[0], span(1))?;
                let transposed = builder.transpose(input, span(2))?;
                builder.store(outputs[0], transposed, span(3))
            },
        )?;
        table.add_owner(
            identity(2),
            vec![real_shape(vec![2, 3])],
            vec![SolvePureCallOutput::result(real_shape(vec![2, 2]))],
            span(4),
            |builder, inputs, outputs| {
                let input = builder.load(inputs[0], span(5))?;
                let transposed = builder.transpose(input, span(6))?;
                let results = builder.call(inner, &[transposed], span(7))?;
                let slice = builder.project_slice(results[0], vec![0, 1], vec![2, 2], span(8))?;
                builder.store(outputs[0], slice, span(9))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let site = table.owners()[1].call_site();
    assert_eq!(
        output_coordinates(site.clone(), false),
        [1, 2, 4, 5].map(|index| BTreeSet::from([index]))
    );
    assert_eq!(
        output_coordinates(site, true),
        [1, 2, 4, 5, 7, 8, 10, 11].map(|index| BTreeSet::from([index]))
    );
}

#[test]
fn nested_matrix_products_compose_both_contraction_domains() {
    let table = SolvePureCallTable::construct(profile(), |table| {
        let inner = table.add_owner(
            identity(1),
            vec![real_shape(vec![2, 2]), real_shape(vec![2, 2])],
            vec![SolvePureCallOutput::result(real_shape(vec![2, 2]))],
            span(0),
            |builder, inputs, outputs| {
                let lhs = builder.load(inputs[0], span(1))?;
                let rhs = builder.load(inputs[1], span(2))?;
                let result = builder.matrix_multiply(lhs, rhs, span(3))?;
                builder.store(outputs[0], result, span(4))
            },
        )?;
        table.add_owner(
            identity(2),
            vec![
                real_shape(vec![2, 3]),
                real_shape(vec![3, 2]),
                real_shape(vec![2, 2]),
            ],
            vec![SolvePureCallOutput::result(real_shape(vec![2, 2]))],
            span(5),
            |builder, inputs, outputs| {
                let a = builder.load(inputs[0], span(6))?;
                let b = builder.load(inputs[1], span(7))?;
                let c = builder.load(inputs[2], span(8))?;
                let ab = builder.matrix_multiply(a, b, span(9))?;
                let abc = builder.call(inner, &[ab, c], span(10))?;
                builder.store(outputs[0], abc[0], span(11))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let expected = (0..2)
        .flat_map(|row| {
            (0..2).map(move |column| {
                (row * 3..row * 3 + 3)
                    .chain(6..12)
                    .chain([12 + column, 14 + column])
                    .collect::<BTreeSet<_>>()
            })
        })
        .collect::<Vec<_>>();
    assert_eq!(
        output_coordinates(table.owners()[1].call_site(), false),
        expected
    );
}

#[test]
fn nested_outputs_substitute_only_their_primal_and_tangent_arguments() {
    let table = separated_outputs(3);
    let site = table.owners()[1].call_site();
    assert_eq!(
        input_leaves(site.output_dependencies()),
        &[
            vec![1].into_boxed_slice(),
            vec![0].into_boxed_slice(),
            Box::new([])
        ]
    );
    assert_eq!(
        input_leaves(site.directional().unwrap().output_dependencies()),
        &[
            vec![2].into_boxed_slice(),
            vec![3].into_boxed_slice(),
            vec![0].into_boxed_slice(),
            vec![1].into_boxed_slice(),
            Box::new([]),
        ]
    );
    let json = serde_json::to_value(&table).unwrap();
    assert!(json["owners"][0].get("dependencies").is_none());
    let replayed: SolvePureCallTable = serde_json::from_value(json).unwrap();
    assert_eq!(table, replayed);
    assert!(replayed.matches_site(&site));
}

#[test]
fn typed_leaf_dependency_metadata_does_not_scale_with_tensor_extent() {
    let small = separated_outputs(3);
    let large = separated_outputs(1_000_000);
    for (small, large) in small.owners().iter().zip(large.owners()) {
        let small = small.call_site();
        let large = large.call_site();
        assert_eq!(small.output_dependencies(), large.output_dependencies());
        assert_eq!(
            small.directional().unwrap().output_dependencies(),
            large.directional().unwrap().output_dependencies()
        );
    }
}

#[test]
fn replayed_owner_tables_derive_the_same_dependency_summaries_as_issued_ones() {
    let table = separated_outputs(3);
    let restored: SolvePureCallTable =
        serde_json::from_value(serde_json::to_value(&table).unwrap()).unwrap();
    let site = table.owners()[1].call_site();
    assert!(restored.matches_site(&site));
    assert!(restored.matches_directional_site(site.directional().unwrap()));
}

#[test]
fn conditional_output_keeps_condition_and_both_branch_dependencies() {
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let table = SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            vec![
                SolveValueType::scalar(SolveScalarType::Boolean),
                real.clone(),
                real.clone(),
            ],
            vec![SolvePureCallOutput::result(real.clone())],
            span(0),
            |builder, inputs, outputs| {
                let condition = builder.load(inputs[0], span(1))?;
                let a = builder.load(inputs[1], span(2))?;
                let b = builder.load(inputs[2], span(3))?;
                let selected = builder.conditional(
                    condition,
                    &[a, b],
                    vec![real],
                    span(4),
                    |branch, captures, outputs| {
                        let a = branch.load(captures[0], span(5))?;
                        branch.store(outputs[0], a, span(6))
                    },
                    |branch, captures, outputs| {
                        let b = branch.load(captures[1], span(7))?;
                        branch.store(outputs[0], b, span(8))
                    },
                )?;
                builder.store(outputs[0], selected[0], span(9))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let site = table.owners()[0].call_site();
    assert_eq!(
        input_leaves(site.output_dependencies()),
        &[vec![0, 1, 2].into_boxed_slice()]
    );
    let directional = input_leaves(site.directional().unwrap().output_dependencies());
    assert!(
        directional
            .iter()
            .all(|dependencies| dependencies.contains(&0))
    );
    assert!(directional[1].contains(&2) && directional[1].contains(&4));
}

#[test]
fn a_replaced_local_store_does_not_retain_the_old_value_dependency() {
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let table = SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            vec![real.clone(), real.clone()],
            vec![SolvePureCallOutput::result(real.clone())],
            span(0),
            |builder, inputs, outputs| {
                let local = builder.declare_slot(
                    real,
                    SolveStorageClass::MethodLocal,
                    SolveSlotAccess::ReadWrite,
                    span(1),
                )?;
                let old = builder.load(inputs[0], span(1))?;
                builder.store(local, old, span(2))?;
                let final_value = builder.load(inputs[1], span(3))?;
                builder.store(local, final_value, span(4))?;
                let value = builder.load(local, span(5))?;
                builder.store(outputs[0], value, span(6))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert_eq!(
        input_leaves(table.owners()[0].call_site().output_dependencies()),
        &[vec![1].into_boxed_slice()]
    );
}

/// `d[i] = (g[i + 2] - g[i]) / 2` over `i in 1:4`, written as one typed map.
fn stencil_map() -> SolvePureCallTable {
    let input = real_shape(vec![6]);
    let output = real_shape(vec![4]);
    SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            vec![input],
            vec![SolvePureCallOutput::result(output.clone())],
            span(0),
            |builder, inputs, outputs| {
                let g = builder.load(inputs[0], span(1))?;
                let domain = rumoca_core::StructuredIndexDomain {
                    binders: vec![rumoca_core::StructuredIndexBinder {
                        provenance: rumoca_core::IndexBinderProvenance::Generated,
                        id: 0,
                        display_name: "i".to_string(),
                        lower: 1,
                        upper: 4,
                        step: 1,
                    }],
                };
                let d = builder.map(
                    domain,
                    &[g],
                    real_shape(Vec::new()),
                    span(2),
                    |builder, captures, binders, output| {
                        let g = builder.load(captures[0], span(3))?;
                        let i = builder.load(binders[0], span(4))?;
                        let two = SolveValue::integer(profile(), 2).unwrap();
                        let two = builder.constant(two, span(5))?;
                        let ahead = builder.binary(SolveBinaryOperator::Add, i, two, span(6))?;
                        let high = builder.project_element_dynamic(g, &[ahead], span(7))?;
                        let low = builder.project_element_dynamic(g, &[i], span(8))?;
                        let difference =
                            builder.binary(SolveBinaryOperator::Subtract, high, low, span(9))?;
                        let half = builder.constant(SolveValue::real(profile(), 2.0), span(10))?;
                        let value = builder.binary(
                            SolveBinaryOperator::Divide,
                            difference,
                            half,
                            span(11),
                        )?;
                        builder.store(output, value, span(12))
                    },
                )?;
                builder.store(outputs[0], d, span(13))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// A map reads only the elements its body addresses, so each output depends
/// on its two stencil points, in the value and in the directional form.
#[test]
fn a_stencil_map_depends_on_exactly_its_points() {
    let table = stencil_map();
    let site = table.owners()[0].call_site();
    let expected = (0..4)
        .map(|i| BTreeSet::from([i, i + 2]))
        .collect::<Vec<_>>();
    assert_eq!(output_coordinates(site.clone(), false), expected);
    // Directional inputs are the value then its tangent; outputs likewise.
    let directional = output_coordinates(site, true);
    assert_eq!(&directional[..4], &expected[..]);
    for (i, tangent) in directional[4..].iter().enumerate() {
        assert_eq!(tangent, &BTreeSet::from([i, i + 2, i + 6, i + 8]));
    }
}

const WIDE_LEAVES: usize = 64;

/// One owner over `WIDE_LEAVES` scalar inputs: the first result sums every
/// input, the second copies the last.
fn wide_sum_table() -> SolvePureCallTable {
    let scalar = SolveValueType::scalar(SolveScalarType::real(profile()));
    SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            vec![scalar.clone(); WIDE_LEAVES],
            vec![
                SolvePureCallOutput::result(scalar.clone()),
                SolvePureCallOutput::result(scalar.clone()),
            ],
            span(0),
            |builder, inputs, outputs| {
                let mut sum = builder.load(inputs[0], span(1))?;
                for &input in &inputs[1..] {
                    let next = builder.load(input, span(2))?;
                    sum = builder.binary(SolveBinaryOperator::Add, sum, next, span(3))?;
                }
                let last = builder.load(inputs[WIDE_LEAVES - 1], span(4))?;
                builder.store(outputs[0], sum, span(5))?;
                builder.store(outputs[1], last, span(6))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn an_output_reading_every_leaf_of_a_wide_interface_summarizes_one_run() {
    let table = wide_sum_table();
    let site = table.owners()[0].call_site();
    let summaries = site.output_dependencies();
    assert_eq!(summaries[0].len(), 1);
    assert_eq!(summaries[0][0].inputs(), 0..WIDE_LEAVES);
    assert_eq!(summaries[1].len(), 1);
    assert_eq!(summaries[1][0].inputs(), WIDE_LEAVES - 1..WIDE_LEAVES);
}

#[test]
fn structural_dependencies_of_a_run_summary_cover_every_leaf_of_the_run() {
    let actual = output_coordinates(wide_sum_table().owners()[0].call_site(), false);
    assert_eq!(actual[0], (0..WIDE_LEAVES).collect::<BTreeSet<_>>());
    assert_eq!(actual[1], BTreeSet::from([WIDE_LEAVES - 1]));
}

/// An owner's facts are derived on first read and once. Building the table
/// and matching a site derive nothing. The caller's walk derives its callee
/// through the cell they share, and issues what an eager walk against the
/// whole table issues.
#[test]
fn facts_are_derived_on_first_read_and_match_an_eager_walk() {
    let table = separated_outputs(32);
    let [inner, outer] = table.owners() else {
        panic!("two owners");
    };
    let site = outer.call_site();
    assert!(table.matches_site(&site));
    assert!(!inner.facts.is_derived() && !outer.facts.is_derived());
    let summaries = site.output_dependencies();
    assert!(outer.facts.is_derived() && inner.facts.is_derived());
    assert!(std::ptr::eq(summaries, outer.facts.dependencies()));
    let eager = dependency::derive_with_execution(
        outer.body(),
        outer.inputs().len(),
        outer.outputs().len(),
        SolvePureCallTableView::primal(table.owners()),
    )
    .unwrap();
    assert_eq!(&*eager.dependencies, summaries);
    assert_eq!(eager.execution_reads.inputs(), site.execution_reads());
}

/// A walk that cannot finish is not refused: the owner's facts fall back to
/// the covering ones. Here the caller's callee is missing from the owners its
/// walk may read, so the walk fails as an overflowing composition would.
#[test]
fn a_walk_that_cannot_finish_falls_back_to_covering_facts() {
    let table = separated_outputs(32);
    let [_, outer] = table.owners() else {
        panic!("two owners");
    };
    let (inputs, outputs) = (outer.inputs().len(), outer.outputs().len());
    let body = std::sync::Arc::new(outer.body().clone());
    let facts = super::facts::CallFacts::deferred(body, inputs, outputs, &[]);
    let covering = dependency::Execution::covering(inputs, outputs);
    assert_eq!(facts.dependencies(), &*covering.dependencies);
    assert_eq!(facts.execution_reads(), &covering.execution_reads);
    assert_ne!(facts.dependencies(), outer.facts.dependencies());
}

#[test]
fn covering_facts_depend_on_every_input_and_read_them_all() {
    // The fallback for a walk that cannot finish: each output depends on the
    // whole run of inputs, and every input is an execution read.
    let covering = dependency::Execution::covering(3, 2);
    assert_eq!(covering.dependencies.len(), 2);
    for output in covering.dependencies.iter() {
        let [run] = &**output else {
            panic!("one whole-input run per output")
        };
        assert!(run.is_whole_input());
        assert_eq!(run.inputs(), 0..3);
    }
    assert_eq!(covering.execution_reads.inputs(), [0, 1, 2]);
    assert!(covering.execution_reads.has_obligations());
    let none = dependency::Execution::covering(0, 1);
    assert!(none.dependencies[0].is_empty());
    assert!(none.execution_reads.inputs().is_empty());
}
