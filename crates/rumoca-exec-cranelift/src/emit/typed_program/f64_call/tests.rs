use super::*;
use std::num::NonZeroU64;

fn profile() -> solve::SolveArithmeticProfile {
    solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    )
}
fn at() -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("borrowed_f64.mo"),
        1,
        2,
    )
}
fn real() -> solve::SolveValueType {
    solve::SolveValueType::scalar(solve::SolveScalarType::real(profile()))
}
fn identity(types: Vec<solve::SolveValueType>) -> solve::SolvePureCallTable {
    identity_with_profile(profile(), types)
}

fn identity_with_profile(
    arithmetic: solve::SolveArithmeticProfile,
    types: Vec<solve::SolveValueType>,
) -> solve::SolvePureCallTable {
    solve::SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            types.clone(),
            types
                .into_iter()
                .map(solve::SolvePureCallOutput::result)
                .collect(),
            at(),
            |b, inputs, outputs| {
                for (input, output) in inputs.iter().zip(outputs) {
                    let value = b.load(*input, at())?;
                    b.store(*output, value, at())?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn borrowed_f64_tensor_preserves_all_ieee_bits_and_input_lifetimes() {
    let tensor = solve::SolveValueType::tensor(real().element_type(), vec![2, 3]).unwrap();
    let table = identity(vec![tensor]);
    let mut call = CompiledF64Call::compile(&table, &table.owners()[0].call_site(), &[6]).unwrap();
    drop(table); // The prepared entry retains its source and executable owner.
    let bits = [
        0,
        (-0.0_f64).to_bits(),
        f64::INFINITY.to_bits(),
        f64::NEG_INFINITY.to_bits(),
        0x7ff8_1234_5678_9abc,
        1,
    ];
    let input = bits.map(f64::from_bits);
    let mut output = [42.0; 6];
    for _ in 0..2 {
        call.call(&[&input], &mut output).unwrap();
        assert_eq!(output.map(f64::to_bits), bits);
        assert_eq!(input.map(f64::to_bits), bits);
    }
}

#[test]
fn borrowed_f64_regions_cover_scalars_and_tensors_without_gathering() {
    let tensor = solve::SolveValueType::tensor(real().element_type(), vec![3]).unwrap();
    let table = identity(vec![real(), real(), real(), tensor, real()]);
    let mut call =
        CompiledF64Call::compile(&table, &table.owners()[0].call_site(), &[3, 0, 3, 1]).unwrap();
    let mut output = [0.0; 7];
    call.call(
        &[&[1.0, 2.0, 3.0], &[], &[4.0, 5.0, 6.0], &[7.0]],
        &mut output,
    )
    .unwrap();
    assert_eq!(output, [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0]);
    call.call(
        &[&[-1.0, -2.0, -3.0], &[], &[-4.0, -5.0, -6.0], &[-7.0]],
        &mut output,
    )
    .unwrap();
    assert_eq!(output, [-1.0, -2.0, -3.0, -4.0, -5.0, -6.0, -7.0]);
}

#[test]
fn borrowed_f64_bad_shapes_and_partitions_refuse_before_output() {
    let tensor = solve::SolveValueType::tensor(real().element_type(), vec![4]).unwrap();
    let table = identity(vec![tensor]);
    let site = table.owners()[0].call_site();
    for regions in [&[][..], &[2, 2], &[3], &[5], &[4, 1], &[usize::MAX]] {
        assert!(CompiledF64Call::compile(&table, &site, regions).is_err());
    }
    let mut call = CompiledF64Call::compile(&table, &site, &[4]).unwrap();
    let mut output = [73.0; 4];
    assert!(call.call(&[&[1.0, 2.0, 3.0]], &mut output).is_err());
    assert!(call.call(&[], &mut output).is_err());
    assert!(call.call(&[&[1.0; 4], &[]], &mut output).is_err());
    assert!(call.call(&[&[1.0; 4]], &mut output[..3]).is_err());
    assert_eq!(output, [73.0; 4]);
}

#[test]
fn borrowed_f64_empty_regions_and_zero_input_owner_are_well_defined() {
    assert_eq!(
        solve::SolveValueType::tensor(real().element_type(), vec![0]),
        Err(solve::SolveTypeConstructionError::ZeroTensorExtent),
    );
    let table = identity(vec![real()]);
    let mut call =
        CompiledF64Call::compile(&table, &table.owners()[0].call_site(), &[0, 1, 0]).unwrap();
    let mut scalar = [0.0];
    call.call(&[&[], &[7.0], &[]], &mut scalar).unwrap();
    assert_eq!(scalar, [7.0]);
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![],
            vec![solve::SolvePureCallOutput::result(real())],
            at(),
            |b, _, outputs| {
                let value = b.constant(solve::SolveValue::real(profile(), 7.0), at())?;
                b.store(outputs[0], value, at())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut call =
        CompiledF64Call::compile(&table, &table.owners()[0].call_site(), &[0, 0]).unwrap();
    let mut output = [0.0];
    call.call(&[&[], &[]], &mut output).unwrap();
    assert_eq!(output, [7.0]);
}

#[test]
fn borrowed_f64_mixed_types_and_foreign_interface_keep_typed_conversion() {
    let integer = solve::SolveValueType::scalar(solve::SolveScalarType::integer(profile()));
    let boolean = solve::SolveValueType::scalar(solve::SolveScalarType::Boolean);
    let narrow = solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary32,
        solve::SolveIntegerDomain::FULL,
    );
    let binary32 = solve::SolveValueType::scalar(solve::SolveScalarType::real(narrow));
    for ty in [integer, boolean] {
        let table = identity(vec![real(), ty]);
        let site = table.owners()[0].call_site();
        assert!(CompiledF64Call::compile(&table, &site, &[2]).is_err());
    }
    let narrow_table = identity_with_profile(narrow, vec![binary32]);
    assert!(
        CompiledF64Call::compile(&narrow_table, &narrow_table.owners()[0].call_site(), &[1],)
            .is_err()
    );
    let table = identity(vec![real()]);
    let foreign = identity(vec![real(), real()]);
    assert!(CompiledF64Call::compile(&table, &foreign.owners()[0].call_site(), &[1]).is_err());
    // The existing Integer scalar ABI still rejects inexact input and retains
    // the caller's output on error; direct-entry admission does not replace it.
    let table = identity(vec![solve::SolveValueType::scalar(
        solve::SolveScalarType::integer(profile()),
    )]);
    let code = crate::compile_pure_call_table(&table).unwrap();
    let site = table.owners()[0].call_site();
    let mut out = [17.0];
    assert!(
        code.call_scalar_payload(
            rumoca_eval_solve::PureCallInvocation::Primal(&site),
            &[0.5],
            &mut out,
            &mut Vec::new(),
            &mut Vec::new()
        )
        .is_err()
    );
    assert_eq!(out, [17.0]);
}

#[test]
fn borrowed_f64_fallible_owner_declines_and_old_call_keeps_output_on_fault() {
    let matrix = solve::SolveValueType::tensor(real().element_type(), vec![2, 2]).unwrap();
    let vector = solve::SolveValueType::tensor(real().element_type(), vec![2]).unwrap();
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![matrix, vector.clone()],
            vec![solve::SolvePureCallOutput::result(vector)],
            at(),
            |b, inputs, outputs| {
                let matrix = b.load(inputs[0], at())?;
                let rhs = b.load(inputs[1], at())?;
                let solution = b.linear_solve(matrix, rhs, at())?;
                b.store(outputs[0], solution, at())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let site = table.owners()[0].call_site();
    let error = CompiledF64Call::compile(&table, &site, &[4, 2])
        .err()
        .unwrap();
    assert!(error.to_string().contains("total single-frame"));
    let code = crate::compile_pure_call_table(&table).unwrap();
    let mut out = [17.0, 19.0];
    assert!(
        code.call_scalar_payload(
            rumoca_eval_solve::PureCallInvocation::Primal(&site),
            &[1.0, 2.0, 2.0, 4.0, 1.0, 1.0],
            &mut out,
            &mut Vec::new(),
            &mut Vec::new()
        )
        .is_err()
    );
    assert_eq!(out, [17.0, 19.0]);
}

fn checked_log_after_store() -> solve::SolvePureCallTable {
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![real()],
            vec![solve::SolvePureCallOutput::result(real())],
            at(),
            |b, inputs, outputs| {
                let value = b.load(inputs[0], at())?;
                b.check_finite(
                    value,
                    solve::SolveFiniteCheck::Input { coordinate: 0 },
                    at(),
                )?;
                b.store(outputs[0], value, at())?;
                let log = b.unary(solve::SolveUnaryOperator::Log, value, at())?;
                b.check_finite(
                    log,
                    solve::SolveFiniteCheck::Primal {
                        program: 4,
                        operation: 7,
                    },
                    at(),
                )
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn checked_f64_late_domain_failure_does_not_publish_and_keeps_source_alive() {
    let table = checked_log_after_store();
    let site = table.owners()[0].call_site();
    assert!(CompiledF64Call::compile(&table, &site, &[1]).is_err());
    let mut call = CompiledCheckedF64Call::compile(&table, &site, &[1]).unwrap();
    drop(table);
    let sentinel = f64::from_bits(0x7ff8_1234_5678_9876);
    let mut output = [sentinel];
    let error = call.call(&[&[-1.0]], &mut output).unwrap_err();
    assert!(
        matches!(error, CompileError::NonFinite { check: solve::SolveFiniteCheck::Primal { program: 4, operation: 7 }, element: 0, span: Some(span) } if span == at())
    );
    assert_eq!(output[0].to_bits(), sentinel.to_bits());
    call.call(&[&[2.0]], &mut output).unwrap();
    assert_eq!(output, [2.0]);
    assert!(call.call(&[&[1.0, 2.0]], &mut output).is_err());
    assert_eq!(output, [2.0]);
}

#[test]
fn checked_f64_tensor_guard_reports_first_element_and_commits_whole_values() {
    let tensor = solve::SolveValueType::tensor(real().element_type(), vec![2, 2]).unwrap();
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![tensor.clone()],
            vec![solve::SolvePureCallOutput::result(tensor)],
            at(),
            |b, inputs, outputs| {
                let value = b.load(inputs[0], at())?;
                b.store(outputs[0], value, at())?;
                b.check_finite(value, solve::SolveFiniteCheck::Derivative, at())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut call =
        CompiledCheckedF64Call::compile(&table, &table.owners()[0].call_site(), &[4]).unwrap();
    let mut output = [11.0, -0.0, 13.0, 14.0];
    let bits = output.map(f64::to_bits);
    let error = call
        .call(&[&[1.0, 2.0, f64::NAN, f64::INFINITY]], &mut output)
        .unwrap_err();
    assert!(matches!(
        error,
        CompileError::NonFinite {
            check: solve::SolveFiniteCheck::Derivative,
            element: 2,
            ..
        }
    ));
    assert_eq!(output.map(f64::to_bits), bits);
    call.call(&[&[-0.0, 5.0, 6.0, 7.0]], &mut output).unwrap();
    assert_eq!(
        output.map(f64::to_bits),
        [-0.0_f64, 5.0, 6.0, 7.0].map(f64::to_bits)
    );
}

#[test]
fn checked_f64_scalar_tape_reuse_preserves_guards_and_new_call_values() {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![real(), real()],
            vec![solve::SolvePureCallOutput::result(real())],
            at(),
            |b, inputs, outputs| {
                let x = b.load(inputs[0], at())?;
                let y = b.load(inputs[1], at())?;
                let product = b.binary(solve::SolveBinaryOperator::Multiply, x, y, at())?;
                b.check_finite(
                    product,
                    solve::SolveFiniteCheck::Primal {
                        program: 0,
                        operation: 2,
                    },
                    at(),
                )?;
                let sum = b.binary(solve::SolveBinaryOperator::Add, product, x, at())?;
                b.check_finite(
                    sum,
                    solve::SolveFiniteCheck::Primal {
                        program: 0,
                        operation: 4,
                    },
                    at(),
                )?;
                let shifted = b.binary(solve::SolveBinaryOperator::Subtract, sum, y, at())?;
                b.check_finite(
                    shifted,
                    solve::SolveFiniteCheck::Primal {
                        program: 0,
                        operation: 6,
                    },
                    at(),
                )?;
                let result = b.binary(solve::SolveBinaryOperator::Multiply, shifted, x, at())?;
                b.store(outputs[0], result, at())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut call =
        CompiledCheckedF64Call::compile(&table, &table.owners()[0].call_site(), &[2]).unwrap();
    let mut output = [42.0_f64];
    for input in [
        [2.0, 3.0],
        [-5.0, 4.0],
        [-0.0, 0.0],
        [f64::MAX, 2.0],
        [7.0, -2.0],
    ] {
        let before = output[0].to_bits();
        let result = call.call(&[&input], &mut output);
        let product = input[0] * input[1];
        if product.is_finite() {
            result.unwrap();
            assert_eq!(
                output[0].to_bits(),
                (((product + input[0]) - input[1]) * input[0]).to_bits()
            );
        } else {
            assert!(matches!(
                result,
                Err(CompileError::NonFinite {
                    check: solve::SolveFiniteCheck::Primal {
                        program: 0,
                        operation: 2
                    },
                    element: 0,
                    ..
                })
            ));
            assert_eq!(output[0].to_bits(), before);
        }
    }
}

fn check_scalar_forwarding_aggregate_boundary(construct: bool) {
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![real(), real()],
            vec![solve::SolvePureCallOutput::result(real())],
            at(),
            |b, inputs, outputs| {
                let x = b.load(inputs[0], at())?;
                let y = b.load(inputs[1], at())?;
                let dead_sum = b.binary(solve::SolveBinaryOperator::Add, x, y, at())?;
                let dead_product = b.binary(solve::SolveBinaryOperator::Multiply, x, y, at())?;
                b.check_finite(dead_sum, solve::SolveFiniteCheck::Derivative, at())?;
                b.check_finite(dead_product, solve::SolveFiniteCheck::Derivative, at())?;
                // The dead scalar cells can be reused by the aggregate and
                // projection. Neither write may leave a forwarded old value.
                let aggregate = if construct {
                    b.construct_aggregate(&[x], vec![1], at())?
                } else {
                    b.fill(x, vec![1], at())?
                };
                let selected = b.project_element(aggregate, vec![0], at())?;
                let result = b.binary(solve::SolveBinaryOperator::Add, selected, y, at())?;
                b.store(outputs[0], result, at())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut call =
        CompiledCheckedF64Call::compile(&table, &table.owners()[0].call_site(), &[2]).unwrap();
    let mut output = [0.0_f64];
    for input in [[2.0, 3.0], [-7.0, 4.0], [5.0, -3.0]] {
        call.call(&[&input], &mut output).unwrap();
        assert_eq!(output[0].to_bits(), (input[0] + input[1]).to_bits());
    }
}

#[test]
fn checked_f64_scalar_forwarding_ends_at_aggregate_and_projection() {
    for construct in [false, true] {
        check_scalar_forwarding_aggregate_boundary(construct);
    }
}

#[test]
fn checked_f64_large_aggregate_guard_preserves_first_fault_and_publication() {
    let tensor = solve::SolveValueType::tensor(real().element_type(), vec![20]).unwrap();
    let table = solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![tensor.clone()],
            vec![solve::SolvePureCallOutput::result(tensor)],
            at(),
            |b, inputs, outputs| {
                let value = b.load(inputs[0], at())?;
                b.store(outputs[0], value, at())?;
                b.check_finite(value, solve::SolveFiniteCheck::Derivative, at())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let mut call =
        CompiledCheckedF64Call::compile(&table, &table.owners()[0].call_site(), &[20]).unwrap();
    let mut input = [1.0_f64; 20];
    input[17] = f64::NAN;
    input[19] = f64::INFINITY;
    let sentinel = f64::from_bits(0x7ff8_1234_5678_9abc);
    let mut output = [sentinel; 20];
    assert!(matches!(
        call.call(&[&input], &mut output),
        Err(CompileError::NonFinite { element: 17, .. })
    ));
    assert_eq!(output.map(f64::to_bits), [sentinel.to_bits(); 20]);
    input[17] = -0.0;
    input[19] = 2.0;
    call.call(&[&input], &mut output).unwrap();
    assert_eq!(output.map(f64::to_bits), input.map(f64::to_bits));
}

fn updated_table(dynamic_cell: bool) -> solve::SolvePureCallTable {
    let grid = solve::SolveValueType::tensor(real().element_type(), vec![8, 4]).unwrap();
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![real()],
            vec![
                solve::SolvePureCallOutput::result(grid),
                solve::SolvePureCallOutput::result(real()),
            ],
            at(),
            |b, inputs, outputs| {
                let input = b.load(inputs[0], at())?;
                let shared = b.constant(solve::SolveValue::real(profile(), -0.0), at())?;
                let small =
                    b.constant(solve::SolveValue::real(profile(), f64::from_bits(1)), at())?;
                let last = if dynamic_cell { input } else { small };
                let row = b.construct_aggregate(&[shared, small, shared, last], vec![4], at())?;
                let grid = b.construct_aggregate(&[row; 8], vec![8, 4], at())?;
                let one = b.constant(solve::SolveValue::integer(profile(), 1).unwrap(), at())?;
                let updated = b.update_element(grid, input, &[one, one], at())?;
                b.store(outputs[0], updated, at())?;
                b.store(outputs[1], shared, at())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn literal_tables_keep_private_storage_and_shared_scalar_readers() {
    for dynamic in [false, true] {
        let table = updated_table(dynamic);
        let (mut call, report) = crate::record_expansion_report(|| {
            CompiledCheckedF64Call::compile(&table, &table.owners()[0].call_site(), &[1]).unwrap()
        });
        drop(table);
        assert!(report.complete);
        let copied = report
            .entries
            .iter()
            .any(|entry| entry.path == "literal-table");
        assert_eq!(copied, !dynamic);
        for input in [11.0_f64, -8.0] {
            let mut output = [42.0_f64; 33];
            call.call(&[&[input]], &mut output).unwrap();
            let small = f64::from_bits(1);
            let last = if dynamic { input } else { small };
            let mut expected = [-0.0, small, -0.0, last].repeat(8);
            expected[0] = input;
            expected.push(-0.0);
            for (value, expected) in output.into_iter().zip(expected) {
                assert_eq!(value.to_bits(), expected.to_bits());
            }
        }
    }
}

fn reordered_rows(width: u32) -> solve::SolvePureCallTable {
    let row = solve::SolveValueType::tensor(real().element_type(), vec![width]).unwrap();
    let grid = solve::SolveValueType::tensor(real().element_type(), vec![3, width]).unwrap();
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![row.clone(), row],
            vec![solve::SolvePureCallOutput::result(grid)],
            at(),
            |b, inputs, outputs| {
                let a = b.load(inputs[0], at())?;
                let b_row = b.load(inputs[1], at())?;
                let rows = b.construct_aggregate(&[b_row, a, b_row], vec![3, width], at())?;
                b.store(outputs[0], rows, at())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn dynamic_aggregate_copies_checked_segments_bit_for_bit() {
    for width in [1, 7, 16, 17, 64] {
        let table = reordered_rows(width);
        let width = width as usize;
        let (mut call, report) = crate::record_expansion_report(|| {
            CompiledF64Call::compile(&table, &table.owners()[0].call_site(), &[width, width])
                .unwrap()
        });
        let a: Vec<_> = (0..width).map(|i| -(i as f64)).collect();
        let b: Vec<_> = (0..width)
            .map(|i| f64::from_bits(0x7ff8_0000_0000_0100 + i as u64))
            .collect();
        let mut output = vec![0.0; 3 * width];
        for (left, right) in [(&a, &b), (&b, &a)] {
            call.call(&[left, right], &mut output).unwrap();
            for (actual, expected) in output.chunks_exact(width).zip([right, left, right]) {
                assert!(
                    actual
                        .iter()
                        .zip(expected)
                        .all(|(x, y)| x.to_bits() == y.to_bits())
                );
            }
        }
        assert!(report.complete);
        let assembly = report
            .entries
            .iter()
            .find(|entry| entry.kind == "ConstructAggregate")
            .unwrap();
        // Short segments need at most a load and a store for each cell.
        // Longer segments are block moves, independent of their width.
        assert!(
            assembly.instructions <= 2 * assembly.elements,
            "{assembly:?}"
        );
    }
}

fn window_table(columns: u32) -> solve::SolvePureCallTable {
    use solve::ProgramTensorViewAxis as Axis;
    let grid = solve::SolveValueType::tensor(real().element_type(), vec![2, 4, 10]).unwrap();
    let part = solve::SolveValueType::tensor(real().element_type(), vec![2, columns]).unwrap();
    solve::SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            solve::SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![grid.clone(), real(), real(), part.clone()],
            vec![
                solve::SolvePureCallOutput::result(part),
                solve::SolvePureCallOutput::result(grid),
            ],
            at(),
            |b, inputs, outputs| {
                let tensor = b.load(inputs[0], at())?;
                let plane = b.load(inputs[1], at())?;
                let start = b.load(inputs[2], at())?;
                let data = b.load(inputs[3], at())?;
                let convert = solve::SolveConversionOperator::RealToIntegerTowardZero;
                let axes = [
                    Axis::Index(b.convert(convert, plane, at())?),
                    Axis::Window {
                        start: b.convert(convert, start, at())?,
                        extent: 2,
                    },
                    Axis::Span {
                        origin: 10 - columns,
                        extent: columns,
                    },
                ];
                let view = b.project_view(tensor, &axes, at())?;
                b.store(outputs[0], view, at())?;
                let updated = b.update_view(tensor, data, &axes, at())?;
                b.store(outputs[1], updated, at())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn dynamic_views_copy_only_the_checked_cells_and_fail_atomically() {
    let original: Vec<_> = (0..80).map(f64::from).collect();
    for columns in [1_usize, 7, 10] {
        let table = window_table(columns as u32);
        let (mut call, report) = crate::record_expansion_report(|| {
            CompiledCheckedF64Call::compile(
                &table,
                &table.owners()[0].call_site(),
                &[80, 2, 2 * columns],
            )
            .unwrap()
        });
        assert!(report.complete);
        for kind in ["ProjectView", "UpdateView"] {
            let entry = report.entries.iter().find(|e| e.kind == kind).unwrap();
            assert_eq!(entry.path == "contiguous-view", columns == 10);
        }
        let data: Vec<_> = (0..2 * columns).map(|i| -100.0 - i as f64).collect();
        let mut output = vec![42.0; 80 + data.len()];
        for point in [[2., 3.], [1., 1.], [0., 3.], [2., 4.], [-1., 1.], [1., 2.]] {
            let before = output.clone();
            let result = call.call(&[&original, &point, &data], &mut output);
            if point[0] < 1.0 || point[1] > 3.0 {
                assert!(matches!(
                    result,
                    Err(CompileError::SourceOperation {
                        kind: crate::NativeSourceFault::TensorIndex,
                        ..
                    })
                ));
                assert_eq!(output, before);
                continue;
            }
            result.unwrap();
            let start = 40 * (point[0] as usize - 1) + 10 * point[1] as usize - columns;
            let mut expected = original.clone();
            for row in 0..2 {
                let source = start + row * 10;
                let cells = source..source + columns;
                let packed = row * columns..(row + 1) * columns;
                assert_eq!(output[packed.clone()], original[cells.clone()]);
                expected[cells].copy_from_slice(&data[packed]);
            }
            assert_eq!(output[data.len()..], expected);
        }
    }
}
