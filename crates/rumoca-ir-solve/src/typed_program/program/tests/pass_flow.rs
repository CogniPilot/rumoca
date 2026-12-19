use super::*;
use crate::{IndependentPasses, LaneExactness, SolveIndexForm, index_forms};

fn real(arithmetic: SolveArithmeticProfile) -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(arithmetic))
}

fn domain(binders: &[(&str, i64, i64)]) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: binders
            .iter()
            .enumerate()
            .map(|(id, (name, lower, upper))| StructuredIndexBinder {
                provenance: rumoca_core::IndexBinderProvenance::Generated,
                id,
                display_name: (*name).to_string(),
                lower: *lower,
                upper: *upper,
                step: 1,
            })
            .collect(),
    }
}

fn fold_index(program: &TypedProgram) -> usize {
    program
        .operations()
        .iter()
        .position(|operation| matches!(operation.operation(), SolveOperation::Fold { .. }))
        .unwrap()
}

fn passes_of_fold(program: &TypedProgram) -> Option<IndependentPasses> {
    program.independent_passes(fold_index(program))
}

/// A fold over `binders` carrying a real array of `dimensions`, whose pass
/// body is `body(region, array, source, binders)` returning the array stored
/// back. `source` is a captured real array of the same extent.
fn array_fold(
    binders: &[(&str, i64, i64)],
    dimensions: Vec<u32>,
    body: impl for<'r> FnOnce(
        &mut TypedProgramBuilder<'r>,
        ProgramRegister<'r>,
        ProgramRegister<'r>,
        &[ProgramRegister<'r>],
    ) -> Result<ProgramRegister<'r>, SolveProgramConstructionError>,
) -> TypedProgram {
    let arithmetic = profile();
    let array =
        SolveValueType::tensor(SolveScalarType::real(arithmetic), dimensions.clone()).unwrap();
    TypedProgram::construct(arithmetic, |builder| {
        let source_slot = builder.declare_slot(
            array.clone(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let source = builder.load(source_slot, span(1))?;
        let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span(2))?;
        let initial = builder.fill(zero, dimensions.clone(), span(3))?;
        builder.fold(
            domain(binders),
            &[initial],
            &[source],
            span(4),
            |region, carried, captures, binder_slots, outputs| {
                let array = region.load(carried[0], span(5))?;
                let source = region.load(captures[0], span(6))?;
                let binders = binder_slots
                    .iter()
                    .map(|slot| region.load(*slot, span(7)))
                    .collect::<Result<Vec<_>, _>>()?;
                let next = body(region, array, source, &binders)?;
                region.store(outputs[0], next, span(8))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn a_dense_image_pass_over_disjoint_output_slices_is_independent_and_lane_exact() {
    // gray[row, column] := (source[row, column] + source[row, column]) / 3
    let arithmetic = profile();
    let program = array_fold(
        &[("row", 1, 4), ("column", 1, 8)],
        vec![4, 8],
        |region, gray, source, at| {
            let pixel = region.project_element_dynamic(source, at, span(11))?;
            let sum = region.binary(SolveBinaryOperator::Add, pixel, pixel, span(12))?;
            let three = region.constant(SolveValue::real(arithmetic, 3.0), span(13))?;
            let mean = region.binary(SolveBinaryOperator::Divide, sum, three, span(14))?;
            region.update_element(gray, mean, at, span(15))
        },
    );
    let passes = passes_of_fold(&program).expect("disjoint binder-indexed writes are independent");
    assert_eq!(passes.exactness(), LaneExactness::Exact);
    assert!(passes.admits_lanes());
}

#[test]
fn a_loop_carrying_a_running_sum_is_not_independent() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span(0))?;
        builder.fold(
            domain(&[("i", 1, 4)]),
            &[zero],
            &[],
            span(1),
            |region, carried, _, binders, outputs| {
                let sum = region.load(carried[0], span(2))?;
                let index = region.load(binders[0], span(3))?;
                let step =
                    region.convert(SolveConversionOperator::IntegerToReal, index, span(4))?;
                let next = region.binary(SolveBinaryOperator::Add, sum, step, span(5))?;
                region.store(outputs[0], next, span(6))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert_eq!(passes_of_fold(&program), None);
}

#[test]
fn a_loop_reading_the_element_before_the_one_it_writes_is_not_independent() {
    // y[i] := y[i - 1] + source[i]
    let arithmetic = profile();
    let program = array_fold(&[("i", 2, 8)], vec![8], |region, y, source, at| {
        let one = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(10))?;
        let before = region.binary(SolveBinaryOperator::Subtract, at[0], one, span(11))?;
        let previous = region.project_element_dynamic(y, &[before], span(12))?;
        let own = region.project_element_dynamic(source, at, span(13))?;
        let sum = region.binary(SolveBinaryOperator::Add, previous, own, span(14))?;
        region.update_element(y, sum, at, span(15))
    });
    assert_eq!(passes_of_fold(&program), None);
}

#[test]
fn a_loop_reading_the_element_it_writes_is_independent() {
    // y[i] := y[i] + source[i]
    let program = array_fold(&[("i", 1, 8)], vec![8], |region, y, source, at| {
        let old = region.project_element_dynamic(y, at, span(11))?;
        let own = region.project_element_dynamic(source, at, span(12))?;
        let sum = region.binary(SolveBinaryOperator::Add, old, own, span(13))?;
        region.update_element(y, sum, at, span(14))
    });
    assert!(passes_of_fold(&program).is_some());
}

#[test]
fn a_pass_can_read_another_row_at_its_own_binder() {
    // The second axis ties any collision to one column pass, regardless
    // of which row is selected for the read.
    let arithmetic = profile();
    let program = array_fold(&[("column", 1, 2)], vec![2, 2], |region, y, _, at| {
        let write_row = region.constant(SolveValue::integer(arithmetic, 2).unwrap(), span(11))?;
        let value = region.project_element_dynamic(y, &[at[0], at[0]], span(12))?;
        region.update_element(y, value, &[write_row, at[0]], span(13))
    });
    assert!(passes_of_fold(&program).unwrap().admits_lanes());
}

#[test]
fn index_intervals_separate_a_read_from_every_write() {
    // Read the cell at column 1, then update columns 2 to 8. Moving the
    // lower bound back to 1 introduces a cross-pass dependence.
    for (start, independent) in [(2, true), (1, false)] {
        let program = array_fold(&[("column", start, 8)], vec![8], |region, y, _, at| {
            let value = region.project_element(y, vec![0], span(10))?;
            region.update_element(y, value, at, span(11))
        });
        assert_eq!(
            passes_of_fold(&program).is_some_and(|p| p.admits_lanes()),
            independent
        );
    }
}

#[test]
fn two_writes_per_pass_must_be_pass_local_to_each_other() {
    let arithmetic = profile();
    for (row, independent) in [(2, true), (1, false)] {
        let program = array_fold(&[("column", 1, 7)], vec![2, 8], |region, y, source, at| {
            let first_row =
                region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(10))?;
            let second_row =
                region.constant(SolveValue::integer(arithmetic, row).unwrap(), span(11))?;
            let next = region.binary(SolveBinaryOperator::Add, at[0], first_row, span(12))?;
            let value = region.project_element_dynamic(source, &[first_row, at[0]], span(13))?;
            let y = region.update_element(y, value, &[first_row, at[0]], span(14))?;
            region.update_element(y, value, &[second_row, next], span(15))
        });
        assert_eq!(
            passes_of_fold(&program).is_some_and(|p| p.admits_lanes()),
            independent
        );
    }
}

#[test]
fn a_write_at_an_offset_of_the_binder_is_disjoint_but_a_shared_element_is_not() {
    let arithmetic = profile();
    // y[i + 1] := source[i] writes distinct elements.
    let shifted = array_fold(&[("i", 1, 7)], vec![8], |region, y, source, at| {
        let one = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(10))?;
        let next = region.binary(SolveBinaryOperator::Add, at[0], one, span(11))?;
        let own = region.project_element_dynamic(source, at, span(12))?;
        region.update_element(y, own, &[next], span(13))
    });
    assert!(passes_of_fold(&shifted).is_some());
    // y[1] := source[i] writes the same element on every pass.
    let shared = array_fold(&[("i", 1, 7)], vec![8], |region, y, source, at| {
        let first = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(10))?;
        let own = region.project_element_dynamic(source, at, span(12))?;
        region.update_element(y, own, &[first], span(13))
    });
    assert_eq!(passes_of_fold(&shared), None);
    // y[row] := source[row, column] over two binders writes a row once per column.
    let repeated = array_fold(
        &[("row", 1, 4), ("column", 1, 8)],
        vec![4, 8],
        |region, y, source, at| {
            let pixel = region.project_element_dynamic(source, at, span(12))?;
            let zero = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(13))?;
            region.update_element(y, pixel, &[at[0], zero], span(14))
        },
    );
    assert_eq!(passes_of_fold(&repeated), None);
}

#[test]
fn an_unproven_subscript_keeps_pass_order_and_a_proven_one_is_exact() {
    let arithmetic = profile();
    // The binder runs to 9 over an extent of 8: the read may fault.
    let past_the_end = array_fold(&[("i", 1, 9)], vec![8], |region, y, source, at| {
        let own = region.project_element_dynamic(source, &[at[0]], span(12))?;
        region.update_element(y, own, &[at[0]], span(13))
    });
    let passes = passes_of_fold(&past_the_end).expect("the writes are still disjoint");
    assert_eq!(passes.exactness(), LaneExactness::PassOrdered);
    assert!(!passes.admits_scalar_workers());
    let inside = array_fold(&[("i", 1, 8)], vec![8], |region, y, source, at| {
        let _ = arithmetic;
        let own = region.project_element_dynamic(source, &[at[0]], span(12))?;
        region.update_element(y, own, &[at[0]], span(13))
    });
    assert_eq!(
        passes_of_fold(&inside).unwrap().exactness(),
        LaneExactness::Exact
    );
}

#[test]
fn an_operation_without_an_exact_lane_form_is_not_vectorized() {
    // y[i] := sin(source[i]) is independent; the host's sine is not a lane form.
    let program = array_fold(&[("i", 1, 8)], vec![8], |region, y, source, at| {
        let own = region.project_element_dynamic(source, at, span(12))?;
        let sine = region.unary(SolveUnaryOperator::Sin, own, span(13))?;
        region.update_element(y, sine, at, span(14))
    });
    let passes = passes_of_fold(&program).unwrap();
    assert_eq!(passes.exactness(), LaneExactness::PassOrdered);
    assert!(!passes.admits_lanes());
    assert!(passes.admits_scalar_workers());
}

#[test]
fn a_conditional_update_of_the_pass_element_stays_independent() {
    // if source[i] > 0 then y[i] := source[i] else y unchanged.
    let arithmetic = profile();
    let program = array_fold(&[("i", 1, 8)], vec![8], |region, y, source, at| {
        let own = region.project_element_dynamic(source, at, span(12))?;
        let zero = region.constant(SolveValue::real(arithmetic, 0.0), span(13))?;
        let positive = region.compare(SolveCompareOperator::Greater, own, zero, span(14))?;
        let array = region.value_type_of(y, span(15))?.clone();
        let updated = region.conditional(
            positive,
            &[y, own, at[0]],
            vec![array],
            span(16),
            |branch, inputs, outputs| {
                let y = branch.load(inputs[0], span(17))?;
                let own = branch.load(inputs[1], span(18))?;
                let index = branch.load(inputs[2], span(19))?;
                let next = branch.update_element(y, own, &[index], span(20))?;
                branch.store(outputs[0], next, span(21))
            },
            |branch, inputs, outputs| {
                let y = branch.load(inputs[0], span(22))?;
                branch.store(outputs[0], y, span(23))
            },
        )?;
        Ok(updated[0])
    });
    assert!(passes_of_fold(&program).is_some());
}

#[test]
fn every_map_has_independent_passes() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        builder.map(
            domain(&[("i", 1, 4)]),
            &[],
            real(arithmetic),
            span(0),
            |region, _, binders, output| {
                let index = region.load(binders[0], span(1))?;
                let value =
                    region.convert(SolveConversionOperator::IntegerToReal, index, span(2))?;
                region.store(output, value, span(3))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert_eq!(
        program.independent_passes(0),
        Some(IndependentPasses::new(LaneExactness::Exact, true))
    );
    assert_eq!(program.independent_passes(1), None);
}

fn map_with_local_fold(end: i64) -> TypedProgram {
    let arithmetic = profile();
    let array = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![2]).unwrap();
    TypedProgram::construct(arithmetic, |builder| {
        let input = builder.declare_slot(
            array.clone(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let input = builder.load(input, span(1))?;
        builder.map(
            domain(&[("lane", 1, 32)]),
            &[input],
            real(arithmetic),
            span(2),
            |lane, captures, binders, output| {
                let source = lane.load(captures[0], span(3))?;
                let ordinal = lane.load(binders[0], span(4))?;
                let initial =
                    lane.convert(SolveConversionOperator::IntegerToReal, ordinal, span(5))?;
                let result = lane.fold_while(
                    domain(&[("row", 1, end)]),
                    &[initial],
                    &[source, ordinal],
                    span(6),
                    |guard, _, captures, binders, outputs| {
                        let index = guard.load(binders[0], span(7))?;
                        let limit = guard.load(captures[1], span(8))?;
                        let proceed = guard.compare(
                            SolveCompareOperator::LessEqual,
                            index,
                            limit,
                            span(9),
                        )?;
                        guard.store(outputs[0], proceed, span(10))
                    },
                    |row, carried, captures, binders, outputs| {
                        let sum = row.load(carried[0], span(11))?;
                        let source = row.load(captures[0], span(12))?;
                        let index = row.load(binders[0], span(13))?;
                        let value = row.project_element_dynamic(source, &[index], span(14))?;
                        let next = row.binary(SolveBinaryOperator::Add, sum, value, span(15))?;
                        row.store(outputs[0], next, span(16))
                    },
                )?;
                lane.store(output, result[0], span(17))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn pure_local_folds_allow_scalar_workers_and_keep_their_inner_order() {
    for (end, expected) in [(2, true), (3, false)] {
        let program = map_with_local_fold(end);
        let (index, body) = program
            .operations()
            .iter()
            .enumerate()
            .find_map(|(index, op)| match op.operation() {
                SolveOperation::Map { body, .. } => Some((index, body.body())),
                _ => None,
            })
            .unwrap();
        let outer = program.independent_passes(index).unwrap();
        assert_eq!(outer.admits_scalar_workers(), expected);
        assert!(!outer.admits_lanes());
        assert_eq!(passes_of_fold(body), None);
    }
}

#[test]
fn index_forms_follow_affine_integer_arithmetic_of_the_binders() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        builder.map(
            domain(&[("i", 1, 4)]),
            &[],
            SolveValueType::scalar(SolveScalarType::integer(arithmetic)),
            span(0),
            |region, _, binders, output| {
                let index = region.load(binders[0], span(1))?;
                let three =
                    region.constant(SolveValue::integer(arithmetic, 3).unwrap(), span(2))?;
                let scaled = region.binary(SolveBinaryOperator::Multiply, index, three, span(3))?;
                let one = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(4))?;
                let shifted = region.binary(SolveBinaryOperator::Subtract, scaled, one, span(5))?;
                let squared =
                    region.binary(SolveBinaryOperator::Multiply, shifted, shifted, span(6))?;
                region.store(output, squared, span(7))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let SolveOperation::Map { body, .. } = program.operations()[0].operation() else {
        panic!("a map");
    };
    let forms = index_forms(body.body(), &[SolveIndexForm::binder(0)]);
    assert_eq!(
        forms[..5],
        [
            SolveIndexForm::binder(0),
            SolveIndexForm::Invariant(Some(3)),
            SolveIndexForm::Binder {
                ordinal: 0,
                scale: 3,
                offset: 0
            },
            SolveIndexForm::Invariant(Some(1)),
            SolveIndexForm::Binder {
                ordinal: 0,
                scale: 3,
                offset: -1
            },
        ]
    );
    // The square of a varying form is varying.
    assert_eq!(forms[5], SolveIndexForm::Varying);
}

/// The view of row `row` of a `rows` by `columns` aggregate.
fn row_view<'r>(row: ProgramRegister<'r>, columns: u32) -> [ProgramTensorViewAxis<'r>; 2] {
    [
        ProgramTensorViewAxis::Index(row),
        ProgramTensorViewAxis::Span {
            origin: 0,
            extent: columns,
        },
    ]
}

#[test]
fn a_pass_writing_its_own_row_and_diagonal_is_independent() {
    // y[i, :] := source[i, :]; y[i, i] := 1, as a dense assembly writes a row
    // and then fixes its diagonal.
    let arithmetic = profile();
    let program = array_fold(&[("i", 1, 4)], vec![4, 4], |region, y, source, at| {
        let row = region.project_view(source, &row_view(at[0], 4), span(10))?;
        let y = region.update_view(y, row, &row_view(at[0], 4), span(11))?;
        let one = region.constant(SolveValue::real(arithmetic, 1.0), span(12))?;
        region.update_element(y, one, &[at[0], at[0]], span(13))
    });
    assert!(
        passes_of_fold(&program).is_some(),
        "row and diagonal writes are pass-local"
    );
    // Without the diagonal write's own row, y[i + 1, i + 1] lands in the row
    // the next pass writes.
    let shifted = array_fold(&[("i", 1, 3)], vec![4, 4], |region, y, source, at| {
        let row = region.project_view(source, &row_view(at[0], 4), span(10))?;
        let y = region.update_view(y, row, &row_view(at[0], 4), span(11))?;
        let one = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(12))?;
        let next = region.binary(SolveBinaryOperator::Add, at[0], one, span(13))?;
        let unit = region.constant(SolveValue::real(arithmetic, 1.0), span(14))?;
        region.update_element(y, unit, &[next, next], span(15))
    });
    assert_eq!(passes_of_fold(&shifted), None);
}

#[test]
fn a_pass_reading_the_next_row_it_does_not_write_is_not_independent() {
    // y[i, :] := y[i + 1, :] reads the row the next pass writes.
    let arithmetic = profile();
    let next_row = array_fold(&[("i", 1, 3)], vec![4, 4], |region, y, _, at| {
        let one = region.constant(SolveValue::integer(arithmetic, 1).unwrap(), span(10))?;
        let next = region.binary(SolveBinaryOperator::Add, at[0], one, span(11))?;
        let row = region.project_view(y, &row_view(next, 4), span(12))?;
        region.update_view(y, row, &row_view(at[0], 4), span(13))
    });
    assert_eq!(passes_of_fold(&next_row), None);
    // y[i, :] := 2 * y[i, :] reads only its own row.
    let own_row = array_fold(&[("i", 1, 4)], vec![4, 4], |region, y, _, at| {
        let row = region.project_view(y, &row_view(at[0], 4), span(10))?;
        let doubled = region.binary(SolveBinaryOperator::Add, row, row, span(11))?;
        region.update_view(y, doubled, &row_view(at[0], 4), span(12))
    });
    assert!(passes_of_fold(&own_row).is_some());
}

#[test]
fn a_view_write_that_does_not_pin_the_binder_is_not_independent() {
    // y[:, 1] := source[i, :] writes the same column on every pass.
    let program = array_fold(&[("i", 1, 4)], vec![4, 4], |region, y, source, at| {
        let row = region.project_view(source, &row_view(at[0], 4), span(10))?;
        let first = region.constant(SolveValue::integer(profile(), 1).unwrap(), span(11))?;
        region.update_view(
            y,
            row,
            &[
                ProgramTensorViewAxis::Span {
                    origin: 0,
                    extent: 4,
                },
                ProgramTensorViewAxis::Index(first),
            ],
            span(12),
        )
    });
    assert_eq!(passes_of_fold(&program), None);
}

#[test]
fn a_window_moving_with_the_binder_stays_ordered() {
    // y[i : i + 1] := source[i : i + 1] may overlap the next pass's window, so
    // a window start is never taken to pin the binder.
    let program = array_fold(&[("i", 1, 7)], vec![8], |region, y, source, at| {
        let window = [ProgramTensorViewAxis::Window {
            start: at[0],
            extent: 2,
        }];
        let values = region.project_view(source, &window, span(10))?;
        region.update_view(y, values, &window, span(11))
    });
    assert_eq!(passes_of_fold(&program), None);
}

/// Where the elimination step `y[i, :] := y[i, :] - y[p, :]` sits relative
/// to its guard `i <op> q`, for Integer captures `p` (the row read) and `q`
/// (the row the guard compares with).
#[derive(Clone, Copy)]
enum Step {
    /// In the arm the guard takes.
    Taken,
    /// In the arm the guard declines.
    Declined,
}

/// The elimination step of the arm whose inputs are `[y, pivot row, i]`.
fn eliminate<'r>(
    branch: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
) -> Result<(), SolveProgramConstructionError> {
    let y = branch.load(inputs[0], span(13))?;
    let pivot = branch.load(inputs[1], span(14))?;
    let i = branch.load(inputs[2], span(15))?;
    let own = branch.project_view(y, &row_view(i, 4), span(16))?;
    let next = branch.binary(SolveBinaryOperator::Subtract, own, pivot, span(17))?;
    let next = branch.update_view(y, next, &row_view(i, 4), span(18))?;
    branch.store(outputs[0], next, span(19))
}

/// The arm that keeps `y`.
fn keep<'r>(
    branch: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
) -> Result<(), SolveProgramConstructionError> {
    let y = branch.load(inputs[0], span(20))?;
    branch.store(outputs[0], y, span(21))
}

/// A fold over `i` in 1..4 carrying `y` (4 x 4), capturing Integers `p` and
/// `q`, whose pass reads row `p` of `y` unconditionally and runs the
/// elimination step in one arm of `i <op> q`, or of `i <op> p` when `same`
/// (`q_first` puts the compared capture on the left).
fn elimination(
    operator: SolveCompareOperator,
    q_first: bool,
    step: Step,
    same: bool,
) -> TypedProgram {
    let arithmetic = profile();
    let integer = SolveValueType::scalar(SolveScalarType::integer(arithmetic));
    let matrix = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![4, 4]).unwrap();
    TypedProgram::construct(arithmetic, |builder| {
        let input = SolveStorageClass::Input;
        let read_only = SolveSlotAccess::ReadOnly;
        let source = builder.declare_slot(matrix.clone(), input, read_only, span(0))?;
        let p_slot = builder.declare_slot(integer.clone(), input, read_only, span(1))?;
        let q_slot = builder.declare_slot(integer.clone(), input, read_only, span(2))?;
        let source = builder.load(source, span(3))?;
        let p = builder.load(p_slot, span(4))?;
        let q = builder.load(q_slot, span(5))?;
        builder.fold(
            domain(&[("i", 1, 4)]),
            &[source],
            &[p, q],
            span(6),
            |region, carried, captures, binders, outputs| {
                let y = region.load(carried[0], span(7))?;
                let p = region.load(captures[0], span(8))?;
                let q = if same {
                    p
                } else {
                    region.load(captures[1], span(9))?
                };
                let i = region.load(binders[0], span(10))?;
                let pivot = region.project_view(y, &row_view(p, 4), span(11))?;
                let (lhs, rhs) = if q_first { (q, i) } else { (i, q) };
                let guard = region.compare(operator, lhs, rhs, span(12))?;
                let types = vec![matrix.clone()];
                let next = match step {
                    Step::Taken => region.conditional(
                        guard,
                        &[y, pivot, i],
                        types,
                        span(22),
                        eliminate,
                        keep,
                    )?,
                    Step::Declined => region.conditional(
                        guard,
                        &[y, pivot, i],
                        types,
                        span(22),
                        keep,
                        eliminate,
                    )?,
                };
                region.store(outputs[0], next[0], span(23))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn a_write_guarded_apart_from_the_row_every_pass_reads_is_independent() {
    use SolveCompareOperator as C;
    // if i > p then y[i, :] := y[i, :] - y[p, :]: no pass writes row p.
    for (operator, q_first) in [
        (C::Greater, false),
        (C::Less, true),
        (C::Less, false),
        (C::NotEqual, false),
        (C::NotEqual, true),
    ] {
        assert!(
            passes_of_fold(&elimination(operator, q_first, Step::Taken, true)).is_some(),
            "{operator:?}, capture first {q_first}"
        );
    }
}

#[test]
fn a_guard_that_admits_the_read_row_or_another_capture_keeps_pass_order() {
    use SolveCompareOperator as C;
    // if i >= p: pass p writes row p, which every pass reads.
    for operator in [C::GreaterEqual, C::LessEqual, C::Equal] {
        let program = elimination(operator, false, Step::Taken, true);
        assert_eq!(passes_of_fold(&program), None, "{operator:?}");
    }
    // The step in the declined arm of i > p runs on pass p.
    let declined = elimination(C::Greater, false, Step::Declined, true);
    assert_eq!(passes_of_fold(&declined), None);
    // if i > q says nothing about row p.
    let other = elimination(C::Greater, false, Step::Taken, false);
    assert_eq!(passes_of_fold(&other), None);
}
