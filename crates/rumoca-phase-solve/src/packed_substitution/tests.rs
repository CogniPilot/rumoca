use std::num::NonZeroU64;

use rumoca_core::SourceId;
use rumoca_ir_solve::{
    ProgramRegister, SolveArithmeticProfile, SolveBinaryOperator as Binary,
    SolveCompareOperator as Compare, SolveProgramConstructionError, SolvePureCallIdentity,
    SolvePureCallOutput, SolvePureCallTable, SolveValue, TypedProgramBuilder,
};

use super::expression::Cell;
use super::*;

mod accumulation;
mod cholesky;
mod gather;
mod literal_gather;

const PROFILE: SolveArithmeticProfile = SolveArithmeticProfile::BINARY64;

fn symmetric_body<'p>(
    b: &mut TypedProgramBuilder<'p>,
    inputs: &[rumoca_ir_solve::ProgramSlot<'p>],
    outputs: &[rumoca_ir_solve::ProgramSlot<'p>],
    descending: bool,
    at: Span,
) -> Result<(), SolveProgramConstructionError> {
    let matrix = b.load(inputs[0], at)?;
    let vector = b.load(inputs[3], at)?;
    let mut result = Vec::new();
    for row in 0..3 {
        let first = row * (row + 1) / 2;
        let x = b.project_element(vector, vec![row], at)?;
        let diagonal = b.project_element(matrix, vec![first + row], at)?;
        let mut sum = b.binary(Binary::Multiply, diagonal, x, at)?;
        let columns = if descending {
            (0..row).rev().collect::<Vec<_>>()
        } else {
            (0..row).collect()
        };
        for column in columns {
            let coefficient = b.project_element(matrix, vec![first + column], at)?;
            let y = b.project_element(vector, vec![column], at)?;
            let lower = b.binary(Binary::Multiply, coefficient, y, at)?;
            sum = b.binary(Binary::Add, sum, lower, at)?;
            let upper = b.binary(Binary::Multiply, coefficient, x, at)?;
            let previous = &mut result[column as usize];
            *previous = b.binary(Binary::Add, *previous, upper, at)?;
        }
        result.push(sum);
    }
    let result = b.construct_aggregate(&result, vec![3], at)?;
    b.store(outputs[0], result, at)
}

pub(super) fn symmetric_table(descending: bool, local_result: bool) -> SolvePureCallTable {
    let at = Span::from_offsets(SourceId::from_source_name("packedSymmetricProduct"), 1, 10);
    let real = SolveScalarType::real(PROFILE);
    let integer = SolveScalarType::integer(PROFILE);
    let vector = |ty, width| SolveValueType::tensor(ty, vec![width]).unwrap();
    let identity = |id| SolvePureCallIdentity::issued(NonZeroU64::new(id).unwrap());
    SolvePureCallTable::construct(PROFILE, |table| {
        let outputs = vec![SolvePureCallOutput::result(vector(real, 3))];
        let leaf = table.add_owner(
            identity(1),
            vec![
                vector(real, 6),
                vector(integer, 6),
                vector(integer, 3),
                vector(real, 3),
            ],
            outputs.clone(),
            at,
            |b, inputs, outputs| symmetric_body(b, inputs, outputs, descending, at),
        )?;
        table.add_owner(
            identity(2),
            vec![vector(real, 6), vector(real, 3)],
            outputs.clone(),
            at,
            |b, inputs, outputs| {
                let matrix = b.load(inputs[0], at)?;
                let vector = b.load(inputs[1], at)?;
                let columns = literals(b, &[1, 1, 2, 1, 2, 3], at)?;
                let row_ends = literals(b, &[1, 3, 6], at)?;
                let result = b.call(leaf, &[matrix, columns, row_ends, vector], at)?;
                let value = if local_result {
                    b.unary(rumoca_ir_solve::SolveUnaryOperator::Negate, result[0], at)?
                } else {
                    result[0]
                };
                b.store(outputs[0], value, at)
            },
        )?;
        table.add_owner(
            identity(3),
            vec![vector(real, 6), vector(real, 3)],
            outputs,
            at,
            |b, inputs, outputs| {
                let matrix = b.load(inputs[0], at)?;
                let vector_value = b.load(inputs[1], at)?;
                let leading = b.project_element(vector_value, vec![0], at)?;
                let coefficient = b.project_element(matrix, vec![0], at)?;
                let condition = b.compare(Compare::Greater, leading, coefficient, at)?;
                let result = b.conditional(
                    condition,
                    &[matrix, vector_value],
                    vec![vector(real, 3)],
                    at,
                    |region, captures, outputs| {
                        let matrix = region.load(captures[0], at)?;
                        let vector = region.load(captures[1], at)?;
                        let columns = literals(region, &[1, 1, 2, 1, 2, 3], at)?;
                        let row_ends = literals(region, &[1, 3, 6], at)?;
                        let result = region.call(leaf, &[matrix, columns, row_ends, vector], at)?;
                        region.store(outputs[0], result[0], at)
                    },
                    |region, captures, outputs| {
                        let vector = region.load(captures[1], at)?;
                        region.store(outputs[0], vector, at)
                    },
                )?;
                b.store(outputs[0], result[0], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn symmetric_product_proof_preserves_descending_binary64_sums() {
    for descending in [true, false] {
        let table = symmetric_table(descending, false);
        let parent = LiteralCallInputs::entry(&table, table.owners()[1].id()).unwrap();
        let ordinal = parent
            .site()
            .1
            .operations()
            .iter()
            .position(|op| matches!(op.operation(), rumoca_ir_solve::SolveOperation::Call { .. }))
            .unwrap();
        let entered = parent.call(ordinal).unwrap();
        let proof = PackedSymmetricProduct::prove(&entered);
        if descending {
            assert_eq!(proof.unwrap().layout().len(), 6);
        } else {
            assert!(matches!(proof, Err(PackedSubstitutionRefusal::Result)));
        }
    }
}

#[test]
fn packed_inertia_substitution_cannot_drop_an_assigned_state_result() {
    let at = Span::from_offsets(SourceId::from_source_name("packedSolveWithState"), 1, 10);
    let real = SolveScalarType::real(PROFILE);
    let integer = SolveScalarType::integer(PROFILE);
    let vector = |element, width| SolveValueType::tensor(element, vec![width]).unwrap();
    let identity = |id| SolvePureCallIdentity::issued(NonZeroU64::new(id).unwrap());
    let table = |with_state| {
        let row = vector(real, 1);
        let output = vec![SolvePureCallOutput::result(row.clone())];
        SolvePureCallTable::construct(PROFILE, |table| {
            let leaf = table.add_owner_with_states(
                identity(1),
                vec![
                    row.clone(),
                    row.clone(),
                    row.clone(),
                    vector(integer, 2),
                    vector(integer, 1),
                ],
                output.clone(),
                (
                    vec![],
                    if with_state {
                        vec![row.clone()]
                    } else {
                        vec![]
                    },
                ),
                at,
                |builder, inputs, outputs, _| {
                    let rhs = builder.load(inputs[1], at)?;
                    let inverse = builder.load(inputs[2], at)?;
                    let rhs_cell = builder.project_element(rhs, vec![0], at)?;
                    let inverse = builder.project_element(inverse, vec![0], at)?;
                    let scaled = builder.binary(Binary::Multiply, rhs_cell, inverse, at)?;
                    let zero = builder.constant(SolveValue::real(PROFILE, 0.0), at)?;
                    let solved = builder.binary(Binary::Subtract, scaled, zero, at)?;
                    let solved = builder.construct_aggregate(&[solved], vec![1], at)?;
                    store_optional_test_state(builder, with_state, rhs, at)?;
                    builder.store(outputs[0], solved, at)
                },
            )?;
            table.add_owner(
                identity(2),
                vec![row.clone(), row.clone(), row],
                output,
                at,
                |builder, inputs, outputs| {
                    let factor = builder.load(inputs[0], at)?;
                    let rhs = builder.load(inputs[1], at)?;
                    let inverse = builder.load(inputs[2], at)?;
                    let starts = literals(builder, &[1, 2], at)?;
                    let columns = literals(builder, &[1], at)?;
                    let result = builder.emit_call_with_arguments(
                        leaf,
                        &[factor, rhs, inverse, starts, columns],
                        (&[], &[]),
                        at,
                    )?;
                    builder.store(outputs[0], result.registers()[0], at)
                },
            )?;
            Ok(())
        })
        .unwrap()
    };
    for with_state in [false, true] {
        let table = table(with_state);
        let parent = LiteralCallInputs::entry(&table, table.owners()[1].id()).unwrap();
        let call = parent
            .site()
            .1
            .operations()
            .iter()
            .position(|issued| {
                matches!(
                    issued.operation(),
                    rumoca_ir_solve::SolveOperation::Call { .. }
                )
            })
            .unwrap();
        let proof =
            PackedAncestrySolve::prove(&parent.call(call).unwrap(), MAX_UNROLLED_OPERATIONS);
        if with_state {
            assert!(matches!(proof, Err(PackedSubstitutionRefusal::Interface)));
        } else {
            assert!(proof.is_ok(), "{proof:?}");
        }
    }
}

#[test]
fn packed_product_can_write_to_a_fresh_local_result() {
    use crate::staged_outputs::{LocalCallResult, PrivateStagedOutputs};

    for (local_result, expected) in [
        (true, LocalCallResult::AlsoBound),
        (false, LocalCallResult::StagedOnly),
    ] {
        let table = symmetric_table(true, local_result);
        let parent = table.owners()[1].body();
        let call = parent
            .operations()
            .iter()
            .position(|op| matches!(op.operation(), rumoca_ir_solve::SolveOperation::Call { .. }))
            .unwrap();
        let plans = PrivateStagedOutputs::for_table(&table);
        assert_eq!(plans.local_call_result(parent, call), Some(expected));
        assert_eq!(plans.local_call_result(&parent.clone(), call), None);
    }
}

#[test]
fn trace_budgets_guarded_folds_by_entered_passes() {
    use rumoca_core::{IndexBinderProvenance, StructuredIndexBinder, StructuredIndexDomain};

    let at = Span::from_offsets(SourceId::from_source_name("packedGuardedTrace"), 1, 10);
    let integer = SolveValueType::scalar(SolveScalarType::integer(PROFILE));
    let domain = StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: "pass".into(),
            lower: 1,
            upper: 156,
            step: 1,
        }],
    };
    let table = SolvePureCallTable::construct(PROFILE, |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![integer.clone()],
            vec![SolvePureCallOutput::result(integer)],
            at,
            |b, inputs, outputs| {
                let bound = b.load(inputs[0], at)?;
                let zero = b.constant(SolveValue::integer(PROFILE, 0).unwrap(), at)?;
                let values = b.fold_while(
                    domain,
                    &[zero],
                    &[bound],
                    at,
                    |r, previous, captures, _, out| {
                        let count = r.load(previous[0], at)?;
                        let bound = r.load(captures[0], at)?;
                        let more = r.compare(Compare::Less, count, bound, at)?;
                        r.store(out[0], more, at)
                    },
                    |r, previous, _, _, out| {
                        let count = r.load(previous[0], at)?;
                        let one = r.constant(SolveValue::integer(PROFILE, 1).unwrap(), at)?;
                        let next = r.binary(Binary::Add, count, one, at)?;
                        r.store(out[0], next, at)
                    },
                )?;
                b.store(outputs[0], values[0], at)
            },
        )?;
        Ok(())
    })
    .unwrap();
    let run = |bound| {
        let mut trace = Trace::new(&table, 250_000);
        let literal = trace.expressions.integer(bound);
        let completed = trace.owner(table.owners()[0].id(), vec![vec![literal]], Vec::new())?;
        trace.expressions.known_integer(completed.values[0][0])
    };
    assert_eq!(run(0), Some(0));
    assert_eq!(
        run(MAX_UNROLLED_PASSES as i64),
        Some(MAX_UNROLLED_PASSES as i64)
    );
    assert!(run(MAX_UNROLLED_PASSES as i64 + 1).is_none());
}

fn store_optional_test_state<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    with_state: bool,
    value: ProgramRegister<'program>,
    at: Span,
) -> Result<(), SolveProgramConstructionError> {
    if with_state {
        let state = builder.present_assigned_state(value, at)?;
        builder.store_assigned_state(0, state, at)?;
    }
    Ok(())
}

fn literals<'a>(
    builder: &mut TypedProgramBuilder<'a>,
    cells: &[i64],
    at: Span,
) -> Result<ProgramRegister<'a>, SolveProgramConstructionError> {
    let values = cells
        .iter()
        .map(|&value| builder.constant(SolveValue::integer(PROFILE, value).unwrap(), at))
        .collect::<Result<Vec<_>, _>>()?;
    builder.construct_aggregate(&values, vec![cells.len() as u32], at)
}

fn table(backward: Binary) -> SolvePureCallTable {
    let at = Span::from_offsets(SourceId::from_source_name("testPackedSubstitution"), 1, 10);
    let real = SolveScalarType::real(PROFILE);
    let integer = SolveScalarType::integer(PROFILE);
    let vector = |ty, width| SolveValueType::tensor(ty, vec![width]).unwrap();
    let identity = |id| SolvePureCallIdentity::issued(NonZeroU64::new(id).unwrap());

    SolvePureCallTable::construct(PROFILE, |table| {
        let inputs = vec![
            vector(real, 3),
            vector(integer, 3),
            vector(integer, 2),
            vector(real, 2),
            vector(real, 2),
        ];
        let outputs = vec![SolvePureCallOutput::result(vector(real, 2))];
        let leaf = table.add_owner(
            identity(1),
            inputs,
            outputs.clone(),
            at,
            |builder, inputs, outputs| {
                let factor = builder.load(inputs[0], at)?;
                let inverse = builder.load(inputs[3], at)?;
                let rhs = builder.load(inputs[4], at)?;
                let coefficient = builder.project_element(factor, vec![1], at)?;
                let first = builder.project_element(rhs, vec![0], at)?;
                let second = builder.project_element(rhs, vec![1], at)?;
                let zero = builder.constant(SolveValue::real(PROFILE, 0.0), at)?;
                let active = builder.compare(Compare::NotEqual, second, zero, at)?;
                let delta = builder.binary(Binary::Multiply, coefficient, second, at)?;
                let adjusted = builder.binary(backward, first, delta, at)?;
                let first = builder.select(active, adjusted, first, at)?;
                let diagonal_first = builder.project_element(inverse, vec![0], at)?;
                let diagonal_second = builder.project_element(inverse, vec![1], at)?;
                let first = builder.binary(Binary::Multiply, first, diagonal_first, at)?;
                let second = builder.binary(Binary::Multiply, second, diagonal_second, at)?;
                let delta = builder.binary(Binary::Multiply, coefficient, first, at)?;
                let second = builder.binary(Binary::Subtract, second, delta, at)?;
                let result = builder.construct_aggregate(&[first, second], vec![2], at)?;
                builder.store(outputs[0], result, at)
            },
        )?;
        table.add_owner(
            identity(2),
            vec![vector(real, 3), vector(real, 2), vector(real, 2)],
            outputs,
            at,
            |builder, inputs, outputs| {
                let factor = builder.load(inputs[0], at)?;
                let inverse = builder.load(inputs[1], at)?;
                let rhs = builder.load(inputs[2], at)?;
                let columns = literals(builder, &[1, 1, 2], at)?;
                let ends = literals(builder, &[1, 3], at)?;
                let result = builder.call(leaf, &[factor, columns, ends, inverse, rhs], at)?;
                builder.store(outputs[0], result[0], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn prove(table: &SolvePureCallTable) -> Result<usize, PackedSubstitutionRefusal> {
    let parent = LiteralCallInputs::entry(table, table.owners()[1].id()).unwrap();
    let offset = parent
        .site()
        .1
        .operations()
        .iter()
        .position(|issued| {
            matches!(
                issued.operation(),
                rumoca_ir_solve::SolveOperation::Call { .. }
            )
        })
        .unwrap();
    let callee = parent.call(offset).unwrap();
    PackedSubstitution::prove(&callee).map(|proved| proved.layout().rows())
}

#[test]
fn admits_exact_native_order_and_refuses_changed_arithmetic() {
    let valid = table(Binary::Subtract);
    assert_eq!(prove(&valid), Ok(2));
    assert_eq!(
        prove(&table(Binary::Add)),
        Err(PackedSubstitutionRefusal::Result)
    );
    let detached = LiteralCallInputs::entry(&valid, valid.owners()[0].id()).unwrap();
    assert!(matches!(
        PackedSubstitution::prove(&detached),
        Err(PackedSubstitutionRefusal::Layout)
    ));
}
