use std::num::NonZeroU64;

use rumoca_core::SourceId;
use rumoca_ir_solve::{
    ProgramRegister, SolveArithmeticProfile, SolveProgramConstructionError, SolvePureCallIdentity,
    SolvePureCallOutput, SolvePureCallTable, SolveValue, TypedProgramBuilder,
};

use super::*;

const PROFILE: SolveArithmeticProfile = SolveArithmeticProfile::BINARY64;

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
