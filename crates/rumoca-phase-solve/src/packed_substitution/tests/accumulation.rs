use rumoca_core::{IndexBinderProvenance, StructuredIndexBinder, StructuredIndexDomain};
use rumoca_ir_solve::{ProgramSlot, SolveOperation};

use super::*;

fn domain(upper: i64) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: "index".into(),
            lower: 1,
            upper,
            step: 1,
        }],
    }
}

fn integer(value: i64) -> SolveValue {
    SolveValue::integer(PROFILE, value).expect("test Integer within the arithmetic profile")
}

fn packed_row<'p>(
    b: &mut TypedProgramBuilder<'p>,
    carried: &[ProgramSlot<'p>],
    captures: &[ProgramSlot<'p>],
    outputs: &[ProgramSlot<'p>],
    operator: Binary,
    at: Span,
) -> Result<(), SolveProgramConstructionError> {
    let matrix = b.load(carried[0], at)?;
    let cursor = b.load(carried[1], at)?;
    let mass = b.load(captures[0], at)?;
    let columns = b.load(captures[1], at)?;
    let row = b.load(captures[3], at)?;
    let one = b.constant(integer(1), at)?;
    let entry = b.binary(Binary::Add, cursor, one, at)?;
    let column = b.project_element_dynamic(columns, &[entry], at)?;
    let old = b.project_element_dynamic(matrix, &[row, column], at)?;
    let coefficient = b.project_element_dynamic(mass, &[entry], at)?;
    let value = b.binary(operator, old, coefficient, at)?;
    let matrix = b.update_element(matrix, value, &[row, column], at)?;
    b.store(outputs[0], matrix, at)?;
    b.store(outputs[1], entry, at)
}

fn outer_row<'p>(
    b: &mut TypedProgramBuilder<'p>,
    carried: &[ProgramSlot<'p>],
    captures: &[ProgramSlot<'p>],
    row: ProgramSlot<'p>,
    outputs: &[ProgramSlot<'p>],
    operator: Binary,
    at: Span,
) -> Result<(), SolveProgramConstructionError> {
    let matrix = b.load(carried[0], at)?;
    let cursor = b.load(carried[1], at)?;
    let mass = b.load(captures[0], at)?;
    let columns = b.load(captures[1], at)?;
    let row_ends = b.load(captures[2], at)?;
    let row = b.load(row, at)?;
    let end = b.project_element_dynamic(row_ends, &[row], at)?;
    let values = b.fold_while(
        domain(3),
        &[matrix, cursor],
        &[mass, columns, end, row],
        at,
        |b, carried, captures, _, out| {
            let cursor = b.load(carried[1], at)?;
            let end = b.load(captures[2], at)?;
            let more = b.compare(Compare::Less, cursor, end, at)?;
            b.store(out[0], more, at)
        },
        |b, carried, captures, _, out| packed_row(b, carried, captures, out, operator, at),
    )?;
    b.store(outputs[0], values[0], at)?;
    b.store(outputs[1], values[1], at)
}

fn table(operator: Binary, initial_cursor: i64) -> SolvePureCallTable {
    let at = Span::from_offsets(SourceId::from_source_name("lowerTriangle"), 1, 10);
    let real = SolveScalarType::real(PROFILE);
    let index = SolveScalarType::integer(PROFILE);
    let dense = SolveValueType::tensor(real, vec![2, 2]).unwrap();
    let mass = SolveValueType::tensor(real, vec![3]).unwrap();
    let columns = SolveValueType::tensor(index, vec![3]).unwrap();
    let ends = SolveValueType::tensor(index, vec![2]).unwrap();
    let outputs = vec![
        SolvePureCallOutput::result(dense.clone()),
        SolvePureCallOutput::result(SolveValueType::scalar(index)),
    ];
    let identity = |id| SolvePureCallIdentity::issued(NonZeroU64::new(id).unwrap());
    SolvePureCallTable::construct(PROFILE, |table| {
        let leaf = table.add_owner(
            identity(1),
            vec![dense.clone(), mass.clone(), columns, ends],
            outputs.clone(),
            at,
            |b, inputs, outputs| {
                let dense = b.load(inputs[0], at)?;
                let mass = b.load(inputs[1], at)?;
                let columns = b.load(inputs[2], at)?;
                let ends = b.load(inputs[3], at)?;
                let cursor = b.constant(integer(initial_cursor), at)?;
                let result = b.fold(
                    domain(2),
                    &[dense, cursor],
                    &[mass, columns, ends],
                    at,
                    |b, carried, captures, binders, out| {
                        outer_row(b, carried, captures, binders[0], out, operator, at)
                    },
                )?;
                b.store(outputs[0], result[0], at)?;
                b.store(outputs[1], result[1], at)
            },
        )?;
        table.add_owner(
            identity(2),
            vec![dense, mass],
            outputs,
            at,
            |b, inputs, outputs| {
                let dense = b.load(inputs[0], at)?;
                let mass = b.load(inputs[1], at)?;
                let columns = literals(b, &[1, 1, 2], at)?;
                let ends = literals(b, &[1, 3], at)?;
                let result = b.call(leaf, &[dense, mass, columns, ends], at)?;
                b.store(outputs[0], result[0], at)?;
                b.store(outputs[1], result[1], at)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn counted_accumulation_proves_the_entered_layout_and_both_carries() {
    for (operator, cursor, expected) in [
        (Binary::Add, 0, true),
        (Binary::Subtract, 0, false),
        (Binary::Add, 1, false),
    ] {
        let table = table(operator, cursor);
        let parent = LiteralCallInputs::entry(&table, table.owners()[1].id()).unwrap();
        let call = parent
            .site()
            .1
            .operations()
            .iter()
            .position(|op| matches!(op.operation(), SolveOperation::Call { .. }))
            .unwrap();
        let child = parent.call(call).unwrap();
        let fold = child
            .site()
            .1
            .operations()
            .iter()
            .position(|op| matches!(op.operation(), SolveOperation::Fold { .. }))
            .unwrap();
        let generic = LiteralCallInputs::entry(&table, table.owners()[0].id()).unwrap();
        assert!(PackedLowerAccumulation::prove(&generic, fold).is_none());
        assert_eq!(
            PackedLowerAccumulation::prove(&child, fold).is_some(),
            expected
        );
    }
}
