use super::*;

fn converted_table(value: i64) -> (TypedProgram, SolveRegisterId, SolveRegisterId) {
    let mut registers = None;
    let program = TypedProgram::construct(profile(), |b| {
        let output = b.declare_slot(
            SolveValueType::tensor(SolveScalarType::real(profile()), vec![2, 16]).unwrap(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let integer = b.constant(SolveValue::integer(profile(), value).unwrap(), span(2))?;
        let converted = b.convert(SolveConversionOperator::IntegerToReal, integer, span(3))?;
        let row = b.construct_aggregate(&[converted; 16], vec![16], span(4))?;
        let grid = b.construct_aggregate(&[row; 2], vec![2, 16], span(5))?;
        registers = Some((row.id, grid.id));
        b.store(output, grid, span(6))
    })
    .unwrap();
    let (row, grid) = registers.unwrap();
    (program, row, grid)
}

#[test]
fn nested_literal_storage_omits_inner_tables_only_after_exact_conversions() {
    let (program, row, grid) = converted_table(1 << 24);
    let value = SolveValueKind::Real32(((1 << 24) as f32).to_bits());
    assert_eq!(
        program.literal_initialization(grid),
        Some(SolveLiteralInitialization::Copy(&[value; 32]))
    );
    assert_eq!(
        program.literal_initialization(row),
        Some(SolveLiteralInitialization::Included)
    );

    let (program, row, grid) = converted_table((1 << 24) + 1);
    assert!(program.literal_initialization(grid).is_none());
    assert!(program.literal_initialization(row).is_none());
}
