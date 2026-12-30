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

fn mixed_rows(
    profile: SolveArithmeticProfile,
    value: i64,
) -> (TypedProgram, SolveRegisterId, SolveRegisterId) {
    let mut registers = None;
    let program = TypedProgram::construct(profile, |b| {
        let output = b.declare_slot(
            SolveValueType::tensor(SolveScalarType::real(profile), vec![4, 4]).unwrap(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let first = b.constant(SolveValue::integer(profile, value).unwrap(), span(2))?;
        let zero = b.constant(SolveValue::integer(profile, 0).unwrap(), span(3))?;
        let last = b.constant(SolveValue::integer(profile, -value).unwrap(), span(4))?;
        let integers = b.construct_aggregate(&[first, zero, zero, last], vec![4], span(5))?;
        let row = b.convert(SolveConversionOperator::IntegerToReal, integers, span(6))?;
        let half = b.constant(SolveValue::real(profile, 0.5), span(7))?;
        let real = b.construct_aggregate(&[half; 4], vec![4], span(8))?;
        let grid = b.construct_aggregate(&[row, real, real, row], vec![4, 4], span(9))?;
        registers = Some((row.id, grid.id));
        b.store(output, grid, span(10))
    })
    .unwrap();
    let (row, grid) = registers.unwrap();
    (program, row, grid)
}

#[test]
fn exactly_widened_rows_form_one_ordered_real_table() {
    for (format, bits) in [
        (SolveRealFormat::Binary32, 24),
        (SolveRealFormat::Binary64, 53),
    ] {
        let arithmetic = SolveArithmeticProfile::construct(format, crate::SolveIntegerDomain::FULL);
        let limit = 1_i64 << bits;
        let (program, row, grid) = mixed_rows(arithmetic, limit);
        let mut expected = [SolveValue::real(arithmetic, 0.5).kind(); 16];
        let widened = [limit, 0, 0, -limit].map(|v| SolveValue::real(arithmetic, v as f64).kind());
        expected[..4].copy_from_slice(&widened);
        expected[12..].copy_from_slice(&widened);
        assert_eq!(
            program.literal_initialization(grid),
            Some(SolveLiteralInitialization::Copy(&expected))
        );
        assert_eq!(
            program.literal_initialization(row),
            Some(SolveLiteralInitialization::Included)
        );
        let (program, row, grid) = mixed_rows(arithmetic, limit + 1);
        assert!(program.literal_initialization(grid).is_none());
        assert!(program.literal_initialization(row).is_none());
    }
}

#[test]
fn widening_stays_bounded_and_never_expands_a_fill() {
    for (count, fill) in [(16, true), (64, false)] {
        let mut converted = None;
        let program = TypedProgram::construct(profile(), |b| {
            let output = b.declare_slot(
                SolveValueType::tensor(SolveScalarType::real(profile()), vec![count]).unwrap(),
                SolveStorageClass::Output,
                SolveSlotAccess::ReadWrite,
                span(1),
            )?;
            let one = b.constant(SolveValue::integer(profile(), 1).unwrap(), span(2))?;
            let source = if fill {
                b.fill(one, vec![count], span(3))?
            } else {
                b.construct_aggregate(&vec![one; count as usize], vec![count], span(3))?
            };
            let real = b.convert(SolveConversionOperator::IntegerToReal, source, span(4))?;
            converted = Some(real.id);
            b.store(output, real, span(5))
        })
        .unwrap();
        assert!(program.literal_initialization(converted.unwrap()).is_none());
    }
}

#[test]
fn horizontal_concatenation_interleaves_columns_before_storage() {
    let mut table = None;
    let program = TypedProgram::construct(profile(), |b| {
        let output = b.declare_slot(
            SolveValueType::tensor(SolveScalarType::real(profile()), vec![8, 4]).unwrap(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let one = b.constant(SolveValue::real(profile(), 1.0), span(2))?;
        let two = b.constant(SolveValue::real(profile(), 2.0), span(3))?;
        let column = b.construct_aggregate(&[one; 8], vec![8], span(4))?;
        let pair = b.construct_aggregate(&[two; 16], vec![8, 2], span(5))?;
        let grid = b.concatenate(1, &[column, pair, column], span(6))?;
        table = Some((pair.id, grid.id));
        b.store(output, grid, span(7))
    })
    .unwrap();
    let (pair, grid) = table.unwrap();
    let row = [1.0_f32, 2.0, 2.0, 1.0].map(|x| SolveValueKind::Real32(x.to_bits()));
    assert_eq!(
        program.literal_initialization(grid),
        Some(SolveLiteralInitialization::Copy(&row.repeat(8)))
    );
    assert_eq!(
        program.literal_initialization(pair),
        Some(SolveLiteralInitialization::Included)
    );
}
