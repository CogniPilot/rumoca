use super::*;
use crate::{ProgramRegister, ProgramSlot, SolveBinaryOperator};
use rumoca_core::IndexBinderProvenance;

fn domain(name: &str, upper: i64) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: name.to_owned(),
            lower: 1,
            upper,
            step: 1,
        }],
    }
}

fn input<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    value_type: SolveValueType,
) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
    let slot = builder.declare_slot(
        value_type,
        SolveStorageClass::Input,
        SolveSlotAccess::ReadOnly,
        span(0),
    )?;
    builder.load(slot, span(1))
}

fn reduce_column<'region>(
    region: &mut TypedProgramBuilder<'region>,
    carried: &[ProgramSlot<'region>],
    captures: &[ProgramSlot<'region>],
    binders: &[ProgramSlot<'region>],
    outputs: &[ProgramSlot<'region>],
    reverse_operands: bool,
) -> Result<(), SolveProgramConstructionError> {
    let current = region.load(carried[0], span(11))?;
    let left = region.load(captures[0], span(12))?;
    let left_row = region.load(captures[1], span(13))?;
    let right = region.load(captures[2], span(14))?;
    let column = region.load(captures[3], span(15))?;
    let term = region.load(binders[0], span(16))?;
    let previous = region.project_element_dynamic(current, &[column], span(17))?;
    let left = region.project_element_dynamic(left, &[left_row, term], span(18))?;
    let right = region.project_element_dynamic(right, &[term, column], span(19))?;
    let (lhs, rhs) = if reverse_operands {
        (right, left)
    } else {
        (left, right)
    };
    let product = region.binary(SolveBinaryOperator::Multiply, lhs, rhs, span(20))?;
    let sum = region.binary(SolveBinaryOperator::Add, previous, product, span(21))?;
    let updated = region.update_element(current, sum, &[column], span(22))?;
    region.store(outputs[0], updated, span(23))
}

fn row_fold(reverse_operands: bool) -> TypedProgram {
    let arithmetic = profile();
    let real = SolveScalarType::real(arithmetic);
    let tensor = |dimensions| SolveValueType::tensor(real, dimensions).unwrap();
    TypedProgram::construct(arithmetic, |builder| {
        let initial = input(builder, tensor(vec![4]))?;
        let left = input(builder, tensor(vec![2, 3]))?;
        let left_row = input(
            builder,
            SolveValueType::scalar(SolveScalarType::Integer(arithmetic.integer_domain())),
        )?;
        let right = input(builder, tensor(vec![3, 4]))?;
        builder.fold(
            domain("column", 4),
            &[initial],
            &[left, left_row, right],
            span(2),
            |region, carried, captures, binders, outputs| {
                let current = region.load(carried[0], span(3))?;
                let left = region.load(captures[0], span(4))?;
                let left_row = region.load(captures[1], span(5))?;
                let right = region.load(captures[2], span(6))?;
                let column = region.load(binders[0], span(7))?;
                let zero = region.constant(SolveValue::real(arithmetic, 0.0), span(8))?;
                let seeded = region.update_element(current, zero, &[column], span(9))?;
                let reduced = region.fold(
                    domain("term", 3),
                    &[seeded],
                    &[left, left_row, right, column],
                    span(10),
                    |region, carried, captures, binders, outputs| {
                        reduce_column(
                            region,
                            carried,
                            captures,
                            binders,
                            outputs,
                            reverse_operands,
                        )
                    },
                )?;
                region.store(outputs[0], reduced[0], span(24))
            },
        )?;
        builder.retain_row_contraction(0, [0, 1, 2], 4, 3);
        Ok(())
    })
    .unwrap()
}

#[test]
fn retain_row_contraction_rejects_reversed_multiply_operands() {
    let ordered = row_fold(false);
    let reversed = row_fold(true);
    assert!(
        ordered
            .operations()
            .last()
            .unwrap()
            .row_contraction()
            .is_some()
    );
    let changed_fold = reversed.operations().last().unwrap();
    assert!(matches!(
        changed_fold.operation(),
        SolveOperation::Fold { .. }
    ));
    assert!(changed_fold.row_contraction().is_none());
}
