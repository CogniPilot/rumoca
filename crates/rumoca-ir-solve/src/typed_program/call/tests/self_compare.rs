//! A comparison of a register with itself (equal constants numbered into one
//! register, say `3 == 3`) has a known result for an exact type and isn't
//! emitted, since C compilers reject `x == x` on integers as tautological. A
//! Real keeps its comparison, the NaN test.

use super::*;
use crate::SolveCompareOperator;

fn compares(table: &SolvePureCallTable) -> usize {
    table.owners()[0]
        .body()
        .operations()
        .iter()
        .filter(|operation| matches!(operation.operation(), SolveOperation::Compare { .. }))
        .count()
}

fn self_compare(value: SolveValue, dimensions: Option<u32>) -> SolvePureCallTable {
    let element = SolveValueType::scalar(SolveScalarType::Boolean);
    let output = match dimensions {
        None => element,
        Some(width) => SolveValueType::tensor(SolveScalarType::Boolean, vec![width]).unwrap(),
    };
    SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            Vec::new(),
            vec![SolvePureCallOutput::result(output)],
            span(0),
            |builder, _, outputs| {
                // Two equal constants are numbered into one register.
                let lhs = builder.constant(value.clone(), span(1))?;
                let rhs = builder.constant(value.clone(), span(2))?;
                let (lhs, rhs) = match dimensions {
                    None => (lhs, rhs),
                    // One vector register compared with itself (`r0[k] == r0[k]`).
                    Some(width) => {
                        let vector = builder.fill(lhs, vec![width], span(3))?;
                        (vector, vector)
                    }
                };
                let equal = builder.compare(SolveCompareOperator::Equal, lhs, rhs, span(5))?;
                builder.store(outputs[0], equal, span(6))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn an_integer_compared_with_itself_is_a_known_result_not_a_comparison() {
    let three = SolveValue::integer(profile(), 3).unwrap();
    assert_eq!(compares(&self_compare(three, None)), 0);
}

#[test]
fn a_real_compared_with_itself_keeps_its_nan_test() {
    let three = SolveValue::real(profile(), 3.0);
    assert_eq!(compares(&self_compare(three, None)), 1);
}

#[test]
fn an_integer_vector_compared_with_itself_is_a_known_result_not_a_comparison() {
    let three = SolveValue::integer(profile(), 3).unwrap();
    assert_eq!(compares(&self_compare(three, Some(4))), 0);
}
