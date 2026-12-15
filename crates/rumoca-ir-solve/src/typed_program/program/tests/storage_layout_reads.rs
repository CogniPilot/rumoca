//! The storage decisions count the registers the C reads, and nothing else
//! an operation serializes.

use super::*;

fn real() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(profile()))
}

/// The issued storage layout, as a printer reads it.
fn storage_layout(program: &TypedProgram) -> serde_json::Value {
    serde_json::to_value(program).unwrap()["storage_layout"].clone()
}

/// `x = a + a; store x; store 2.0`: a constant serializes its type's
/// `scalar_count` of 1, which is not a read of register 1, so `x` is
/// computed straight into its slot.
#[test]
fn a_constant_type_is_not_a_read() {
    let program = TypedProgram::construct(profile(), |builder| {
        let input = builder.declare_slot(
            real(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let first = builder.declare_slot(
            real(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let second = builder.declare_slot(
            real(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(2),
        )?;
        let a = builder.load(input, span(3))?;
        let x = builder.binary(SolveBinaryOperator::Add, a, a, span(4))?;
        builder.store(first, x, span(5))?;
        let two = builder.constant(SolveValue::real(profile(), 2.0), span(6))?;
        builder.store(second, two, span(7))
    })
    .unwrap();
    let layout = storage_layout(&program);
    assert_eq!(layout["forward_to"][1], 1, "x is computed into its slot");
    assert_eq!(layout["forward_to"][2], 2, "so is the constant");
}

/// `x = a + a` read twice keeps its temporary, and an element access placed
/// at a static offset does not read its index, which is then never printed.
#[test]
fn true_reads_keep_multiplicity_and_drop_placed_indices() {
    let vector = SolveValueType::tensor(SolveScalarType::real(profile()), vec![3]).unwrap();
    let program = TypedProgram::construct(profile(), |builder| {
        let input = builder.declare_slot(
            vector.clone(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let output = builder.declare_slot(
            real(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let v = builder.load(input, span(2))?;
        let two = builder.constant(SolveValue::integer(profile(), 2).unwrap(), span(3))?;
        let element = builder.project_element_dynamic(v, &[two], span(4))?;
        let x = builder.binary(SolveBinaryOperator::Add, element, element, span(5))?;
        let y = builder.binary(SolveBinaryOperator::Multiply, x, x, span(6))?;
        builder.store(output, y, span(7))
    })
    .unwrap();
    let layout = storage_layout(&program);
    assert_eq!(
        layout["unread"][1], "dead",
        "the placed index is never printed"
    );
    assert_eq!(
        layout["inline_of"][3],
        serde_json::Value::Null,
        "x is read twice"
    );
    assert_eq!(layout["forward_to"][4], 1, "y is computed into its slot");
}
