use super::*;

fn binary64() -> SolveArithmeticProfile {
    SolveArithmeticProfile::construct(
        SolveRealFormat::Binary64,
        crate::SolveIntegerDomain::construct(i32::MIN.into(), i32::MAX.into()).unwrap(),
    )
}

fn input<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    value_type: SolveValueType,
    at: usize,
) -> Result<ProgramSlot<'p>, SolveProgramConstructionError> {
    builder.declare_slot(
        value_type,
        SolveStorageClass::Input,
        SolveSlotAccess::ReadOnly,
        span(at),
    )
}

/// The register each operation defines, in operation order.
fn defined(program: &TypedProgram) -> Vec<usize> {
    program
        .operations()
        .iter()
        .filter_map(|issued| match issued.operation() {
            SolveOperation::Load { destination, .. }
            | SolveOperation::ProjectElement { destination, .. }
            | SolveOperation::UpdateElement { destination, .. }
            | SolveOperation::ConstructAggregate { destination, .. }
            | SolveOperation::UpdateSlice { destination, .. }
            | SolveOperation::Select { destination, .. } => Some(destination.index()),
            _ => None,
        })
        .collect()
}

/// `out := update(w, 1, v[2])`, issued as a one-element slice update: the
/// update takes `w` and the store takes the update, while `v` and the
/// element slice are only read.
#[test]
fn an_update_and_a_store_take_their_registers_and_a_projection_does_not() {
    let arithmetic = binary64();
    let vector = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![3]).unwrap();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let v_slot = input(builder, vector.clone(), 0)?;
        let w_slot = input(builder, vector.clone(), 1)?;
        let output = builder.declare_slot(
            vector.clone(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(2),
        )?;
        let v = builder.load(v_slot, span(3))?;
        let w = builder.load(w_slot, span(4))?;
        let element = builder.project_element(v, vec![1], span(5))?;
        let updated = builder.update_element_static(w, element, vec![0], span(6))?;
        builder.store(output, updated, span(7))
    })
    .unwrap();
    let [_v, w, _element, _slice, updated] = defined(&program)[..] else {
        panic!("five definitions: {:?}", program.operations());
    };
    assert_eq!(program.print_plan().consumed_registers(), [w, updated]);
    assert_eq!(
        serde_json::to_value(program.print_plan()).unwrap()["consumed_registers"],
        serde_json::json!([w, updated])
    );
}

/// A select takes both of its arms; its condition is only read.
#[test]
fn a_select_takes_both_arms_and_not_its_condition() {
    let arithmetic = binary64();
    let vector = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![2]).unwrap();
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let program = TypedProgram::construct(arithmetic, |builder| {
        let a_slot = input(builder, vector.clone(), 0)?;
        let b_slot = input(builder, vector.clone(), 1)?;
        let c_slot = input(builder, boolean, 2)?;
        let output = builder.declare_slot(
            vector.clone(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(3),
        )?;
        let a = builder.load(a_slot, span(4))?;
        let b = builder.load(b_slot, span(5))?;
        let c = builder.load(c_slot, span(6))?;
        let chosen = builder.select(c, a, b, span(7))?;
        builder.store(output, chosen, span(8))
    })
    .unwrap();
    let [a, b, _c, chosen] = defined(&program)[..] else {
        panic!("four definitions: {:?}", program.operations());
    };
    assert_eq!(program.print_plan().consumed_registers(), [a, b, chosen]);
}
