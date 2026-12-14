use super::*;
use crate::{SolveFiniteCheck, SolvePureCallTable, SolveValue};
use rumoca_core::SourceId;

fn at(offset: usize) -> Span {
    Span::from_offsets(
        SourceId::from_source_name("TargetDomain.mo"),
        offset,
        offset + 1,
    )
}

#[test]
fn target_domain_refusal_retains_operation_and_original_source() {
    let profile = SolvePureCallTable::default().arithmetic();
    let program = TypedProgram::construct(profile, |b| {
        let value = b.constant(SolveValue::real(profile, 1.0), at(1))?;
        b.check_finite(value, SolveFiniteCheck::Derivative, at(2))
    })
    .unwrap();
    for target in [SolveFunctionTarget::CFmi, SolveFunctionTarget::Wasm] {
        let error = target.admit_finite_domain(&program).unwrap_err();
        assert_eq!(error.operation(), 1);
        assert!(error.region_path().is_empty());
        assert_eq!(error.provenance(), at(2));
        assert_eq!(error.opcode(), "check_finite");
    }
}

#[test]
fn target_domain_refuses_an_unselected_nested_guard_with_its_region_path() {
    let profile = SolvePureCallTable::default().arithmetic();
    let program = TypedProgram::construct(profile, |b| {
        let condition = b.constant(SolveValue::boolean(true), at(1))?;
        b.conditional(
            condition,
            &[],
            Vec::new(),
            at(2),
            |_, _, _| Ok(()),
            |arm, _, _| {
                let value = arm.constant(SolveValue::real(profile, 1.0), at(3))?;
                arm.check_finite(value, SolveFiniteCheck::Derivative, at(4))
            },
        )?;
        Ok(())
    })
    .unwrap();
    for target in [SolveFunctionTarget::CFmi, SolveFunctionTarget::Wasm] {
        let error = target.admit_finite_domain(&program).unwrap_err();
        assert_eq!(error.operation(), 1);
        assert_eq!(error.region_path(), &[(1, 1)]);
        assert_eq!(error.provenance(), at(4));
    }
}

#[test]
fn target_domain_admission_borrows_the_exact_unguarded_ieee_program() {
    let profile = SolvePureCallTable::default().arithmetic();
    let program = TypedProgram::construct(profile, |b| {
        b.constant(SolveValue::real(profile, f64::INFINITY), at(1))?;
        Ok(())
    })
    .unwrap();
    let before = serde_json::to_value(&program).unwrap();
    for target in [SolveFunctionTarget::CFmi, SolveFunctionTarget::Wasm] {
        let admitted = target.admit_finite_domain(&program).unwrap();
        assert!(std::ptr::eq(admitted.program(), &program));
        assert_eq!(admitted.target(), target);
    }
    assert_eq!(serde_json::to_value(&program).unwrap(), before);
}

/// A call that hands an assigned record-field state to its owner (#686) has no
/// calling convention in the C FMI and Wasm targets. Both refuse it by name
/// rather than run the call without its states.
#[test]
fn target_domain_refuses_a_call_that_carries_assigned_states() {
    use crate::{SolvePureCallIdentity, SolvePureCallOutput, SolveScalarType, SolveValueType};
    let table = SolvePureCallTable::default();
    let profile = table.arithmetic();
    let real = SolveValueType::scalar(SolveScalarType::real(profile));
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let identity = |value| SolvePureCallIdentity::issued(std::num::NonZeroU64::new(value).unwrap());
    let table = SolvePureCallTable::construct(profile, |table| {
        let reads_state = table.add_owner_with_states(
            identity(1),
            vec![real.clone()],
            vec![SolvePureCallOutput::result(boolean.clone())],
            (vec![real.clone()], Vec::new()),
            at(10),
            |b, _, outputs, states| {
                let present = b.assigned_state_is_present(states[0], at(11))?;
                b.store(outputs[0], present, at(12))
            },
        )?;
        table.add_owner(
            identity(2),
            vec![real.clone()],
            vec![SolvePureCallOutput::result(boolean.clone())],
            at(20),
            |b, inputs, outputs| {
                let value = b.load(inputs[0], at(21))?;
                let state = b.present_assigned_state(value, at(22))?;
                let call =
                    b.emit_call_with_arguments(reads_state, &[value], (&[state], &[]), at(23))?;
                b.store(outputs[0], call.registers()[0], at(24))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let caller = table.owners()[1].body();
    for (target, profile_name) in [
        (SolveFunctionTarget::CFmi, "C FMI"),
        (SolveFunctionTarget::Wasm, "Wasm"),
    ] {
        let error = target.admit_finite_domain(caller).unwrap_err();
        assert_eq!(error.opcode(), "call_assigned_states");
        assert_eq!(error.provenance(), at(23));
        assert!(error.region_path().is_empty());
        assert_eq!(
            error.message(),
            format!(
                "a record field checked where it is read (#686) is not supported by the \
                 {profile_name} execution profile"
            )
        );
        // The owner that only reads the state it was handed issues no such
        // call, so it is admitted.
        assert!(target.admit_finite_domain(table.owners()[0].body()).is_ok());
    }
}
