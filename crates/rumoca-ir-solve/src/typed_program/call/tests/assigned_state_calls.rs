//! The wire form of a call that carries assigned states (#686).
use super::*;

/// Owner 1 reads the state it is handed and hands it back; owner 2 calls it.
fn state_call_table() -> SolvePureCallTable {
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    SolvePureCallTable::construct(profile(), |table| {
        let reads_state = table.add_owner_with_states(
            identity(1),
            vec![real.clone()],
            vec![SolvePureCallOutput::result(boolean.clone())],
            (vec![real.clone()], vec![real.clone()]),
            span(0),
            |builder, _, outputs, states| {
                let present = builder.assigned_state_is_present(states[0], span(1))?;
                builder.store_assigned_state(0, states[0], span(2))?;
                builder.store(outputs[0], present, span(3))
            },
        )?;
        table.add_owner(
            identity(2),
            vec![real],
            vec![
                SolvePureCallOutput::result(boolean.clone()),
                SolvePureCallOutput::result(boolean),
            ],
            span(4),
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], span(5))?;
                let state = builder.present_assigned_state(value, span(6))?;
                let call = builder.emit_call_with_arguments(
                    reads_state,
                    &[value],
                    (&[state], &[]),
                    span(7),
                )?;
                let back = builder.assigned_state_is_present(call.states()[0], span(8))?;
                builder.store(outputs[0], call.registers()[0], span(9))?;
                builder.store(outputs[1], back, span(10))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// The caller's call in its wire form.
fn call_operation(wire: &mut serde_json::Value) -> &mut serde_json::Value {
    wire["owners"][1]["body"]["operations"]
        .as_array_mut()
        .unwrap()
        .iter_mut()
        .map(|operation| &mut operation["operation"])
        .find(|operation| operation["operation"] == "call")
        .expect("the caller's call")
}

#[test]
fn a_call_that_carries_states_replays_from_its_wire() {
    let table = state_call_table();
    let wire = serde_json::to_value(&table).unwrap();
    assert_eq!(
        serde_json::from_value::<SolvePureCallTable>(wire).unwrap(),
        table
    );
}

/// Both state lists are part of the wire form: a call without one is refused,
/// not read as a call that carries none.
#[test]
fn a_call_without_its_state_lists_is_refused() {
    for field in ["state_arguments", "state_destinations"] {
        let mut wire = serde_json::to_value(state_call_table()).unwrap();
        call_operation(&mut wire)
            .as_object_mut()
            .unwrap()
            .remove(field)
            .expect("the call writes both state lists");
        let error = serde_json::from_value::<SolvePureCallTable>(wire).unwrap_err();
        assert!(
            error
                .to_string()
                .contains(&format!("missing field `{field}`")),
            "{error}"
        );
    }
}

/// A wire that drops the states a call hands over, or names another
/// destination for the one it returns, is not the call that was issued.
#[test]
fn a_call_with_other_states_is_refused() {
    let mut dropped = serde_json::to_value(state_call_table()).unwrap();
    call_operation(&mut dropped)["state_arguments"] = serde_json::json!([]);
    assert!(serde_json::from_value::<SolvePureCallTable>(dropped).is_err());
    let mut forged = serde_json::to_value(state_call_table()).unwrap();
    call_operation(&mut forged)["state_destinations"] = serde_json::json!([0]);
    assert!(serde_json::from_value::<SolvePureCallTable>(forged).is_err());
}

#[test]
fn call_table_requires_explicit_runtime_tensor_arguments() {
    let table = state_call_table();
    let mut wire = serde_json::to_value(&table).unwrap();
    assert_eq!(
        call_operation(&mut wire)["runtime_arguments"],
        serde_json::json!([])
    );
    assert_eq!(
        serde_json::from_value::<SolvePureCallTable>(wire.clone()).unwrap(),
        table
    );
    call_operation(&mut wire)
        .as_object_mut()
        .unwrap()
        .remove("runtime_arguments");
    let error = serde_json::from_value::<SolvePureCallTable>(wire).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("missing field `runtime_arguments`"),
        "{error}"
    );
}
