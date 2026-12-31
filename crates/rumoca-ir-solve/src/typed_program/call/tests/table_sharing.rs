use super::*;
use crate::SolveBinaryOperator;

fn table(operator: SolveBinaryOperator) -> SolvePureCallTable {
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    SolvePureCallTable::construct(profile(), |table| {
        table.add_owner(
            identity(1),
            vec![real.clone()],
            vec![SolvePureCallOutput::result(real)],
            span(0),
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], span(1))?;
                let value = builder.binary(operator, value, value, span(2))?;
                builder.store(outputs[0], value, span(3))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn original_eq(left: &SolvePureCallTable, right: &SolvePureCallTable) -> bool {
    left.arithmetic == right.arithmetic && left.owners == right.owners
}

#[test]
fn immutable_table_clone_shares_complete_read_only_owner_storage() {
    let original = table(SolveBinaryOperator::Add);
    let cloned = original.clone();
    assert!(original.shares_table_owner(&cloned));
    assert!(!original.shares_table_owner(&table(SolveBinaryOperator::Add)));
    let replay: SolvePureCallTable =
        serde_json::from_value(serde_json::to_value(&original).unwrap()).unwrap();
    assert!(!original.shares_table_owner(&replay));
    assert!(Arc::ptr_eq(
        &original.immutable_lineage,
        &cloned.immutable_lineage
    ));
    assert!(Arc::ptr_eq(&original.owners, &cloned.owners));
    assert!(Arc::ptr_eq(&original.groups, &cloned.groups));
    assert!(std::ptr::eq(
        original.owners()[0].body(),
        cloned.owners()[0].body()
    ));
    assert_eq!(original == cloned, original_eq(&original, &cloned));
}

#[test]
fn independent_and_replayed_tables_use_full_structural_equality() {
    let original = table(SolveBinaryOperator::Add);
    let independent = table(SolveBinaryOperator::Add);
    let wire = serde_json::to_string(&original).unwrap();
    assert!(!wire.contains("immutable_lineage"));
    let replayed: SolvePureCallTable = serde_json::from_str(&wire).unwrap();
    for other in [&independent, &replayed] {
        assert!(!Arc::ptr_eq(
            &original.immutable_lineage,
            &other.immutable_lineage
        ));
        assert_eq!(original == *other, original_eq(&original, other));
        assert_eq!(serde_json::to_string(other).unwrap(), wire);
    }
    let default = SolvePureCallTable::default();
    let other_default = SolvePureCallTable::default();
    assert!(!Arc::ptr_eq(
        &default.immutable_lineage,
        &other_default.immutable_lineage
    ));
    assert_eq!(
        default == other_default,
        original_eq(&default, &other_default)
    );
}

#[test]
fn identical_owner_identity_does_not_accept_changed_helper_body() {
    let add = table(SolveBinaryOperator::Add);
    let subtract = table(SolveBinaryOperator::Subtract);
    assert_eq!(add.owners[0].id, subtract.owners[0].id);
    assert_eq!(add.owners[0].identity, subtract.owners[0].identity);
    assert!(!original_eq(&add, &subtract));
    assert_ne!(add, subtract);
    let replayed: SolvePureCallTable =
        serde_json::from_str(&serde_json::to_string(&subtract).unwrap()).unwrap();
    assert_eq!(add == replayed, original_eq(&add, &replayed));
}

#[test]
fn shared_lineage_does_not_bypass_arithmetic_profile_guard() {
    let original = table(SolveBinaryOperator::Add);
    // Internal adversarial fixture changes only the independent profile field.
    // No public owner constructor can reuse a lineage for changed bodies.
    let mut altered = original.clone();
    altered.arithmetic = SolveArithmeticProfile::construct(
        SolveRealFormat::Binary64,
        SolveIntegerDomain::construct(-10, 10).unwrap(),
    );
    assert!(Arc::ptr_eq(
        &original.immutable_lineage,
        &altered.immutable_lineage
    ));
    assert_eq!(original == altered, original_eq(&original, &altered));
    assert_ne!(original, altered);
}

/// A synthetic owner, then a declared body and an independent invocation of
/// it, checking construction's refusals on the way.
fn declared_and_invoked() -> SolvePureCallTable {
    let real = SolveValueType::scalar(SolveScalarType::real(profile()));
    let foreign = table(SolveBinaryOperator::Add).owners()[0].call_site();
    let declaration = span(6);
    SolvePureCallTable::construct(profile(), |table| {
        let synthetic = add_passthrough_owner(table, identity(1), &real, span(0))?;
        let synthetic = table.call_site(synthetic).unwrap();
        assert!(matches!(
            table.add_invocation_of(&foreign, identity(2), span(0)),
            Err(SolveProgramConstructionError::UnknownCallOwner { .. })
        ));
        assert!(matches!(
            table.add_invocation_of(&synthetic, identity(2), span(1)),
            Err(SolveProgramConstructionError::InvalidCallInterface { .. })
        ));
        let owner = table.add_owner(
            identity(2),
            vec![real.clone()],
            vec![SolvePureCallOutput::result(real)],
            SolvePureCallProvenance::declared(span(1), declaration),
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], declaration)?;
                builder.store(outputs[0], value, declaration)
            },
        )?;
        let first = table.call_site(owner).unwrap();
        assert!(matches!(
            table.add_invocation_of(&first, identity(3), Span::DUMMY),
            Err(SolveProgramConstructionError::MissingProvenance)
        ));
        let second = table.add_invocation_of(&first, identity(3), span(2))?;
        assert_ne!(first.owner(), second.owner());
        assert!(!Arc::ptr_eq(&first.0.proof_issuer, &second.0.proof_issuer));
        assert!(Arc::ptr_eq(&first.0.facts, &second.0.facts));
        Ok(())
    })
    .unwrap()
}

fn from_wire(wire: serde_json::Value) -> Result<SolvePureCallTable, serde_json::Error> {
    serde_json::from_value::<SolvePureCallTableWire>(wire).map(SolvePureCallTable::from_wire)
}

#[test]
fn a_shared_body_keeps_separate_invocation_proofs() {
    let declaration = span(6);
    let table = declared_and_invoked();
    let [_, first, second] = table.owners() else {
        panic!("expected a synthetic owner and two invocations");
    };
    assert_eq!(first.provenance(), span(1));
    assert_eq!(second.provenance(), span(2));
    assert_eq!(table.shared_body_source(second.id()), Some(first.id()));
    assert_eq!(second.body().slots()[0].provenance(), declaration);
    assert!(std::ptr::eq(first.body(), second.body()));
    assert!(std::ptr::eq(
        first.directional().unwrap().body(),
        second.directional().unwrap().body()
    ));
    let wire = serde_json::to_value(table.to_wire()).unwrap();
    let replay = from_wire(wire.clone()).unwrap();
    assert_eq!(replay, table);
    assert_eq!(replay.shared_body_source(second.id()), Some(first.id()));
    assert_eq!(format!("{replay:?}"), format!("{table:?}"));
    // The invocation writes no body; replay issues it as a clone of its
    // source, so it shares the body and directional body as construction did.
    assert!(wire["owners"][1].get("body").is_some());
    assert!(wire["owners"][2].get("body").is_none());
    let [_, first, second] = replay.owners() else {
        panic!("expected a synthetic owner and two invocations");
    };
    assert!(std::ptr::eq(first.body(), second.body()));
    assert!(std::ptr::eq(
        first.directional().unwrap().body(),
        second.directional().unwrap().body()
    ));
    assert_eq!(serde_json::to_value(replay.to_wire()).unwrap(), wire);
    // A replayed owner shares only an earlier declared body it repeats.
    for (owner, source) in [(2, 0), (1, 2), (2, 3)] {
        let mut forged = wire.clone();
        forged["owners"][owner]["body_source"] = serde_json::json!(source);
        assert!(
            from_wire(forged).is_err(),
            "owner {owner} cannot share the body of {source}"
        );
    }
    // One representation: an invocation that also writes a body, an owner
    // with neither a body nor a source, and an invocation whose interface
    // differs from its source's are refused.
    let mut both = wire.clone();
    both["owners"][2]["body"] = wire["owners"][1]["body"].clone();
    let mut neither = wire.clone();
    neither["owners"][2]["body_source"] = serde_json::Value::Null;
    let mut interface = wire.clone();
    interface["owners"][2]["inputs"] = serde_json::json!([]);
    for (case, forged) in [
        ("both", both),
        ("neither", neither),
        ("interface", interface),
    ] {
        assert!(from_wire(forged).is_err(), "{case}");
    }
}

/// The table's own serde is the complete form, for the views and digests
/// that read a body by owner.
#[test]
fn the_complete_form_writes_every_body_and_replays_invocations_as_clones() {
    let table = declared_and_invoked();
    // Replay checks an invocation's body against its source's and then
    // issues it as a clone, as the wire form does.
    let complete = serde_json::to_value(&table).unwrap();
    assert_eq!(complete["owners"][2]["body"], complete["owners"][1]["body"]);
    let replay_complete: SolvePureCallTable = serde_json::from_value(complete.clone()).unwrap();
    assert_eq!(replay_complete, table);
    assert!(std::ptr::eq(
        replay_complete.owners()[1].body(),
        replay_complete.owners()[2].body()
    ));
    assert_eq!(serde_json::to_value(&replay_complete).unwrap(), complete);
    // Each reader refuses the other form, and a complete-form invocation
    // whose body differs from its source's.
    let wire = serde_json::to_value(table.to_wire()).unwrap();
    assert!(from_wire(complete.clone()).is_err());
    assert!(serde_json::from_value::<SolvePureCallTable>(wire).is_err());
    assert_ne!(complete["owners"][0]["body"], complete["owners"][1]["body"]);
    let mut differing = complete.clone();
    differing["owners"][2]["body"] = complete["owners"][0]["body"].clone();
    assert!(serde_json::from_value::<SolvePureCallTable>(differing).is_err());
}
