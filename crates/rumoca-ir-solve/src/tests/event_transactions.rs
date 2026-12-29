use super::*;

fn event_transaction_fixture_with_table() -> (EventTransactionProgram, SolvePureCallTable) {
    let arithmetic = SolveArithmeticProfile::construct(
        SolveRealFormat::Binary64,
        SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
    );
    let tensor = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![2]).unwrap();
    let mut table = SolvePureCallTable::builder(arithmetic);
    let owner = table
        .add_owner(
            SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![tensor.clone()],
            vec![
                SolvePureCallOutput::result(tensor.clone()),
                SolvePureCallOutput::assertion_predicate(),
            ],
            fixture_span(),
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], fixture_span())?;
                builder.store(outputs[0], value, fixture_span())?;
                let predicate = builder.constant(SolveValue::boolean(true), fixture_span())?;
                builder.store(outputs[1], predicate, fixture_span())
            },
        )
        .unwrap();
    let transaction = EventTransactionProgram::checked(
        EventTransactionConstruction {
            site: table.call_site(owner).unwrap(),
            inputs: vec![(scalar_slot_p(2), tensor.clone())],
            targets: vec![(
                scalar_slot_p(0),
                tensor,
                EventTransactionActivation::Unclocked,
            )],
            producer_owners: vec![EventTransactionProducerOwner::ScalarRows { start_row: 0 }],
            assertions: vec![SolveEventAction {
                kind: SolveEventActionKind::Assert,
                message: SolveEventMessage {
                    parts: vec![SolveEventMessagePart::Text("checked".to_string())],
                },
                span: fixture_span(),
                origin: "source".to_string(),
                clock_owner: None,
                assertion_projection: None,
            }],
            assertion_action_indices: vec![vec![0]],
            statement_count: 2,
            clock_owners: Vec::new(),
        },
        fixture_provenance(),
    )
    .expect("one aggregate input and atomic target form a transaction");
    (transaction, table.finish())
}

pub(super) fn event_transaction_fixture() -> EventTransactionProgram {
    event_transaction_fixture_with_table().0
}

#[test]
fn event_transaction_owns_compact_typed_storage_ranges() {
    let transaction = event_transaction_fixture();
    assert_eq!(transaction.inputs().len(), 1);
    assert_eq!(transaction.inputs()[0].source(), scalar_slot_p(2));
    assert_eq!(transaction.inputs()[0].value_type().scalar_count(), 2);
    assert_eq!(transaction.targets().len(), 1);
    assert_eq!(transaction.targets()[0].base(), scalar_slot_p(0));
    assert_eq!(transaction.statement_count(), 2);
    assert_eq!(transaction.assertion_count(), 1);
}

#[test]
fn event_transaction_wire_rejects_a_forged_target_type() {
    let (transaction, table) = event_transaction_fixture_with_table();
    let _scope = table.enter_wire_scope();
    let mut wire = serde_json::to_value(transaction).unwrap();
    wire["targets"][0]["value_type"]["dimensions"] = serde_json::json!([3]);
    wire["targets"][0]["value_type"]["scalar_count"] = serde_json::json!(3);
    let error = serde_json::from_value::<EventTransactionProgram>(wire).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("typed call outputs do not match atomic targets"),
        "wire replay derives the target interface from its issued site: {error}"
    );
}

#[test]
fn event_transaction_wire_rejects_interface_claims_on_its_site() {
    let (transaction, table) = event_transaction_fixture_with_table();
    let _scope = table.enter_wire_scope();
    let mut wire = serde_json::to_value(transaction).unwrap();
    wire["site"]["outputs"] = serde_json::json!([]);
    let error = serde_json::from_value::<EventTransactionProgram>(wire).unwrap_err();
    assert!(
        error.to_string().contains("unknown field `outputs`"),
        "a site is its owner id and nothing else: {error}"
    );
}

#[test]
fn event_transaction_wire_requires_complete_producer_and_action_projections() {
    let (transaction, table) = event_transaction_fixture_with_table();
    let _scope = table.enter_wire_scope();
    let mut missing_owner = serde_json::to_value(&transaction).unwrap();
    missing_owner["producer_owners"] = serde_json::json!([]);
    let owner_error = serde_json::from_value::<EventTransactionProgram>(missing_owner).unwrap_err();
    assert!(
        owner_error
            .to_string()
            .contains("producer projections do not cover the complete target tuple")
    );

    let mut missing_action = serde_json::to_value(&transaction).unwrap();
    missing_action["assertion_action_indices"][0] = serde_json::json!([]);
    let action_error =
        serde_json::from_value::<EventTransactionProgram>(missing_action).unwrap_err();
    assert!(
        action_error
            .to_string()
            .contains("one assertion predicate has no event-action projection")
    );
}

#[test]
fn solve_model_wire_rejects_a_forged_event_transaction_call_owner() {
    let (transaction, pure_calls) = event_transaction_fixture_with_table();
    let solve_layout = SolveLayout {
        variable_storage_runs: vec![SolveVariableStorageRun {
            base: scalar_slot_p(0),
            scalar_count: 2,
            role: SolveVariableStorageRole::DiscreteReal,
            value_kind: SolveVariableValueKind::Real,
        }],
        variable_declarations: vec![SolveVariableDeclaration::new(
            SolveVariableStorageRole::DiscreteReal,
            SolveVariableValueKind::Real,
        )],
        compiled_parameter_len: 6,
        discrete_real_scalar_names: vec!["x[1]".into(), "x[2]".into()],
        pre_param_bindings: vec![
            PreParamBinding {
                dest_p_index: 4,
                source: PreParamSource::P { index: 0 },
                clock_schedule: None,
            },
            PreParamBinding {
                dest_p_index: 5,
                source: PreParamSource::P { index: 1 },
                clock_schedule: None,
            },
        ],
        ..SolveLayout::default()
    };
    let discrete = DiscreteSolveSystem {
        rhs: ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 0.0 },
                LinearOp::StoreOutput { src: 0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_provenance(),
        )
        .unwrap(),
        update_targets: vec![scalar_slot_p(0), scalar_slot_p(1)],
        row_roles: vec![DiscreteRowRole::Equation; 2],
        pre_modes: vec![DiscreteEventPreMode::FollowCurrent; 2],
        observation_refresh: vec![false; 2],
        integrator_history_effects: vec![IntegratorHistoryEffect::Preserve; 2],
        clock_owners: vec![None; 2],
        event_iteration_plan: EventIterationPlan::new(vec![EventIterationRun {
            variable: 0,
            pre_binding_start: 0,
            owner: EventIterationOwner::EventTransaction {
                program_index: 0,
                target_index: 0,
            },
        }]),
        event_transactions: vec![transaction.clone()],
        ..DiscreteSolveSystem::default()
    };
    let events = SolveEventPartition {
        actions: transaction.assertions().to_vec(),
        action_conditions: ScalarProgramBlock::with_source_span(
            vec![vec![
                LinearOp::Const { dst: 0, value: 0.0 },
                LinearOp::StoreOutput { src: 0 },
            ]],
            fixture_provenance(),
        )
        .unwrap(),
        ..SolveEventPartition::default()
    };
    let model = SolveModel {
        problem: SolveProblem {
            layout: VarLayout::from_parts(IndexMap::new(), 0, 6),
            solve_layout,
            discrete,
            events,
            ..SolveProblem::default()
        },
        pure_calls,
        ..SolveModel::default()
    };
    model
        .validate()
        .expect("fixture has one exact issued owner");

    let _scope = model.pure_calls.enter_wire_scope();
    let mut wire = serde_json::to_value(&model.problem).unwrap();
    wire["discrete"]["event_transactions"][0]["site"]["owner"] = serde_json::json!(1);
    let error = serde_json::from_value::<SolveProblem>(wire).unwrap_err();
    assert!(
        error.to_string().contains("unknown owner 1"),
        "wire replay must resolve the exact model-level owner link: {error}"
    );
}
