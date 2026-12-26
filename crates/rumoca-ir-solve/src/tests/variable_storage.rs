use super::*;

#[test]
fn variable_declaration_replay_rejects_boolean_to_integer_relabel() {
    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.variable_storage_runs[0].role = SolveVariableStorageRole::DiscreteValue;
    problem.solve_layout.variable_storage_runs[0].value_kind = SolveVariableValueKind::Integer;

    let error = problem
        .validate_shape_contract()
        .expect_err("storage metadata cannot relabel the canonical declared value kind");
    assert!(
        error.to_string().contains("immutable declaration"),
        "{error}"
    );
}

#[test]
fn variable_declaration_constructs_only_role_compatible_time_domains() {
    assert_eq!(
        SolveVariableDeclaration::new(
            SolveVariableStorageRole::Parameter,
            SolveVariableValueKind::Real,
        )
        .time_domain(),
        SolveVariableTimeDomain::Static
    );
    assert_eq!(
        SolveVariableDeclaration::new(
            SolveVariableStorageRole::DiscreteReal,
            SolveVariableValueKind::Real,
        )
        .time_domain(),
        SolveVariableTimeDomain::EventDiscrete
    );
    assert_eq!(
        SolveVariableDeclaration::event_discontinuous(
            SolveVariableStorageRole::Output,
            SolveVariableValueKind::Real,
        )
        .expect("a proved Real output may be event-held")
        .time_domain(),
        SolveVariableTimeDomain::EventDiscontinuous
    );
    assert!(
        SolveVariableDeclaration::event_discontinuous(
            SolveVariableStorageRole::State,
            SolveVariableValueKind::Real,
        )
        .is_err(),
        "state storage cannot forge an event-discontinuous declaration"
    );
}

#[test]
fn host_inputs_require_scalar_integer_parameters_with_no_writer() {
    use rumoca_core::initialization_input::InitializationInput;
    let input = SolveVariableDeclaration::from_initialization_input(InitializationInput::ProcessId);
    let mut wire = serde_json::to_value(input).unwrap();
    assert_eq!(
        serde_json::from_value::<SolveVariableDeclaration>(wire.clone()).unwrap(),
        input
    );
    wire["value_kind"] = serde_json::json!("Real");
    assert!(serde_json::from_value::<SolveVariableDeclaration>(wire).is_err());

    let mut problem = event_iteration_contract_fixture();
    problem.solve_layout.parameter_count = 1;
    problem.solve_layout.variable_declarations[0] = input;
    let storage = &mut problem.solve_layout.variable_storage_runs[0];
    storage.role = SolveVariableStorageRole::Parameter;
    storage.value_kind = SolveVariableValueKind::Integer;
    let error = validate_variable_storage_runs(&problem).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("host input has an equation writer"),
        "{error}"
    );
    problem.solve_layout.variable_storage_runs[0].scalar_count = 2;
    let error = validate_variable_storage_runs(&problem).unwrap_err();
    assert!(error.to_string().contains("one parameter slot"), "{error}");
}

#[test]
fn variable_declaration_wire_rejects_forged_time_domain() {
    let problem = event_iteration_contract_fixture();
    let mut wire = serde_json::to_value(problem).expect("fixture Solve problem serializes");
    wire["solve_layout"]["variable_declarations"][0]["time_domain"] =
        serde_json::json!("continuous_time");
    let error = serde_json::from_value::<SolveProblem>(wire)
        .expect_err("wire replay must reject a domain incompatible with discrete storage");
    assert!(
        error.to_string().contains("requires time domain"),
        "{error}"
    );
}
