use super::*;

fn test_span() -> Span {
    Span::from_offsets(
        rumoca_core::SourceId::from_source_name("flat_variable_test.mo"),
        1,
        2,
    )
}

fn record_instance(name: &str, instance_id: InstanceId) -> RecordInstance {
    let component_ref = ComponentReference::construct(
        false,
        test_span(),
        vec![rumoca_core::ComponentRefPart {
            ident: name.to_string(),
            span: test_span(),
            subs: Vec::new(),
            def_id: DefId::new(3),
        }],
    )
    .expect("record fixture carries its declaration identity");
    RecordInstance {
        instance_id,
        component_ref,
        source_span: test_span(),
        effective_type_id: TypeId::new(9),
        type_name: "R".to_string(),
        type_def_id: DefId::new(4),
        dims: Vec::new(),
    }
}

#[test]
fn flat_variable_shape_size_preserves_zero_sized_arrays() {
    let variable = Variable {
        name: VarName::new("x"),
        dims: vec![0, 3],
        ..Variable::empty_with_span(test_span())
    };

    assert_eq!(variable.shape_size(), Ok(0));
}

#[test]
fn flat_variable_shape_contract_rejects_negative_dims() {
    let variable = Variable {
        name: VarName::new("x"),
        dims: vec![2, -1],
        ..Variable::empty_with_span(test_span())
    };

    assert_eq!(
        variable.validate_shape_contract(),
        Err(VariableShapeContractError::NegativeDimension {
            variable: VarName::new("x"),
            dimension: -1,
            span: test_span(),
        })
    );
}

#[test]
fn flat_model_shape_contract_rejects_key_name_mismatch() {
    let mut model = Model::new();
    model.add_variable(
        VarName::new("key"),
        Variable {
            name: VarName::new("stored"),
            ..Variable::empty_with_span(test_span())
        },
    );

    assert_eq!(
        model.validate_shape_contract(),
        Err(ModelShapeContractError::VariableKeyNameMismatch {
            key: VarName::new("key"),
            name: VarName::new("stored"),
            span: test_span(),
        })
    );
}

#[test]
fn add_function_assigns_stable_distinct_exposure_identities() {
    let mut model = Model::new();
    let mut a = Function::new("Pkg.A.f", test_span());
    a.instance_id = Some(FunctionInstanceId::new(99));
    let mut b = Function::new("Pkg.B.f", test_span());
    b.instance_id = Some(FunctionInstanceId::new(99));
    model.add_function(a);
    model.add_function(b);

    let a_id = model.functions[&VarName::new("Pkg.A.f")]
        .instance_id
        .expect("first exposure identity");
    let b_id = model.functions[&VarName::new("Pkg.B.f")]
        .instance_id
        .expect("second exposure identity");
    assert_ne!(a_id, b_id);

    model.add_function(Function::new("Pkg.A.f", test_span()));
    assert_eq!(
        model.functions[&VarName::new("Pkg.A.f")].instance_id,
        Some(a_id),
        "replacing an exposed definition must preserve its identity"
    );
}

#[test]
fn flat_model_shape_contract_rejects_missing_function_instance_identity() {
    let mut model = Model::new();
    let function = Function::new("Pkg.f", test_span());
    model.functions.insert(function.name.clone(), function);

    assert_eq!(
        model.validate_shape_contract(),
        Err(ModelShapeContractError::MissingFunctionInstanceId {
            function: VarName::new("Pkg.f"),
            span: test_span(),
        })
    );
}

#[test]
fn flat_model_shape_contract_rejects_duplicate_function_instance_identity() {
    let mut model = Model::new();
    for name in ["Pkg.A.f", "Pkg.B.f"] {
        let mut function = Function::new(name, test_span());
        function.instance_id = Some(FunctionInstanceId::new(7));
        model.functions.insert(function.name.clone(), function);
    }

    assert_eq!(
        model.validate_shape_contract(),
        Err(ModelShapeContractError::DuplicateFunctionInstanceId {
            instance_id: FunctionInstanceId::new(7),
            first: VarName::new("Pkg.A.f"),
            second: VarName::new("Pkg.B.f"),
            span: test_span(),
        })
    );
}

#[test]
fn flat_model_shape_contract_rejects_duplicate_variable_instance_identity() {
    let span = Span::from_offsets(
        rumoca_core::SourceId::from_source_name("flat_instance_identity_test.mo"),
        1,
        2,
    );
    let mut model = Model::new();
    for name in ["first", "second"] {
        let mut variable = Variable::empty_with_span(span);
        variable.name = VarName::new(name);
        variable.instance_id = InstanceId::new(7);
        model.add_variable(variable.name.clone(), variable);
    }
    assert!(matches!(
        model.validate_shape_contract(),
        Err(ModelShapeContractError::DuplicateVariableInstanceId {
            instance_id,
            first,
            second,
            ..
        }) if instance_id == InstanceId::new(7)
            && first == VarName::new("first")
            && second == VarName::new("second")
    ));
}

#[test]
fn flat_model_shape_contract_rejects_unset_variable_instance_identity() {
    let mut model = Model::new();
    let mut variable = Variable::empty_with_span(test_span());
    variable.name = VarName::new("x");
    model.add_variable(variable.name.clone(), variable);

    assert_eq!(
        model.validate_shape_contract(),
        Err(ModelShapeContractError::MissingVariableInstanceId {
            variable: VarName::new("x"),
            span: test_span(),
        })
    );
}

#[test]
fn flat_model_shape_contract_rejects_unset_record_instance_identity() {
    let mut model = Model::new();
    model.record_instances.insert(
        VarName::new("r"),
        record_instance("r", InstanceId::default()),
    );

    assert_eq!(
        model.validate_shape_contract(),
        Err(ModelShapeContractError::MissingRecordInstanceId {
            record: VarName::new("r"),
            span: test_span(),
        })
    );
}

#[test]
fn flat_model_shape_contract_rejects_duplicate_record_instance_identity() {
    let mut model = Model::new();
    for name in ["first", "second"] {
        model.record_instances.insert(
            VarName::new(name),
            record_instance(name, InstanceId::new(5)),
        );
    }

    assert_eq!(
        model.validate_shape_contract(),
        Err(ModelShapeContractError::DuplicateRecordInstanceId {
            instance_id: InstanceId::new(5),
            first: VarName::new("first"),
            second: VarName::new("second"),
            span: test_span(),
        })
    );
}

#[test]
fn flat_model_shape_contract_accepts_allocated_variable_and_record_identities() {
    let mut model = Model::new();
    let mut variable = Variable::empty_with_span(test_span());
    variable.name = VarName::new("r.field");
    variable.instance_id = InstanceId::new(2);
    model.add_variable(variable.name.clone(), variable);
    model
        .record_instances
        .insert(VarName::new("r"), record_instance("r", InstanceId::new(1)));

    assert_eq!(model.validate_shape_contract(), Ok(()));
}

#[test]
fn materialized_occurrences_extend_the_transferred_identity_space() {
    let mut model = Model::new();
    model.instance_relations.insert(
        InstanceId::new(4),
        InstanceRelation {
            owner: None,
            declaration: Some(DefId::new(1)),
            indices: Box::default(),
            kind: InstanceKind::Class,
        },
    );

    let first = model.materialize_instance(InstanceRelation {
        owner: Some(InstanceId::new(4)),
        declaration: Some(DefId::new(2)),
        indices: Box::default(),
        kind: InstanceKind::Materialized,
    });
    let second = model.materialize_instance(InstanceRelation {
        owner: Some(InstanceId::new(4)),
        declaration: Some(DefId::new(3)),
        indices: Box::default(),
        kind: InstanceKind::Materialized,
    });

    assert_eq!(first, InstanceId::new(5));
    assert_eq!(second, InstanceId::new(6));
    assert!(!first.is_unset() && !second.is_unset());
    assert_eq!(model.instance_relations.len(), 3);
    assert_eq!(
        model.instance_relations[&first].declaration,
        Some(DefId::new(2))
    );
}

#[test]
fn materialized_occurrences_are_allocated_from_one_in_an_empty_graph() {
    let mut model = Model::new();

    let instance_id = model.materialize_instance(InstanceRelation {
        owner: None,
        declaration: Some(DefId::new(7)),
        indices: Box::default(),
        kind: InstanceKind::Materialized,
    });

    assert_eq!(instance_id, InstanceId::new(1));
    assert!(!instance_id.is_unset());
}

#[test]
fn finalized_effective_identity_is_interned_from_the_complete_occurrence_shape() {
    let mut model = Model::new();
    let scalar_type = TypeId::new(10);
    model.effective_types.insert(
        scalar_type,
        EffectiveType::new(TypeId::new(3), TypeId::new(3), []).unwrap(),
    );

    let mut scalar = Variable::empty_with_span(test_span());
    scalar.instance_id = InstanceId::new(1);
    scalar.name = VarName::new("scalar");
    scalar.type_id = scalar_type;
    model.add_variable(scalar.name.clone(), scalar);

    let mut array = Variable::empty_with_span(test_span());
    array.instance_id = InstanceId::new(2);
    array.name = VarName::new("late_array");
    array.type_id = scalar_type;
    array.dims = vec![2];
    model.add_variable(array.name.clone(), array);

    assert!(matches!(
        model.validate(),
        Err(ModelShapeContractError::EffectiveTypeShapeMismatch { .. })
    ));
    model.finalize_effective_type_shapes().unwrap();

    let scalar = &model.variables[&VarName::new("scalar")];
    let array = &model.variables[&VarName::new("late_array")];
    assert_ne!(scalar.type_id, array.type_id);
    assert_eq!(model.effective_types[&array.type_id].dimensions(), [2]);
    assert_eq!(model.validate(), Ok(()));
}

#[test]
fn flat_model_shape_contract_propagates_function_param_shape_errors() {
    let mut model = Model::new();
    let mut function = Function::new("Pkg.f", Span::DUMMY);
    let effective_type = rumoca_core::EffectiveType::new(TypeId::new(11), TypeId::new(1), vec![2])
        .expect("fixture type is valid");
    function.add_output(
        rumoca_core::FunctionParam::new("y", "Real", effective_type, test_span())
            .with_shape_expr(vec![Subscript::index(-1, test_span())]),
    );
    model.add_function(function);

    assert!(matches!(
        model.validate_shape_contract(),
        Err(ModelShapeContractError::Function(
            rumoca_core::FunctionShapeContractError::Param { .. }
        ))
    ));
}
