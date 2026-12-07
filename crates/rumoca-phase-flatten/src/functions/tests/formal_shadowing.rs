use super::*;

#[test]
fn canonicalization_keeps_a_function_formal_that_shadows_a_collected_callable() {
    let mut flat = flat::Model::new();
    let formal_id = rumoca_core::DefId::new(70_001);
    let mut collected = rumoca_core::Function::new("operation", test_span());
    collected.def_id = Some(rumoca_core::DefId::new(70_002));
    flat.add_function(collected);

    let callable_type = rumoca_core::TypeId(70_003);
    let effective = rumoca_core::EffectiveType::new(callable_type, callable_type, vec![])
        .expect("resolved functional parameter type");
    let mut input =
        rumoca_core::FunctionParam::new("operation", "Operation", effective, test_span());
    input.def_id = Some(formal_id);
    input.type_class = Some(rumoca_core::ClassType::Function);
    let mut consumer = rumoca_core::Function::new("consumer", test_span());
    consumer.inputs.push(input);
    consumer.body.push(rumoca_core::Statement::FunctionCall {
        comp: rumoca_core::Reference::from_component_reference(core_structured_comp_ref(&[(
            "operation",
            formal_id,
        )])),
        args: vec![],
        outputs: vec![],
        span: test_span(),
    });
    flat.add_function(consumer);

    canonicalize_collected_function_calls_without_scopes(&mut flat)
        .expect("canonicalize without replacing the formal");
    let body = &flat.functions[&rumoca_core::VarName::new("consumer")].body;
    let [rumoca_core::Statement::FunctionCall { comp, .. }] = body.as_slice() else {
        panic!("expected the functional call");
    };
    assert_eq!(comp.target_def_id(), Some(formal_id));
    assert!(comp.resolved_function().is_none());
}
