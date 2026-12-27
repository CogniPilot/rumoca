use super::*;
use rumoca_core::{
    BuiltinFunction, Expression, InstanceId, Literal, OpBinary, Reference, SourceId, Span, Token,
    VarName, Variability,
};

fn span() -> Span {
    Span::from_offsets(SourceId::from_source_name("structural_index.mo"), 0, 1)
}
fn literal(value: Literal) -> Expression {
    Expression::Literal {
        value,
        span: span(),
    }
}
fn reference(name: &str) -> Expression {
    Expression::VarRef {
        name: Reference::new(name),
        subscripts: Vec::new(),
        span: span(),
    }
}
fn parameter(name: &str, binding: Expression) -> flat::Variable {
    flat::Variable {
        name: VarName::new(name),
        instance_id: InstanceId::new(1),
        variability: Variability::Parameter(Token::default()),
        binding: Some(binding),
        ..flat::Variable::empty_with_span(span())
    }
}

#[test]
fn structural_values_refuse_runtime_and_non_evaluable_bindings() {
    let mut model = flat::Model::default();
    let mut value = parameter("k", literal(Literal::Integer(2)));
    model.variables.insert(value.name.clone(), value.clone());
    assert_eq!(try_eval_flat_expr_i64(&reference("k"), &model, 0), Some(2));
    for state in 0..3 {
        value = parameter("k", literal(Literal::Integer(2)));
        match state {
            0 => value.variability = Variability::Empty,
            1 => value.evaluate_refused = true,
            _ => value.fixed = Some(vec![false]),
        }
        model.variables.insert(value.name.clone(), value.clone());
        assert_eq!(try_eval_flat_expr_i64(&reference("k"), &model, 0), None);
        assert_eq!(structural_integer_value(&value, &model), None);
    }
}

#[test]
fn integer_result_uses_language_conversion_and_never_integral_real_coercion() {
    let model = flat::Model::default();
    assert_eq!(
        try_eval_flat_expr_i64(&literal(Literal::Real(1.0)), &model, 0),
        None
    );
    let quotient = Expression::Binary {
        op: OpBinary::Div,
        lhs: Box::new(literal(Literal::Integer(2))),
        rhs: Box::new(literal(Literal::Integer(2))),
        span: span(),
    };
    assert_eq!(try_eval_flat_expr_i64(&quotient, &model, 0), None);
    let conversion = Expression::BuiltinCall {
        function: BuiltinFunction::Integer,
        args: vec![literal(Literal::Real(1.9))],
        span: span(),
    };
    assert_eq!(try_eval_flat_expr_i64(&conversion, &model, 0), Some(1));
}

#[test]
fn fixed_shape_is_available_without_nonparameter_array_values_and_binding_cycles_fail() {
    let mut model = flat::Model::default();
    model.variables.insert(
        VarName::new("x"),
        flat::Variable {
            name: VarName::new("x"),
            instance_id: InstanceId::new(2),
            dims: vec![3, 4],
            ..flat::Variable::empty_with_span(span())
        },
    );
    assert_eq!(
        eval_size_call_i64(&reference("x"), &literal(Literal::Integer(2)), &model, 0),
        Some(4)
    );
    assert_eq!(try_eval_flat_expr_i64(&reference("x"), &model, 0), None);
    model
        .variables
        .insert(VarName::new("k"), parameter("k", reference("k")));
    assert_eq!(try_eval_flat_expr_i64(&reference("k"), &model, 0), None);
}

/// A reference stamped with its instance scope reads a parameter declared in
/// that scope (an attribute modifier written in a two-port reads the
/// two-port's `allowFlowReversal`); one stamped with an unrelated occurrence,
/// such as the port's own class, does not (MLS 3.7 §7.2).
#[test]
fn a_reference_scoped_to_the_declaring_class_reads_the_parameter() {
    let mut model = flat::Model::default();
    let declaring_class = InstanceId::new(22);
    let port_class = InstanceId::new(26);
    let mut allow = parameter("v.allowFlowReversal", literal(Literal::Boolean(false)));
    allow.instance_id = InstanceId::new(24);
    model.variables.insert(allow.name.clone(), allow);
    for (identity, owner, kind) in [
        (
            InstanceId::new(24),
            declaring_class,
            flat::InstanceKind::Materialized,
        ),
        (port_class, InstanceId::new(25), flat::InstanceKind::Class),
    ] {
        model.instance_relations.insert(
            identity,
            flat::InstanceRelation {
                owner: Some(owner),
                declaration: None,
                indices: Box::default(),
                kind,
            },
        );
    }
    let bound = |scope: InstanceId| Expression::If {
        branches: vec![(
            Expression::VarRef {
                name: Reference::new("v.allowFlowReversal").with_instance_id(scope),
                subscripts: Vec::new(),
                span: span(),
            },
            literal(Literal::Real(-1e60)),
        )],
        else_branch: Box::new(literal(Literal::Integer(0))),
        span: span(),
    };
    assert_eq!(
        try_eval_flat_expr_f64(&bound(declaring_class), &model, 0),
        Some(0.0)
    );
    assert_eq!(
        try_eval_flat_expr_f64(&bound(InstanceId::new(24)), &model, 0),
        Some(0.0)
    );
    assert_eq!(try_eval_flat_expr_f64(&bound(port_class), &model, 0), None);
}

/// A vector declared Real is not read as an Integer vector, even when its
/// binding is Integer literals; one declared Integer, or of a type not yet
/// resolved, is.
#[test]
fn an_integer_vector_is_one_declared_integer() {
    let mut model = flat::Model::default();
    let real = rumoca_core::TypeId::new(0);
    let integer = rumoca_core::TypeId::new(1);
    model.predefined_types.real = real;
    model.predefined_types.integer = integer;
    let (real_vector, integer_vector) =
        (rumoca_core::TypeId::new(10), rumoca_core::TypeId::new(11));
    for (id, canonical) in [(real_vector, real), (integer_vector, integer)] {
        let effective = rumoca_core::EffectiveType::new(canonical, canonical, [2]).unwrap();
        model.effective_types.insert(id, effective);
    }
    let binding = Expression::Array {
        elements: vec![literal(Literal::Integer(2)), literal(Literal::Integer(3))],
        kind: rumoca_core::ArrayConstructor::Array,
        span: span(),
    };
    let vector = |name: &str, type_id| flat::Variable {
        dims: vec![2],
        type_id,
        ..parameter(name, binding.clone())
    };
    let cases = [
        ("idx", Some(integer_vector), Some(vec![2, 3])),
        ("unresolved", None, Some(vec![2, 3])),
        ("table", Some(real_vector), None),
    ];
    for (name, type_id, expected) in cases {
        let var = vector(name, type_id.unwrap_or(rumoca_core::TypeId::UNKNOWN));
        model.variables.insert(var.name.clone(), var.clone());
        assert_eq!(structural_integer_vector(&var, &model), expected, "{name}");
        let shared = StructuralValues::new(&model);
        assert_eq!(shared.integer_vector(&var.name), expected, "{name}");
    }
}

/// A scalar declared other than Integer is not read as an Integer, and its
/// binding is not evaluated to learn that: `parameter Boolean passed = run()`
/// binds a whole test run. Integer literals under a Real or Boolean type stand
/// in for such a binding here; one declared Integer, or of a type not yet
/// resolved, is read.
#[test]
fn an_integer_value_is_one_declared_integer() {
    let mut model = flat::Model::default();
    let (real, integer, boolean) = (
        rumoca_core::TypeId::new(0),
        rumoca_core::TypeId::new(1),
        rumoca_core::TypeId::new(2),
    );
    model.predefined_types.real = real;
    model.predefined_types.integer = integer;
    model.predefined_types.boolean = boolean;
    for id in [real, integer, boolean] {
        let effective = rumoca_core::EffectiveType::new(id, id, []).unwrap();
        model.effective_types.insert(id, effective);
    }
    let cases = [
        ("n", Some(integer), Some(3)),
        ("unresolved", None, Some(3)),
        ("x", Some(real), None),
        ("passed", Some(boolean), None),
    ];
    for (name, type_id, expected) in cases {
        let var = flat::Variable {
            type_id: type_id.unwrap_or(rumoca_core::TypeId::UNKNOWN),
            ..parameter(name, literal(Literal::Integer(3)))
        };
        model.variables.insert(var.name.clone(), var.clone());
        assert_eq!(structural_integer_value(&var, &model), expected, "{name}");
        let shared = StructuralValues::new(&model);
        assert_eq!(shared.integer_value(&var.name), expected, "{name}");
    }
}

/// `StructuralValues` evaluates each binding once and gives every variable
/// the same answer as asking afresh, whatever order they are asked in: on a
/// chain `p0 = 1, p1 = p0, …, p9 = p8` the depth limit still ends it at `p7`,
/// and a binding cycle still fails.
#[test]
fn shared_structural_values_answer_as_asking_afresh_in_any_order() {
    let mut model = flat::Model::default();
    let names: Vec<String> = (0..10).map(|i| format!("p{i}")).collect();
    for (i, name) in names.iter().enumerate() {
        let binding = match i {
            0 => literal(Literal::Integer(1)),
            _ => reference(&names[i - 1]),
        };
        model
            .variables
            .insert(VarName::new(name), parameter(name, binding));
    }
    for (name, other) in [("a", "b"), ("b", "a")] {
        model
            .variables
            .insert(VarName::new(name), parameter(name, reference(other)));
    }
    let mut order: Vec<&str> = names.iter().map(String::as_str).chain(["a", "b"]).collect();
    let afresh =
        |name: &str| structural_integer_value(&model.variables[&VarName::new(name)], &model);
    assert_eq!(afresh("p7"), Some(1));
    assert_eq!(afresh("p8"), None);
    assert_eq!(afresh("a"), None);
    for _ in 0..2 {
        let shared = StructuralValues::new(&model);
        for &name in &order {
            assert_eq!(
                shared.integer_value(&VarName::new(name)),
                afresh(name),
                "{name}"
            );
        }
        order.reverse();
    }
}
