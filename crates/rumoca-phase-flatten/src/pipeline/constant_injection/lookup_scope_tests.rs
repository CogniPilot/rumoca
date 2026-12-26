use std::sync::Arc;

use super::{
    collect_component_binding_values, inject_alias_component_package_constants, lookup_with_scope,
    try_eval_const_boolean_with_scope, try_eval_const_flat_expr_with_scope,
    try_eval_const_integer_with_scope, try_eval_structural_equation,
};
use crate::Context;
use rumoca_core::{ClassType, DefId, Literal, OpBinary, Token, Variability};
use rumoca_ir_ast as ast;
use rumoca_ir_ast::{
    ClassDef, ClassDefIndex, Component, ComponentRefPart, ComponentReference, QualifiedName,
};

#[test]
fn subscript_dot_name_does_not_trigger_dotted_suffix_lookup() {
    let mut values: rustc_hash::FxHashMap<String, i64> = rustc_hash::FxHashMap::default();
    values.insert("sys.arr[data.medium]".to_string(), 7);

    assert_eq!(lookup_with_scope("arr[data.medium]", "", &values), None);
}

#[test]
fn subscript_dot_name_still_resolves_with_parent_scope() {
    let mut values: rustc_hash::FxHashMap<String, i64> = rustc_hash::FxHashMap::default();
    values.insert("sys.arr[data.medium]".to_string(), 7);

    assert_eq!(
        lookup_with_scope("arr[data.medium]", "sys", &values),
        Some(7)
    );
}

#[test]
fn scoped_lookup_walks_whole_segments_and_prefers_the_nearest_exposure() {
    let mut values = rustc_hash::FxHashMap::default();
    values.insert("k".to_string(), 1);
    values.insert("a.k".to_string(), 2);
    values.insert("a.b[i.j].k".to_string(), 3);
    values.insert("a.b[i.k".to_string(), 4);
    assert_eq!(lookup_with_scope("k", "a.b[i.j].c", &values), Some(3));
    assert_eq!(lookup_with_scope(".k", ".a..b[i.j].c", &values), Some(3));
    values.remove("a.b[i.j].k");
    assert_eq!(lookup_with_scope("k", "a.b[i.j].c", &values), Some(2));
    assert_eq!(lookup_with_scope("k", "other", &values), Some(1));
    assert_eq!(lookup_with_scope("z", "a", &values), None);
}

fn token(text: &str) -> Token {
    Token {
        text: Arc::from(text.to_string()),
        ..Token::default()
    }
}

fn test_span() -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("constant_injection_test.mo"),
        4,
        20,
    )
}

fn fixture_def_id(name: &str) -> DefId {
    let hash = name.bytes().fold(2_166_136_261_u32, |hash, byte| {
        hash.wrapping_mul(16_777_619) ^ u32::from(byte)
    });
    DefId::new(u64::from(hash.max(1)))
}

fn int_expr(value: i64) -> ast::Expression {
    ast::Expression::Terminal {
        terminal_type: rumoca_ir_ast::TerminalType::UnsignedInteger,
        token: token(&value.to_string()),
        span: test_span(),
    }
}

fn real_expr(value: &str) -> ast::Expression {
    ast::Expression::Terminal {
        terminal_type: rumoca_ir_ast::TerminalType::UnsignedReal,
        token: token(value),
        span: test_span(),
    }
}

fn comp_ref(path: &str) -> ComponentReference {
    ComponentReference {
        local: false,
        parts: crate::path_utils::segments(path)
            .into_iter()
            .map(|part| ComponentRefPart {
                ident: token(part),
                subs: None,
                def_id: Some(fixture_def_id(part)),
            })
            .collect(),
        span: test_span(),
        qualified_display_name: None,
    }
}

fn call_expr(name: &str, args: Vec<ast::Expression>) -> ast::Expression {
    ast::Expression::FunctionCall {
        comp: comp_ref(name),
        args,
        is_partial_application: false,
        span: test_span(),
    }
}

fn field_access_expr(base: &str, field: &str) -> ast::Expression {
    ast::Expression::FieldAccess {
        base: Arc::new(ast::Expression::ComponentReference(comp_ref(base))),
        field: field.to_string(),
        field_def_id: Some(fixture_def_id(field)),
        span: test_span(),
    }
}

fn eq_expr(lhs: ast::Expression, rhs: ast::Expression) -> ast::Expression {
    ast::Expression::Binary {
        op: OpBinary::Eq,
        lhs: Arc::new(lhs),
        rhs: Arc::new(rhs),
        span: rumoca_core::Span::DUMMY,
    }
}

fn simple_equation(lhs: &str, rhs: ast::Expression) -> ast::Equation {
    ast::Equation::Simple {
        lhs: ast::Expression::ComponentReference(comp_ref(lhs)),
        rhs,
    }
}

#[test]
fn component_record_constant_alias_is_visible_under_source_type_name() {
    let mut ctx = Context::new();
    let record_def = DefId::new(1);
    let mut constants = ClassDef {
        def_id: Some(record_def),
        name: token("SpiceConstants"),
        class_type: ClassType::Record,
        ..ClassDef::default()
    };
    constants.components.insert(
        "CKTgmin".to_string(),
        Component {
            name: "CKTgmin".to_string(),
            name_token: token("CKTgmin"),
            type_name: ast::Name::from_string("Real"),
            def_id: ctx.declared_for_test(
                9004,
                crate::pipeline::DeclaredType::Scalar(
                    rumoca_eval_flat::constant::DeclaredScalar::Real,
                ),
            ),
            variability: Variability::Constant(Token::default()),
            binding: Some(real_expr("1e-12")),
            has_explicit_binding: true,
            ..Component::empty_with_span(test_span())
        },
    );

    let mut tree = ast::ClassTree::new();
    tree.definitions
        .classes
        .insert("SpiceConstants".to_string(), constants);
    tree.def_map
        .insert(record_def, "SpiceConstants".to_string());
    tree.name_map
        .insert("SpiceConstants".to_string(), record_def);
    let class_index = ClassDefIndex::from_tree(&tree);
    let alias_comp = Component {
        name: "C".to_string(),
        name_token: token("C"),
        type_name: ast::Name::from_string("SpiceConstants"),
        type_def_id: Some(record_def),
        def_id: ctx.declared_for_test(9005, crate::pipeline::DeclaredType::Other),
        variability: Variability::Constant(Token::default()),
        ..Component::empty_with_span(test_span())
    };

    inject_alias_component_package_constants(
        &tree,
        &class_index,
        "mp",
        "C",
        &alias_comp,
        "Device",
        &mut ctx,
    );

    assert_eq!(
        ctx.constant_values.get("mp.SpiceConstants.CKTgmin"),
        Some(&rumoca_core::Expression::Literal {
            value: Literal::Real(1e-12),
            span: test_span(),
        })
    );
    assert!(ctx.constant_values.contains_key("mp.C.CKTgmin"));
    assert!(!ctx.constant_values.contains_key("mp.CKTgmin"));
}

#[test]
fn const_function_call_preserves_component_reference_scope() {
    let ctx = Context::default();
    let expr = call_expr(
        "Medium.specificEnthalpy_pTX",
        vec![int_expr(1), int_expr(2)],
    );

    let lowered = try_eval_const_flat_expr_with_scope(&expr, &ctx, "").unwrap();

    let rumoca_core::Expression::FunctionCall { name, .. } = lowered else {
        panic!("expected lowered function call");
    };
    let scope = name
        .component_scope()
        .expect("constant lowering must retain component reference scope");
    assert_eq!(
        scope
            .parts()
            .len()
            .checked_sub(2)
            .and_then(|index| scope.parts().get(index))
            .map(|part| part.ident.as_str()),
        Some("Medium")
    );
    assert_eq!(scope.leaf_ident(), Some("specificEnthalpy_pTX"));
}

#[test]
fn const_array_builtin_lowers_to_array_literal() {
    let expr = call_expr("array", vec![real_expr("1.0"), real_expr("2.0")]);

    let lowered = try_eval_const_flat_expr_with_scope(&expr, &Context::new(), "").unwrap();

    let rumoca_core::Expression::Array { elements, .. } = lowered else {
        panic!("array(...) should lower to an array literal");
    };
    assert_eq!(elements.len(), 2);
}

/// A negated compound constant expression stays the operator over its
/// constant operand instead of dropping the whole constant (`-(2 * 3)`).
#[test]
fn const_negation_of_a_compound_operand_keeps_the_operator() {
    let product = ast::Expression::Binary {
        op: OpBinary::Mul,
        lhs: Arc::new(real_expr("2.0")),
        rhs: Arc::new(real_expr("3.0")),
        span: rumoca_core::Span::DUMMY,
    };
    let negated = ast::Expression::Unary {
        op: rumoca_core::OpUnary::Minus,
        rhs: Arc::new(product),
        span: test_span(),
    };

    let lowered = try_eval_const_flat_expr_with_scope(&negated, &Context::new(), "")
        .expect("a negated constant product is a constant expression");
    let rumoca_core::Expression::Unary { op, rhs, .. } = lowered else {
        panic!("the negation of a compound operand stays a unary minus, got {lowered:?}");
    };
    assert_eq!(op, rumoca_core::OpUnary::Minus);
    assert!(matches!(
        *rhs,
        rumoca_core::Expression::Binary {
            op: OpBinary::Mul,
            ..
        }
    ));
}

#[test]
fn const_integer_div_operator_requires_exact_quotient() {
    let expr = ast::Expression::Binary {
        op: OpBinary::Div,
        lhs: Arc::new(int_expr(7)),
        rhs: Arc::new(int_expr(2)),
        span: rumoca_core::Span::DUMMY,
    };

    assert_eq!(
        try_eval_const_integer_with_scope(&expr, &Context::new(), ""),
        None
    );
}

#[test]
fn const_integer_div_builtin_remains_truncating() {
    let expr = call_expr("div", vec![int_expr(7), int_expr(2)]);

    assert_eq!(
        try_eval_const_integer_with_scope(&expr, &Context::new(), ""),
        Some(3)
    );
}

#[test]
fn size_call_maps_qualified_class_member_to_instance_scope() {
    let mut ctx = Context::new();
    ctx.values.dimensions_mut().insert(
        "adaptor.filter[1].transferFunction[1].a".to_string(),
        vec![2],
    );
    let expr = call_expr(
        "size",
        vec![
            ast::Expression::ComponentReference(comp_ref(
                "Modelica.Blocks.Continuous.TransferFunction.a",
            )),
            int_expr(1),
        ],
    );

    assert_eq!(
        try_eval_const_integer_with_scope(&expr, &ctx, "adaptor.filter[1].transferFunction[1]"),
        Some(2)
    );
}

#[test]
fn const_field_access_resolves_package_constant_value() {
    let mut ctx = Context::new();
    ctx.values
        .reals_mut()
        .insert("Modelica.Constants.eps".to_string(), 2.0e-16);
    let expr = field_access_expr("Modelica.Constants", "eps");

    assert_eq!(
        try_eval_const_flat_expr_with_scope(&expr, &ctx, ""),
        Some(rumoca_core::Expression::Literal {
            value: rumoca_core::Literal::Real(2.0e-16),
            span: test_span(),
        })
    );
}

#[test]
fn component_binding_collection_uses_only_structural_components() {
    let mut flat = rumoca_ir_flat::Model::new();
    for (name, variability, value) in [
        ("M.x", Variability::Empty, 1.0),
        ("M.p", Variability::Parameter(Token::default()), 2.0),
    ] {
        let name = rumoca_core::VarName::new(name);
        flat.add_variable(
            name.clone(),
            rumoca_ir_flat::Variable {
                name,
                variability,
                binding: Some(rumoca_core::Expression::Literal {
                    value: Literal::Real(value),
                    span: test_span(),
                }),
                ..rumoca_ir_flat::Variable::empty_with_span(test_span())
            },
        );
    }
    let mut eval_ctx = rumoca_eval_flat::constant::EvalContext::default();
    collect_component_binding_values(&flat, &mut eval_ctx);
    assert!(eval_ctx.get("M.x").is_none());
    assert!(eval_ctx.get("M.p").is_some());
}

#[test]
fn const_flat_expr_accepts_enum_literal_component_ref() {
    let path = "Modelica.Electrical.Digital.Interfaces.Logic.'U'";
    let component_ref = comp_ref(path);
    let expected_reference = rumoca_core::Reference::with_component_reference(
        path,
        super::core_component_reference_from_ast(&component_ref)
            .expect("the fixture gives every path segment a declaration identity"),
    );
    let expr = ast::Expression::ComponentReference(component_ref.clone());

    let evaluated = try_eval_const_flat_expr_with_scope(&expr, &Context::new(), "");
    assert_eq!(
        evaluated,
        Some(rumoca_core::Expression::VarRef {
            name: expected_reference,
            subscripts: vec![],
            span: test_span(),
        })
    );
    let Some(rumoca_core::Expression::VarRef { name, .. }) = evaluated else {
        panic!("enum literal remains a source reference");
    };
    assert!(!name.is_generated());
    assert_eq!(
        name.component_ref()
            .expect("source enum literal retains its structured identity")
            .target_def_id(),
        component_ref
            .target_def_id()
            .expect("resolved fixture enum literal has an exact target")
    );
}

#[test]
fn unresolved_enum_literal_is_not_fabricated_during_constant_folding() {
    let path = "Modelica.Electrical.Digital.Interfaces.Logic.'U'";
    let mut component_ref = comp_ref(path);
    component_ref.parts[1].def_id = None;
    let expr = ast::Expression::ComponentReference(component_ref);

    assert_eq!(
        try_eval_const_flat_expr_with_scope(&expr, &Context::new(), ""),
        None,
        "constant folding must defer an unresolved reference to the semantic pipeline"
    );
}

#[test]
fn const_flat_expr_preserves_array_parameter_refs() {
    let mut ctx = Context::new();
    ctx.values
        .dimensions_mut()
        .insert("c0".to_string(), vec![0]);
    ctx.values.reals_mut().insert("c0".to_string(), 0.0);
    let expr = ast::Expression::ComponentReference(comp_ref("c0"));

    assert_eq!(try_eval_const_flat_expr_with_scope(&expr, &ctx, ""), None);
}

#[test]
fn structural_bool_pre_eval_keeps_sample_event_indicator_runtime() {
    let mut eval_ctx = rumoca_eval_flat::constant::EvalContext::new();
    eval_ctx.add_parameter(
        "sampleTrigger.startTime".to_string(),
        rumoca_eval_flat::constant::Value::Real(0.0),
    );
    eval_ctx.add_parameter(
        "sampleTrigger.period".to_string(),
        rumoca_eval_flat::constant::Value::Real(0.5),
    );
    let eq = simple_equation(
        "y",
        call_expr(
            "sample",
            vec![
                ast::Expression::ComponentReference(comp_ref("startTime")),
                ast::Expression::ComponentReference(comp_ref("period")),
            ],
        ),
    );

    // MLS §16.5.1 / Appendix B: sample(start, interval) is an event
    // indicator, not a structural Boolean constant.
    assert_eq!(
        try_eval_structural_equation(
            &eq,
            &QualifiedName::from_dotted("sampleTrigger"),
            &Context::new(),
            &eval_ctx
        )
        .unwrap(),
        None
    );
}

#[test]
fn const_boolean_enum_eq_accepts_suffix_qualification() {
    let mut ctx = Context::new();
    ctx.values.enumerations_mut().insert(
        "controllerType".to_string(),
        "Modelica.Blocks.Types.SimpleController.PI".to_string(),
    );

    let expr = eq_expr(
        ast::Expression::ComponentReference(comp_ref("controllerType")),
        ast::Expression::ComponentReference(comp_ref("SimpleController.PI")),
    );
    assert_eq!(
        try_eval_const_boolean_with_scope(&expr, &ctx, ""),
        Some(true)
    );
}

#[test]
fn const_boolean_enum_eq_accepts_shared_type_literal_tail() {
    let mut ctx = Context::new();
    ctx.values.enumerations_mut().insert(
        "frameResolve".to_string(),
        "sensor_frame_a2.MultiBody.Types.ResolveInFrameA.frame_resolve".to_string(),
    );

    let expr = eq_expr(
        ast::Expression::ComponentReference(comp_ref("frameResolve")),
        ast::Expression::ComponentReference(comp_ref(
            "Modelica.Mechanics.MultiBody.Types.ResolveInFrameA.frame_resolve",
        )),
    );
    assert_eq!(
        try_eval_const_boolean_with_scope(&expr, &ctx, ""),
        Some(true)
    );
}

#[test]
fn const_boolean_enum_eq_of_different_enum_types_is_not_decided() {
    let mut ctx = Context::new();
    ctx.values.enumerations_mut().insert(
        "mode".to_string(),
        "Modelica.Blocks.Types.Init.PI".to_string(),
    );

    let expr = eq_expr(
        ast::Expression::ComponentReference(comp_ref("mode")),
        ast::Expression::ComponentReference(comp_ref("Modelica.Blocks.Types.SimpleController.PI")),
    );
    // Values of different enumeration types are a type error, never `false`
    // (MLS 3.7 §10.6.6).
    assert_eq!(try_eval_const_boolean_with_scope(&expr, &ctx, ""), None);
}
