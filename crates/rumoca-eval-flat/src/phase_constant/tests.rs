use super::*;

mod dimension_preparation;
mod function_dimensions;

fn test_span() -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("eval_flat_phase_constant_source_7.mo"),
        0,
        1,
    )
}

#[derive(Clone, Copy)]
enum TestScalar {
    Real,
    Integer,
    String,
}

fn function_param(
    name: &str,
    scalar: TestScalar,
    dimensions: Vec<i64>,
) -> rumoca_core::FunctionParam {
    let (type_name, type_id) = match scalar {
        TestScalar::Real => ("Real", rumoca_core::TypeId::new(1)),
        TestScalar::Integer => ("Integer", rumoca_core::TypeId::new(2)),
        TestScalar::String => ("String", rumoca_core::TypeId::new(4)),
    };
    let effective_type = rumoca_core::EffectiveType::new(type_id, type_id, dimensions)
        .expect("fixture function type is valid");
    rumoca_core::FunctionParam::new(name, type_name, effective_type, test_span())
}

fn var(name: &str) -> rumoca_core::Expression {
    rumoca_core::Expression::VarRef {
        name: rumoca_core::Reference::new(name),
        subscripts: vec![],
        span: test_span(),
    }
}

fn generated_var(name: &str) -> rumoca_core::Expression {
    rumoca_core::Expression::VarRef {
        name: rumoca_core::Reference::generated(name),
        subscripts: vec![],
        span: test_span(),
    }
}

fn indexed_var(name: &str, index: i64) -> rumoca_core::Expression {
    rumoca_core::Expression::VarRef {
        name: rumoca_core::Reference::new(name),
        subscripts: vec![rumoca_core::Subscript::index(index, test_span())],
        span: test_span(),
    }
}

fn index_expr(base: rumoca_core::Expression, index: i64) -> rumoca_core::Expression {
    rumoca_core::Expression::Index {
        base: Box::new(base),
        subscripts: vec![rumoca_core::Subscript::index(index, test_span())],
        span: test_span(),
    }
}

fn comp_ref(name: &str) -> rumoca_core::ComponentReference {
    let def_id = name.bytes().fold(1_u32, |hash, byte| {
        hash.wrapping_mul(16_777_619) ^ u32::from(byte)
    });
    rumoca_core::ComponentReference::construct(
        false,
        test_span(),
        vec![rumoca_core::ComponentRefPart {
            ident: name.to_string(),
            span: test_span(),
            subs: Vec::new(),
            def_id: rumoca_core::DefId::new(u64::from(def_id.max(1))),
        }],
    )
    .expect("fixture assignment target is exact")
}

fn field(base: rumoca_core::Expression, name: &str) -> rumoca_core::Expression {
    rumoca_core::Expression::FieldAccess {
        base: Box::new(base),
        field: name.to_string(),
        field_def_id: rumoca_core::DefId::new(1),
        span: test_span(),
    }
}

fn int(value: i64) -> rumoca_core::Expression {
    rumoca_core::Expression::Literal {
        value: rumoca_core::Literal::Integer(value),
        span: test_span(),
    }
}

fn real(value: f64) -> rumoca_core::Expression {
    rumoca_core::Expression::Literal {
        value: rumoca_core::Literal::Real(value),
        span: test_span(),
    }
}

fn binary(
    op: rumoca_core::OpBinary,
    lhs: rumoca_core::Expression,
    rhs: rumoca_core::Expression,
) -> rumoca_core::Expression {
    rumoca_core::Expression::Binary {
        op,
        lhs: Box::new(lhs),
        rhs: Box::new(rhs),
        span: test_span(),
    }
}

fn empty_param_context<'a>(
    known_ints: &'a FxHashMap<String, i64>,
    known_reals: &'a FxHashMap<String, f64>,
    known_bools: &'a FxHashMap<String, bool>,
    known_enums: &'a FxHashMap<String, String>,
    array_dims: &'a FxHashMap<String, Vec<i64>>,
    functions: &'a FxHashMap<String, rumoca_core::Function>,
) -> ParamEvalContext<'a> {
    ParamEvalContext {
        known_ints,
        known_reals,
        known_bools,
        known_enums,
        array_dims,
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions,
        var_context: None,
        call_results: &rumoca_core::WithoutCallResults,
    }
}

fn call(
    function: rumoca_core::BuiltinFunction,
    args: Vec<rumoca_core::Expression>,
) -> rumoca_core::Expression {
    rumoca_core::Expression::BuiltinCall {
        function,
        args,
        span: test_span(),
    }
}

fn function_call(name: &str, args: Vec<rumoca_core::Expression>) -> rumoca_core::Expression {
    rumoca_core::Expression::FunctionCall {
        name: rumoca_core::Reference::new(name),
        args,
        is_constructor: false,
        span: test_span(),
    }
}

fn scalar_indexing_function(name: &str, scalar: TestScalar) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new(name, test_span());
    function.add_input(function_param("x", scalar, Vec::new()));
    function.add_output(function_param("y", scalar, Vec::new()));
    function.body = vec![rumoca_core::Statement::Assignment {
        comp: comp_ref("y"),
        value: indexed_var("x", 1),
        span: rumoca_core::Span::DUMMY,
    }];
    function
}

#[test]
fn eval_integer_div_operator_requires_exact_quotient() {
    let expr = rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Div,
        lhs: Box::new(int(7)),
        rhs: Box::new(int(2)),
        span: rumoca_core::Span::DUMMY,
    };
    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let functions = FxHashMap::default();
    let ctx = ParamEvalContext {
        known_ints: &known_ints,
        known_reals: &known_reals,
        known_bools: &known_bools,
        known_enums: &known_enums,
        array_dims: &array_dims,
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions: &functions,
        var_context: None,
        call_results: &rumoca_core::WithoutCallResults,
    };
    assert_eq!(try_eval_integer_with_context(&expr, &ctx), None);
}

#[test]
fn eval_integer_exponentiation_for_structural_dimensions() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("n_addr".to_string(), 2);
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let functions = FxHashMap::default();
    let ctx = empty_param_context(
        &known_ints,
        &known_reals,
        &known_bools,
        &known_enums,
        &array_dims,
        &functions,
    );

    let expr = call(
        rumoca_core::BuiltinFunction::Integer,
        vec![binary(rumoca_core::OpBinary::Exp, int(2), var("n_addr"))],
    );

    assert_eq!(try_eval_integer_with_context(&expr, &ctx), Some(4));
}

#[test]
fn infer_user_function_output_dims_from_shape_expr() {
    let mut functions = FxHashMap::default();
    let mut function = rumoca_core::Function::new("Pkg.indices", test_span());
    function.add_input(function_param("m", TestScalar::Integer, Vec::new()));
    function.add_output(
        function_param("ind", TestScalar::Integer, vec![0]).with_shape_expr(vec![
            rumoca_core::Subscript::expr(
                Box::new(binary(rumoca_core::OpBinary::Add, var("m"), int(1))),
                rumoca_core::Span::DUMMY,
            ),
        ]),
    );
    functions.insert("Pkg.indices".to_string(), function);

    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let expr = function_call("Pkg.indices", vec![int(4)]);

    assert_eq!(
        infer_array_dimensions_full_with_functions(
            &expr,
            &ParamEvalContext::new(
                &known_ints,
                &known_reals,
                &known_bools,
                &known_enums,
                &array_dims,
                &functions,
                None,
            ),
        ),
        Some(vec![5])
    );
}

#[test]
fn infer_scalar_user_function_broadcasts_array_argument_dims() {
    let mut functions = FxHashMap::default();
    let mut function = rumoca_core::Function::new("Cv.from_deg", test_span());
    function.add_input(function_param("degree", TestScalar::Real, Vec::new()));
    function.add_output(function_param("radian", TestScalar::Real, Vec::new()));
    functions.insert("Cv.from_deg".to_string(), function);

    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let mut array_dims = FxHashMap::default();
    array_dims.insert("pathPlanning.angleBegDeg".to_string(), vec![6]);
    let expr = function_call("Cv.from_deg", vec![var("angleBegDeg")]);

    assert_eq!(
        infer_array_dimensions_full_with_functions(
            &expr,
            &ParamEvalContext::new(
                &known_ints,
                &known_reals,
                &known_bools,
                &known_enums,
                &array_dims,
                &functions,
                Some("pathPlanning.angleBeg"),
            ),
        ),
        Some(vec![6])
    );
}

#[test]
fn infer_scalar_user_function_does_not_broadcast_dimensions_its_formal_consumes() {
    let mut functions = FxHashMap::default();
    let mut function = rumoca_core::Function::new("Tables.lookup", test_span());
    function.add_input(
        function_param("table", TestScalar::Real, vec![1, 2]).with_shape_expr(vec![
            rumoca_core::Subscript::index(1, test_span()),
            rumoca_core::Subscript::index(2, test_span()),
        ]),
    );
    function.add_input(function_param("u", TestScalar::Real, Vec::new()));
    function.add_output(function_param("y", TestScalar::Real, Vec::new()));
    functions.insert("Tables.lookup".to_string(), function);

    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let mut array_dims = FxHashMap::default();
    array_dims.insert("clutch.mu_pos".to_string(), vec![1, 2]);
    array_dims.insert("clutch.samples".to_string(), vec![4]);
    let infer = |expr: &rumoca_core::Expression| {
        infer_array_dimensions_full_with_functions(
            expr,
            &ParamEvalContext::new(
                &known_ints,
                &known_reals,
                &known_bools,
                &known_enums,
                &array_dims,
                &functions,
                Some("clutch.mu0"),
            ),
        )
    };

    let scalar_use = function_call("Tables.lookup", vec![var("mu_pos"), real(0.0)]);
    assert_eq!(
        infer(&scalar_use),
        None,
        "the matrix formal consumes the table dimensions"
    );
    let sampled = function_call("Tables.lookup", vec![var("mu_pos"), var("samples")]);
    assert_eq!(infer(&sampled), Some(vec![4]));
}

#[test]
fn user_function_integer_eval_error_means_not_constant_evaluable() {
    let mut functions = FxHashMap::default();
    functions.insert(
        "Pkg.badInteger".to_string(),
        scalar_indexing_function("Pkg.badInteger", TestScalar::Integer),
    );
    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let ctx = empty_param_context(
        &known_ints,
        &known_reals,
        &known_bools,
        &known_enums,
        &array_dims,
        &functions,
    );
    let expr = function_call("Pkg.badInteger", vec![int(3)]);

    assert_eq!(try_eval_integer_with_context(&expr, &ctx), None);
}

#[test]
fn user_function_real_eval_error_means_not_constant_evaluable() {
    let mut functions = FxHashMap::default();
    functions.insert(
        "Pkg.badReal".to_string(),
        scalar_indexing_function("Pkg.badReal", TestScalar::Real),
    );
    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let ctx = empty_param_context(
        &known_ints,
        &known_reals,
        &known_bools,
        &known_enums,
        &array_dims,
        &functions,
    );

    assert_eq!(
        eval_user_func_real(
            &rumoca_core::Reference::new("Pkg.badReal"),
            &[real(3.0)],
            &ctx,
        ),
        None
    );
}

#[test]
fn an_overqualified_rendered_name_is_never_recovered_by_stripping_segments() {
    // A reference whose rendered path does not name a known value is not a
    // value: the evaluator has no licence to search shorter renderings of it
    // for something that happens to look similar. The unique case is rejected
    // for exactly the same reason as the ambiguous one — neither carries the
    // identity of the declaration being read.
    let mut unique = FxHashMap::default();
    unique.insert("outer.n".to_string(), 2);
    let mut ambiguous = unique.clone();
    ambiguous.insert("n".to_string(), 3);

    for known_ints in [&unique, &ambiguous] {
        let known_reals = FxHashMap::default();
        let known_bools = FxHashMap::default();
        let known_enums = FxHashMap::default();
        let array_dims = FxHashMap::default();
        let functions = FxHashMap::default();
        let ctx = empty_param_context(
            known_ints,
            &known_reals,
            &known_bools,
            &known_enums,
            &array_dims,
            &functions,
        );

        assert_eq!(
            try_eval_integer_with_context(&var("model.outer.n"), &ctx),
            None
        );
    }
}

#[test]
fn eval_integer_div_builtin_remains_truncating() {
    let expr = rumoca_core::Expression::BuiltinCall {
        function: rumoca_core::BuiltinFunction::Div,
        args: vec![int(7), int(2)],
        span: test_span(),
    };
    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let functions = FxHashMap::default();
    let ctx = ParamEvalContext {
        known_ints: &known_ints,
        known_reals: &known_reals,
        known_bools: &known_bools,
        known_enums: &known_enums,
        array_dims: &array_dims,
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions: &functions,
        var_context: None,
        call_results: &rumoca_core::WithoutCallResults,
    };
    assert_eq!(try_eval_integer_with_context(&expr, &ctx), Some(3));
}

#[test]
fn eval_real_with_context_evaluates_builtin_sqrt_chain() {
    let mut known_reals = FxHashMap::default();
    known_reals.insert("l".to_string(), 1.0e-6);
    known_reals.insert("c".to_string(), 15.0e-12);
    known_reals.insert("len".to_string(), 100.0e3);
    let known_ints = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let functions = FxHashMap::default();
    let ctx = empty_param_context(
        &known_ints,
        &known_reals,
        &known_bools,
        &known_enums,
        &array_dims,
        &functions,
    );

    let c0 = binary(
        rumoca_core::OpBinary::Div,
        real(1.0),
        call(
            rumoca_core::BuiltinFunction::Sqrt,
            vec![binary(rumoca_core::OpBinary::Mul, var("l"), var("c"))],
        ),
    );
    let td = binary(rumoca_core::OpBinary::Div, var("len"), c0);

    let value = try_eval_real_with_context(&td, &ctx).expect("td should evaluate");
    let expected = 100.0e3 * (1.0e-6_f64 * 15.0e-12_f64).sqrt();
    assert!((value - expected).abs() < 1.0e-15);
}

#[test]
fn eval_real_with_context_evaluates_named_builtin_sqrt() {
    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let functions = FxHashMap::default();
    let ctx = empty_param_context(
        &known_ints,
        &known_reals,
        &known_bools,
        &known_enums,
        &array_dims,
        &functions,
    );

    let value = try_eval_real_with_context(&function_call("sqrt", vec![real(4.0)]), &ctx)
        .expect("named builtin sqrt should evaluate");
    assert!((value - 2.0).abs() < 1.0e-15);
}

#[test]
fn eval_integer_mod_builtin_uses_floor_semantics() {
    let expr = call(rumoca_core::BuiltinFunction::Mod, vec![int(-7), int(3)]);
    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let functions = FxHashMap::default();
    let ctx = empty_param_context(
        &known_ints,
        &known_reals,
        &known_bools,
        &known_enums,
        &array_dims,
        &functions,
    );

    assert_eq!(try_eval_integer_with_context(&expr, &ctx), Some(2));
}

#[test]
fn eval_integer_rem_builtin_remains_truncating() {
    let expr = call(rumoca_core::BuiltinFunction::Rem, vec![int(-7), int(3)]);
    let known_ints = FxHashMap::default();
    let known_reals = FxHashMap::default();
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let functions = FxHashMap::default();
    let ctx = empty_param_context(
        &known_ints,
        &known_reals,
        &known_bools,
        &known_enums,
        &array_dims,
        &functions,
    );

    assert_eq!(try_eval_integer_with_context(&expr, &ctx), Some(-1));
}

#[test]
fn eval_max_min_integer_uses_full_structural_context() {
    let mut known_reals = FxHashMap::default();
    known_reals.insert("f_max".to_string(), 4.0);
    known_reals.insert("f_resolution".to_string(), 0.2);
    let mut known_ints = FxHashMap::default();
    known_ints.insert("nf".to_string(), 50);
    let known_bools = FxHashMap::default();
    let known_enums = FxHashMap::default();
    let array_dims = FxHashMap::default();
    let functions = FxHashMap::default();
    let ctx = empty_param_context(
        &known_ints,
        &known_reals,
        &known_bools,
        &known_enums,
        &array_dims,
        &functions,
    );
    let frequency_ratio = binary(
        rumoca_core::OpBinary::Div,
        var("f_max"),
        var("f_resolution"),
    );
    let ceil_ratio = call(rumoca_core::BuiltinFunction::Ceil, vec![frequency_ratio]);
    let integer_ceil_ratio = call(rumoca_core::BuiltinFunction::Integer, vec![ceil_ratio]);
    let selected = call(
        rumoca_core::BuiltinFunction::Min,
        vec![
            binary(rumoca_core::OpBinary::Add, integer_ceil_ratio, int(1)),
            var("nf"),
        ],
    );
    let expr = call(rumoca_core::BuiltinFunction::Max, vec![int(1), selected]);

    assert_eq!(try_eval_integer_with_context(&expr, &ctx), Some(21));
}

#[test]
fn eval_boolean_enum_eq_accepts_different_qualification_paths() {
    let mut known_enums = FxHashMap::default();
    known_enums.insert(
        "pipe.modelStructure".to_string(),
        "Modelica.Fluid.Types.ModelStructure.a_vb".to_string(),
    );

    let expr = rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Eq,
        lhs: Box::new(var("pipe.modelStructure")),
        rhs: Box::new(var("pipe.Types.ModelStructure.a_vb")),
        span: test_span(),
    };

    let value = try_eval_flat_expr_boolean(
        &expr,
        &FxHashMap::default(),
        &FxHashMap::default(),
        &known_enums,
    );

    assert_eq!(value, Some(true));
}

#[test]
fn enum_canonicalization_matches_complete_path_segments() {
    let mut known_enums = FxHashMap::default();
    known_enums.insert(
        "proper".to_string(),
        "Modelica.Fluid.Types.ModelStructure.a_vb".to_string(),
    );
    known_enums.insert(
        "unrelated".to_string(),
        "Modelica.Fluid.NotTypes.ModelStructure.a_vb".to_string(),
    );

    assert_eq!(
        canonicalize_enum_literal("pipe.Types.ModelStructure.a_vb", &known_enums),
        "Modelica.Fluid.Types.ModelStructure.a_vb",
        "a suffix must begin at a component-path segment boundary",
    );
}

#[test]
fn enum_eval_preserves_nested_enumeration_type_path() {
    let mut known_enums = FxHashMap::default();
    known_enums.insert(
        "initType".to_string(),
        "Modelica.Blocks.Types.Init.NoInit".to_string(),
    );

    // MLS §4.8.5: identity is the enumeration type plus the literal, so the
    // complete nested type path must survive evaluation of both a parameter
    // reference and a scope-qualified literal reached through a subscripted
    // component instance.
    assert_eq!(
        try_eval_flat_expr_enum(
            &var("initType"),
            &FxHashMap::default(),
            &FxHashMap::default(),
            &known_enums,
        ),
        Some("Modelica.Blocks.Types.Init.NoInit".to_string()),
    );
    assert_eq!(
        try_eval_flat_expr_enum(
            &var("controllers[bus.index].Types.Init.NoInit"),
            &FxHashMap::default(),
            &FxHashMap::default(),
            &known_enums,
        ),
        Some("Modelica.Blocks.Types.Init.NoInit".to_string()),
    );
}

#[test]
fn eval_boolean_enum_eq_accepts_shared_type_literal_tail() {
    let mut known_enums = FxHashMap::default();
    known_enums.insert(
        "frameResolve".to_string(),
        "sensor_frame_a2.MultiBody.Types.ResolveInFrameA.frame_resolve".to_string(),
    );

    let expr = rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Eq,
        lhs: Box::new(var("frameResolve")),
        rhs: Box::new(var(
            "Modelica.Mechanics.MultiBody.Types.ResolveInFrameA.frame_resolve",
        )),
        span: test_span(),
    };

    let value = try_eval_flat_expr_boolean(
        &expr,
        &FxHashMap::default(),
        &FxHashMap::default(),
        &known_enums,
    );
    assert_eq!(value, Some(true));
}

#[test]
fn eval_boolean_enum_eq_rejects_different_enum_type() {
    let mut known_enums = FxHashMap::default();
    known_enums.insert(
        "mode".to_string(),
        "Modelica.Blocks.Types.Init.PI".to_string(),
    );

    let expr = rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Eq,
        lhs: Box::new(var("mode")),
        rhs: Box::new(var("Modelica.Blocks.Types.SimpleController.PI")),
        span: test_span(),
    };

    let value = try_eval_flat_expr_boolean(
        &expr,
        &FxHashMap::default(),
        &FxHashMap::default(),
        &known_enums,
    );
    // Two enumerations of different types are not comparable (MLS 3.7 10.6.6):
    // the comparison has no value, so nothing folds on it.
    assert_eq!(value, None);
}

#[test]
fn eval_integer_if_uses_canonicalized_enum_condition() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("pipe.n".to_string(), 1);

    let mut known_enums = FxHashMap::default();
    known_enums.insert(
        "pipe.modelStructure".to_string(),
        "Modelica.Fluid.Types.ModelStructure.a_vb".to_string(),
    );

    let cond = rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Eq,
        lhs: Box::new(var("pipe.modelStructure")),
        rhs: Box::new(var("pipe.Types.ModelStructure.a_vb")),
        span: rumoca_core::Span::DUMMY,
    };

    let expr = rumoca_core::Expression::If {
        branches: vec![(
            cond,
            rumoca_core::Expression::Binary {
                op: rumoca_core::OpBinary::Add,
                lhs: Box::new(var("pipe.n")),
                rhs: Box::new(rumoca_core::Expression::Literal {
                    value: rumoca_core::Literal::Integer(1),
                    span: rumoca_core::Span::DUMMY,
                }),
                span: rumoca_core::Span::DUMMY,
            },
        )],
        else_branch: Box::new(rumoca_core::Expression::Literal {
            value: rumoca_core::Literal::Integer(0),
            span: rumoca_core::Span::DUMMY,
        }),
        span: test_span(),
    };

    let ctx = ParamEvalContext {
        known_ints: &known_ints,
        known_reals: &FxHashMap::default(),
        known_bools: &FxHashMap::default(),
        known_enums: &known_enums,
        array_dims: &FxHashMap::default(),
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions: &FxHashMap::default(),
        var_context: Some("pipe.nFMDistributed"),
        call_results: &rumoca_core::WithoutCallResults,
    };

    let value = try_eval_integer_with_context(&expr, &ctx);
    assert_eq!(value, Some(2));
}

#[test]
fn eval_integer_if_resolves_unqualified_enum_condition_with_var_context() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("Bessel.order".to_string(), 3);

    let mut known_enums = FxHashMap::default();
    known_enums.insert(
        "Bessel.filterType".to_string(),
        "Modelica.Blocks.Types.FilterType.LowPass".to_string(),
    );

    let cond = rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Or,
        lhs: Box::new(rumoca_core::Expression::Binary {
            op: rumoca_core::OpBinary::Eq,
            lhs: Box::new(var("filterType")),
            rhs: Box::new(var("Modelica.Blocks.Types.FilterType.BandPass")),
            span: rumoca_core::Span::DUMMY,
        }),
        rhs: Box::new(rumoca_core::Expression::Binary {
            op: rumoca_core::OpBinary::Eq,
            lhs: Box::new(var("filterType")),
            rhs: Box::new(var("Modelica.Blocks.Types.FilterType.BandStop")),
            span: rumoca_core::Span::DUMMY,
        }),
        span: rumoca_core::Span::DUMMY,
    };

    let expr = rumoca_core::Expression::If {
        branches: vec![(
            cond,
            rumoca_core::Expression::Binary {
                op: rumoca_core::OpBinary::Mul,
                lhs: Box::new(int(2)),
                rhs: Box::new(var("order")),
                span: rumoca_core::Span::DUMMY,
            },
        )],
        else_branch: Box::new(var("order")),
        span: test_span(),
    };

    let ctx = ParamEvalContext {
        known_ints: &known_ints,
        known_reals: &FxHashMap::default(),
        known_bools: &FxHashMap::default(),
        known_enums: &known_enums,
        array_dims: &FxHashMap::default(),
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions: &FxHashMap::default(),
        var_context: Some("Bessel.na"),
        call_results: &rumoca_core::WithoutCallResults,
    };

    let value = try_eval_integer_with_context(&expr, &ctx);
    assert_eq!(value, Some(3));
}

#[test]
fn eval_integer_prefers_scoped_unqualified_name_over_global_name() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("m".to_string(), 3);
    known_ints.insert("machine.rotor.converter.m".to_string(), 2);

    let ctx = ParamEvalContext {
        known_ints: &known_ints,
        known_reals: &FxHashMap::default(),
        known_bools: &FxHashMap::default(),
        known_enums: &FxHashMap::default(),
        array_dims: &FxHashMap::default(),
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions: &FxHashMap::default(),
        var_context: Some("machine.rotor.converter.orientation"),
        call_results: &rumoca_core::WithoutCallResults,
    };

    assert_eq!(try_eval_integer_with_context(&var("m"), &ctx), Some(2));
}

#[test]
fn eval_integer_if_handles_integer_builtin_with_scoped_enum_conditions() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("Bessel.order".to_string(), 3);

    let mut known_enums = FxHashMap::default();
    known_enums.insert(
        "Bessel.filterType".to_string(),
        "Modelica.Blocks.Types.FilterType.LowPass".to_string(),
    );
    known_enums.insert(
        "Bessel.analogFilter".to_string(),
        "Modelica.Blocks.Types.AnalogFilter.Bessel".to_string(),
    );

    let filter_is_band = rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Or,
        lhs: Box::new(rumoca_core::Expression::Binary {
            op: rumoca_core::OpBinary::Eq,
            lhs: Box::new(var("filterType")),
            rhs: Box::new(var("Modelica.Blocks.Types.FilterType.BandPass")),
            span: rumoca_core::Span::DUMMY,
        }),
        rhs: Box::new(rumoca_core::Expression::Binary {
            op: rumoca_core::OpBinary::Eq,
            lhs: Box::new(var("filterType")),
            rhs: Box::new(var("Modelica.Blocks.Types.FilterType.BandStop")),
            span: rumoca_core::Span::DUMMY,
        }),
        span: rumoca_core::Span::DUMMY,
    };

    let analog_is_cd = rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Eq,
        lhs: Box::new(var("analogFilter")),
        rhs: Box::new(var("Modelica.Blocks.Types.AnalogFilter.CriticalDamping")),
        span: rumoca_core::Span::DUMMY,
    };

    let expr = rumoca_core::Expression::If {
        branches: vec![(filter_is_band, var("order")), (analog_is_cd, int(0))],
        else_branch: Box::new(rumoca_core::Expression::BuiltinCall {
            function: rumoca_core::BuiltinFunction::Integer,
            args: vec![rumoca_core::Expression::Binary {
                op: rumoca_core::OpBinary::Div,
                lhs: Box::new(var("order")),
                rhs: Box::new(int(2)),
                span: rumoca_core::Span::DUMMY,
            }],
            span: rumoca_core::Span::DUMMY,
        }),
        span: test_span(),
    };

    let ctx = ParamEvalContext {
        known_ints: &known_ints,
        known_reals: &FxHashMap::default(),
        known_bools: &FxHashMap::default(),
        known_enums: &known_enums,
        array_dims: &FxHashMap::default(),
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions: &FxHashMap::default(),
        var_context: Some("Bessel.na"),
        call_results: &rumoca_core::WithoutCallResults,
    };

    let value = try_eval_integer_with_context(&expr, &ctx);
    assert_eq!(value, Some(1));
}

#[test]
fn extract_enum_value_ignores_dotted_parameter_refs() {
    let extracted = try_extract_enum_value(&var("pipe1.system.energyDynamics"));
    assert_eq!(extracted, None);
}

#[test]
fn extract_enum_value_accepts_scoped_enum_literal_paths() {
    let extracted = try_extract_enum_value(&var("pipe.Types.ModelStructure.a_v_b"));
    assert_eq!(
        extracted,
        Some("pipe.Types.ModelStructure.a_v_b".to_string())
    );
}

#[test]
fn extract_enum_value_ignores_uppercase_name_with_dot_only_inside_subscript() {
    let extracted = try_extract_enum_value(&var("TypeAlias[data.medium]"));
    assert_eq!(extracted, None);
}

#[test]
fn eval_boolean_enum_eq_does_not_guess_dotted_parameter_ref_literal() {
    let mut known_enums = FxHashMap::default();
    known_enums.insert(
        "pipe.energyDynamics".to_string(),
        "Modelica.Fluid.Types.Dynamics.SteadyStateInitial".to_string(),
    );

    let expr = rumoca_core::Expression::Binary {
        op: rumoca_core::OpBinary::Eq,
        lhs: Box::new(var("pipe.energyDynamics")),
        rhs: Box::new(var("pipe1.system.energyDynamics")),
        span: rumoca_core::Span::DUMMY,
    };

    let value = try_eval_flat_expr_boolean(
        &expr,
        &FxHashMap::default(),
        &FxHashMap::default(),
        &known_enums,
    );
    assert_eq!(value, None);
}

#[test]
fn eval_integer_field_access_does_not_recover_an_overqualified_record_path() {
    // The record path reaching the evaluator is over-qualified relative to the
    // key that holds the value. Recovering it would mean guessing which record
    // occurrence the reference meant from the shape of its rendering, so the
    // field access stays unevaluated and the caller keeps the binding.
    let mut known_ints = FxHashMap::default();
    known_ints.insert("stackData.cellData[1,1].nRC".to_string(), 2);

    let expr = field(var("stack.cell[1,1].cell.stackData.cellData[1,1]"), "nRC");
    let ctx = ParamEvalContext {
        known_ints: &known_ints,
        known_reals: &FxHashMap::default(),
        known_bools: &FxHashMap::default(),
        known_enums: &FxHashMap::default(),
        array_dims: &FxHashMap::default(),
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions: &FxHashMap::default(),
        var_context: Some("stack.cell[1,1].cell.cellData.nRC"),
        call_results: &rumoca_core::WithoutCallResults,
    };

    assert_eq!(try_eval_integer_with_context(&expr, &ctx), None);
}

#[test]
fn eval_integer_if_returns_common_value_when_condition_unknown() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("left".to_string(), 2);
    known_ints.insert("right".to_string(), 2);

    let expr = rumoca_core::Expression::If {
        branches: vec![(var("cond"), var("left"))],
        else_branch: Box::new(var("right")),
        span: test_span(),
    };
    let ctx = ParamEvalContext {
        known_ints: &known_ints,
        known_reals: &FxHashMap::default(),
        known_bools: &FxHashMap::default(),
        known_enums: &FxHashMap::default(),
        array_dims: &FxHashMap::default(),
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions: &FxHashMap::default(),
        var_context: None,
        call_results: &rumoca_core::WithoutCallResults,
    };

    assert_eq!(try_eval_integer_with_context(&expr, &ctx), Some(2));
}

#[test]
fn component_path_parent_ignores_dot_inside_subscript_expression() {
    assert_eq!(
        rumoca_core::ComponentPath::from_flat_path("arr[data.medium]")
            .parent()
            .map(|path| path.to_flat_string()),
        Some(String::new())
    );
    assert_eq!(
        rumoca_core::ComponentPath::from_flat_path("pkg.arr[data.medium]")
            .parent()
            .map(|path| path.to_flat_string())
            .as_deref(),
        Some("pkg")
    );
    assert_eq!(
        rumoca_core::ComponentPath::from_flat_path("pkg.arr[data.medium].field")
            .parent()
            .map(|path| path.to_flat_string())
            .as_deref(),
        Some("pkg.arr[data.medium]")
    );
}

#[test]
fn scoped_lookup_keeps_a_dot_inside_a_subscript_within_one_path_segment() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("pkg.arr[data.medium].x".to_string(), 1);
    // A decoy that only a lookup splitting the path at the dot *inside* the
    // subscript could ever reach.
    known_ints.insert("medium].x".to_string(), 99);
    let ctx = ParamEvalContext {
        known_ints: &known_ints,
        known_reals: &FxHashMap::default(),
        known_bools: &FxHashMap::default(),
        known_enums: &FxHashMap::default(),
        array_dims: &FxHashMap::default(),
        known_values: no_known_values(),
        resources: None,
        declared_enums: None,
        functions: &FxHashMap::default(),
        var_context: Some("pkg.arr[data.medium].y"),
        call_results: &rumoca_core::WithoutCallResults,
    };

    assert_eq!(
        try_eval_integer_with_context(&var("x"), &ctx),
        Some(1),
        "the enclosing scope of `pkg.arr[data.medium].y` is `pkg.arr[data.medium]`"
    );
}

#[test]
fn eval_enum_if_resolves_selected_branch_with_known_bool_condition() {
    let mut known_bools = FxHashMap::default();
    known_bools.insert("Medium.singleState".to_string(), true);

    let expr = rumoca_core::Expression::If {
        branches: vec![(var("Medium.singleState"), var("Dynamics.SteadyState"))],
        else_branch: Box::new(var("Dynamics.SteadyStateInitial")),
        span: test_span(),
    };

    let value = try_eval_flat_expr_enum(
        &expr,
        &FxHashMap::default(),
        &known_bools,
        &FxHashMap::default(),
    );
    assert_eq!(value, Some("Dynamics.SteadyState".to_string()));
}

#[test]
fn eval_enum_if_returns_common_value_when_condition_unknown() {
    let expr = rumoca_core::Expression::If {
        branches: vec![(var("cond"), var("Dynamics.SteadyState"))],
        else_branch: Box::new(var("Dynamics.SteadyState")),
        span: test_span(),
    };

    let value = try_eval_flat_expr_enum(
        &expr,
        &FxHashMap::default(),
        &FxHashMap::default(),
        &FxHashMap::default(),
    );
    assert_eq!(value, Some("Dynamics.SteadyState".to_string()));
}

#[test]
fn infer_array_dims_from_comprehension_range_and_body() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("n".to_string(), 4);

    let expr = rumoca_core::Expression::ArrayComprehension {
        expr: Box::new(generated_var("i")),
        indices: vec![rumoca_core::ComprehensionIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            name: "i".to_string(),
            range: rumoca_core::Expression::Range {
                start: Box::new(int(1)),
                step: None,
                end: Box::new(var("n")),
                span: rumoca_core::Span::DUMMY,
            },
        }],
        filter: None,
        span: rumoca_core::Span::DUMMY,
    };

    let dims = infer_array_dimensions_full_with_conds(
        &expr,
        &known_ints,
        &FxHashMap::default(),
        &FxHashMap::default(),
        &FxHashMap::default(),
    );
    assert_eq!(dims, Some(vec![4]));
}

#[test]
fn infer_array_dims_with_context_resolves_scoped_if_matrix_columns() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("booleanTable.n".to_string(), 7);
    let mut array_dims = FxHashMap::default();
    array_dims.insert("booleanTable.table".to_string(), vec![7]);

    let table_column = var("table");
    let generated_column = rumoca_core::Expression::ArrayComprehension {
        expr: Box::new(generated_var("i")),
        indices: vec![rumoca_core::ComprehensionIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            name: "i".to_string(),
            range: rumoca_core::Expression::Range {
                start: Box::new(int(1)),
                step: None,
                end: Box::new(var("n")),
                span: rumoca_core::Span::DUMMY,
            },
        }],
        filter: None,
        span: rumoca_core::Span::DUMMY,
    };
    let then_matrix = rumoca_core::Expression::Array {
        elements: vec![
            rumoca_core::Expression::Array {
                elements: vec![indexed_var("booleanTable.table", 1), int(0)],
                kind: rumoca_core::ArrayConstructor::Horizontal,
                span: rumoca_core::Span::DUMMY,
            },
            rumoca_core::Expression::Array {
                elements: vec![table_column, generated_column],
                kind: rumoca_core::ArrayConstructor::Horizontal,
                span: rumoca_core::Span::DUMMY,
            },
        ],
        kind: rumoca_core::ArrayConstructor::Vertical,
        span: rumoca_core::Span::DUMMY,
    };
    let else_matrix = rumoca_core::Expression::Array {
        elements: vec![rumoca_core::Expression::Array {
            elements: vec![int(0), int(0)],
            kind: rumoca_core::ArrayConstructor::Horizontal,
            span: rumoca_core::Span::DUMMY,
        }],
        kind: rumoca_core::ArrayConstructor::Vertical,
        span: rumoca_core::Span::DUMMY,
    };
    let expr = rumoca_core::Expression::If {
        branches: vec![(
            binary(rumoca_core::OpBinary::Gt, var("n"), int(0)),
            then_matrix,
        )],
        else_branch: Box::new(else_matrix),
        span: rumoca_core::Span::DUMMY,
    };

    let dims = infer_array_dimensions_full_with_functions(
        &expr,
        &ParamEvalContext::new(
            &known_ints,
            &FxHashMap::default(),
            &FxHashMap::default(),
            &FxHashMap::default(),
            &array_dims,
            &FxHashMap::default(),
            Some("booleanTable.combiTimeTable.table"),
        ),
    );

    assert_eq!(dims, Some(vec![8, 2]));
}

#[test]
fn infer_array_dims_with_context_preserves_vector_column_rows() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("booleanTable.n".to_string(), 7);
    let mut known_bools = FxHashMap::default();
    known_bools.insert("booleanTable.startValue".to_string(), false);
    let mut array_dims = FxHashMap::default();
    array_dims.insert("booleanTable.table".to_string(), vec![7]);

    let generated_column = rumoca_core::Expression::ArrayComprehension {
        expr: Box::new(generated_var("i")),
        indices: vec![rumoca_core::ComprehensionIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            name: "i".to_string(),
            range: rumoca_core::Expression::Range {
                start: Box::new(int(1)),
                step: None,
                end: Box::new(var("n")),
                span: rumoca_core::Span::DUMMY,
            },
        }],
        filter: None,
        span: rumoca_core::Span::DUMMY,
    };
    let vector_column_matrix = rumoca_core::Expression::Array {
        elements: vec![var("table"), generated_column],
        kind: rumoca_core::ArrayConstructor::Horizontal,
        span: rumoca_core::Span::DUMMY,
    };
    let expr = rumoca_core::Expression::If {
        branches: vec![(var("startValue"), int(0))],
        else_branch: Box::new(vector_column_matrix),
        span: rumoca_core::Span::DUMMY,
    };

    let dims = infer_array_dimensions_full_with_functions(
        &expr,
        &ParamEvalContext::new(
            &known_ints,
            &FxHashMap::default(),
            &known_bools,
            &FxHashMap::default(),
            &array_dims,
            &FxHashMap::default(),
            Some("booleanTable.combiTimeTable.table"),
        ),
    );

    assert_eq!(dims, Some(vec![7, 2]));
}

#[test]
fn infer_array_dims_with_context_resolves_boolean_table_binding() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("booleanTable.n".to_string(), 7);
    let mut known_bools = FxHashMap::default();
    known_bools.insert("booleanTable.startValue".to_string(), false);
    let mut array_dims = FxHashMap::default();
    array_dims.insert("booleanTable.table".to_string(), vec![7]);

    let generated_column = rumoca_core::Expression::ArrayComprehension {
        expr: Box::new(call(
            rumoca_core::BuiltinFunction::Mod,
            vec![generated_var("i"), real(2.0)],
        )),
        indices: vec![rumoca_core::ComprehensionIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            name: "i".to_string(),
            range: rumoca_core::Expression::Range {
                start: Box::new(int(1)),
                step: None,
                end: Box::new(var("booleanTable.n")),
                span: rumoca_core::Span::DUMMY,
            },
        }],
        filter: None,
        span: rumoca_core::Span::DUMMY,
    };
    let false_branch = rumoca_core::Expression::Array {
        elements: vec![
            rumoca_core::Expression::Array {
                elements: vec![index_expr(var("booleanTable.table"), 1), real(0.0)],
                kind: rumoca_core::ArrayConstructor::Horizontal,
                span: rumoca_core::Span::DUMMY,
            },
            rumoca_core::Expression::Array {
                elements: vec![var("booleanTable.table"), generated_column],
                kind: rumoca_core::ArrayConstructor::Horizontal,
                span: rumoca_core::Span::DUMMY,
            },
        ],
        kind: rumoca_core::ArrayConstructor::Vertical,
        span: rumoca_core::Span::DUMMY,
    };
    let expr = rumoca_core::Expression::If {
        branches: vec![(
            binary(rumoca_core::OpBinary::Gt, var("booleanTable.n"), int(0)),
            rumoca_core::Expression::If {
                branches: vec![(var("booleanTable.startValue"), int(0))],
                else_branch: Box::new(false_branch),
                span: rumoca_core::Span::DUMMY,
            },
        )],
        else_branch: Box::new(int(0)),
        span: rumoca_core::Span::DUMMY,
    };

    let dims = infer_array_dimensions_full_with_functions(
        &expr,
        &ParamEvalContext::new(
            &known_ints,
            &FxHashMap::default(),
            &known_bools,
            &FxHashMap::default(),
            &array_dims,
            &FxHashMap::default(),
            Some("booleanTable.combiTimeTable.table"),
        ),
    );

    assert_eq!(dims, Some(vec![8, 2]));
}

#[test]
fn infer_array_dims_from_nested_comprehension_body_shape() {
    let expr = rumoca_core::Expression::ArrayComprehension {
        expr: Box::new(rumoca_core::Expression::Array {
            elements: vec![generated_var("i"), generated_var("i")],
            kind: rumoca_core::ArrayConstructor::Array,
            span: rumoca_core::Span::DUMMY,
        }),
        indices: vec![rumoca_core::ComprehensionIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            name: "i".to_string(),
            range: rumoca_core::Expression::Range {
                start: Box::new(int(1)),
                step: None,
                end: Box::new(int(3)),
                span: rumoca_core::Span::DUMMY,
            },
        }],
        filter: None,
        span: rumoca_core::Span::DUMMY,
    };

    let dims = infer_array_dimensions(&expr);
    assert_eq!(dims, Some(vec![3, 2]));

    let mut outer_dims = FxHashMap::default();
    outer_dims.insert("i".to_owned(), vec![7]);
    assert_eq!(
        infer_array_dimensions_full_with_conds(
            &expr,
            &FxHashMap::default(),
            &FxHashMap::default(),
            &FxHashMap::default(),
            &outer_dims
        ),
        Some(vec![3, 2]),
        "the scalar comprehension index shadows an outer array of the same name",
    );

    let rumoca_core::Expression::ArrayComprehension { indices, .. } = expr else {
        unreachable!()
    };
    let varying = rumoca_core::Expression::ArrayComprehension {
        expr: Box::new(call(
            rumoca_core::BuiltinFunction::Zeros,
            vec![generated_var("i")],
        )),
        indices,
        filter: None,
        span: rumoca_core::Span::DUMMY,
    };
    let mut outer_values = FxHashMap::default();
    outer_values.insert("i".to_owned(), 7);
    assert_eq!(
        infer_array_dimensions_full_with_conds(
            &varying,
            &outer_values,
            &FxHashMap::default(),
            &FxHashMap::default(),
            &FxHashMap::default()
        ),
        None,
        "a varying local index must not use the outer parameter's value to certify a uniform shape",
    );
}

#[test]
fn infer_array_dims_vector_of_vertical_matrix_concat_uses_operand_shapes() {
    let mut known_ints = FxHashMap::default();
    known_ints.insert("na".to_string(), 3);
    known_ints.insert("nb".to_string(), 2);
    let mut array_dims = FxHashMap::default();
    array_dims.insert("b".to_string(), vec![2]);

    let zero_rows = call(
        rumoca_core::BuiltinFunction::Zeros,
        vec![
            call(
                rumoca_core::BuiltinFunction::Max,
                vec![
                    int(0),
                    rumoca_core::Expression::Binary {
                        op: rumoca_core::OpBinary::Sub,
                        lhs: Box::new(var("na")),
                        rhs: Box::new(var("nb")),
                        span: rumoca_core::Span::DUMMY,
                    },
                ],
            ),
            int(1),
        ],
    );
    let matrix = rumoca_core::Expression::Array {
        elements: vec![
            rumoca_core::Expression::Array {
                elements: vec![zero_rows],
                kind: rumoca_core::ArrayConstructor::Horizontal,
                span: rumoca_core::Span::DUMMY,
            },
            rumoca_core::Expression::Array {
                elements: vec![var("b")],
                kind: rumoca_core::ArrayConstructor::Horizontal,
                span: rumoca_core::Span::DUMMY,
            },
        ],
        kind: rumoca_core::ArrayConstructor::Vertical,
        span: rumoca_core::Span::DUMMY,
    };
    let expr = call(rumoca_core::BuiltinFunction::Vector, vec![matrix]);

    assert_eq!(
        infer_array_dimensions_full_with_conds(
            &expr,
            &known_ints,
            &FxHashMap::default(),
            &FxHashMap::default(),
            &array_dims,
        ),
        Some(vec![3]),
        "MLS §10.4.2 matrix constructors concatenate array operands before vector() flattens them"
    );
}

#[test]
fn comprehension_index_does_not_shadow_a_resolved_component_identity() {
    let component = rumoca_core::Expression::VarRef {
        name: rumoca_core::Reference::new("i").with_instance_id(rumoca_core::InstanceId::new(17)),
        subscripts: vec![],
        span: rumoca_core::Span::DUMMY,
    };
    let expr = rumoca_core::Expression::ArrayComprehension {
        expr: Box::new(component),
        indices: vec![rumoca_core::ComprehensionIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            name: "i".to_owned(),
            range: rumoca_core::Expression::Range {
                start: Box::new(int(1)),
                step: None,
                end: Box::new(int(3)),
                span: rumoca_core::Span::DUMMY,
            },
        }],
        filter: None,
        span: rumoca_core::Span::DUMMY,
    };
    let mut dimensions = FxHashMap::default();
    dimensions.insert("i".to_owned(), vec![7]);
    assert_eq!(
        infer_array_dimensions_full_with_conds(
            &expr,
            &FxHashMap::default(),
            &FxHashMap::default(),
            &FxHashMap::default(),
            &dimensions
        ),
        Some(vec![3, 7]),
        "an exact component instance is not a lexical index merely because its display name matches",
    );
}

#[test]
fn comprehension_index_selects_a_scalar_without_a_compile_time_value() {
    let expr = rumoca_core::Expression::ArrayComprehension {
        expr: Box::new(rumoca_core::Expression::VarRef {
            name: rumoca_core::Reference::new("data")
                .with_instance_id(rumoca_core::InstanceId::new(18)),
            subscripts: vec![rumoca_core::Subscript::Expr {
                expr: Box::new(generated_var("i")),
                span: rumoca_core::Span::DUMMY,
            }],
            span: rumoca_core::Span::DUMMY,
        }),
        indices: vec![rumoca_core::ComprehensionIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            name: "i".to_owned(),
            range: rumoca_core::Expression::Range {
                start: Box::new(int(1)),
                step: None,
                end: Box::new(int(3)),
                span: rumoca_core::Span::DUMMY,
            },
        }],
        filter: None,
        span: rumoca_core::Span::DUMMY,
    };
    let mut dimensions = FxHashMap::default();
    dimensions.insert("data".to_owned(), vec![3]);
    assert_eq!(
        infer_array_dimensions_full_with_conds(
            &expr,
            &FxHashMap::default(),
            &FxHashMap::default(),
            &FxHashMap::default(),
            &dimensions
        ),
        Some(vec![3]),
        "a scalar index removes its axis independently of its value",
    );
}

#[test]
fn infer_array_dims_from_comprehension_returns_none_with_filter() {
    let expr = rumoca_core::Expression::ArrayComprehension {
        expr: Box::new(generated_var("i")),
        indices: vec![rumoca_core::ComprehensionIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            name: "i".to_string(),
            range: rumoca_core::Expression::Range {
                start: Box::new(int(1)),
                step: None,
                end: Box::new(int(3)),
                span: rumoca_core::Span::DUMMY,
            },
        }],
        filter: Some(Box::new(rumoca_core::Expression::Binary {
            op: rumoca_core::OpBinary::Gt,
            lhs: Box::new(generated_var("i")),
            rhs: Box::new(int(1)),
            span: rumoca_core::Span::DUMMY,
        })),
        span: rumoca_core::Span::DUMMY,
    };

    let dims = infer_array_dimensions(&expr);
    assert_eq!(dims, None);
}
