//! Discharges the acceptance contract on [`ShapeEnvironment`].
//!
//! MLS §12.2 gives a function's non-input array dimension sizes as expressions
//! over "inputs, constants, or parameter expressions", and MLS §4.4.2 restricts
//! every dimension to a scalar evaluable Integer/enumeration/Boolean
//! expression. These tests fix both sides of that rule: which value-dependent
//! dimensions the phase now proves, and which stay typed rejections.

use rumoca_core::{EffectiveType, FunctionParam, Literal, Reference, SourceMap, Subscript, TypeId};

use super::*;

fn real_type() -> TypeId {
    TypeId::new(1)
}

fn integer_type() -> TypeId {
    TypeId::new(2)
}

fn integer_literal(value: i64, span: Span) -> Expression {
    Expression::Literal {
        value: Literal::Integer(value),
        span,
    }
}

fn var_ref(name: &str, span: Span) -> Expression {
    Expression::VarRef {
        name: Reference::new(name),
        subscripts: Vec::new(),
        span,
    }
}

fn param(
    name: &str,
    type_name: &str,
    root: TypeId,
    dimensions: Vec<i64>,
    span: Span,
) -> FunctionParam {
    let value_type = EffectiveType::new(root, root, dimensions).expect("fixture type is resolved");
    FunctionParam::new(name, type_name, value_type, span)
}

/// `function f input Integer n; output Real y[n]; end f;`
fn value_shaped_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("f", span);
    function.add_input(param("n", "Integer", integer_type(), Vec::new(), span));
    function.add_output(
        param("y", "Real", real_type(), vec![0], span)
            .with_shape_expr(vec![Subscript::expr(Box::new(var_ref("n", span)), span)]),
    );
    function
}

fn identity_body_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("identity_body", span);
    function.add_input(param("n", "Integer", integer_type(), Vec::new(), span));
    function.add_output(
        param("y", "Integer", integer_type(), vec![0, 0], span).with_shape_expr(vec![
            Subscript::expr(Box::new(var_ref("n", span)), span),
            Subscript::expr(Box::new(var_ref("n", span)), span),
        ]),
    );
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("y", span),
        value: Expression::BuiltinCall {
            function: BuiltinFunction::Identity,
            args: vec![var_ref("n", span)],
            span,
        },
        span,
    });
    function
}

fn cross_body_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("cross_body", span);
    function.add_input(param("x", "Real", real_type(), vec![3], span));
    function.add_input(param("y", "Real", real_type(), vec![3], span));
    function.add_output(param("z", "Real", real_type(), vec![3], span));
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("z", span),
        value: Expression::BuiltinCall {
            function: BuiltinFunction::Cross,
            args: vec![var_ref("x", span), var_ref("y", span)],
            span,
        },
        span,
    });
    function
}

fn skew_body_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("skew_body", span);
    function.add_input(param("x", "Real", real_type(), vec![3], span));
    function.add_output(param("S", "Real", real_type(), vec![3, 3], span));
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("S", span),
        value: Expression::BuiltinCall {
            function: BuiltinFunction::Skew,
            args: vec![var_ref("x", span)],
            span,
        },
        span,
    });
    function
}

fn vector_body_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("vector_body", span);
    function.add_input(param("x", "Real", real_type(), vec![1, 3, 1], span));
    function.add_output(param("y", "Real", real_type(), vec![3], span));
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("y", span),
        value: Expression::BuiltinCall {
            function: BuiltinFunction::Vector,
            args: vec![var_ref("x", span)],
            span,
        },
        span,
    });
    function
}

/// MSL `Frames.TransformationMatrices.planarRotation` assigns a 3x3 result
/// from `outerProduct(e, e)` where `e` is a 3-vector.
fn planar_rotation_outer_product_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("planarRotation", span);
    function.add_input(param("e", "Real", real_type(), vec![3], span));
    function.add_output(param("T", "Real", real_type(), vec![3, 3], span));
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("T", span),
        value: Expression::BuiltinCall {
            function: BuiltinFunction::OuterProduct,
            args: vec![var_ref("e", span), var_ref("e", span)],
            span,
        },
        span,
    });
    function
}

/// MSL rigid-body inertia construction assigns a 3x3 matrix from a three-axis
/// vector through `diagonal(axisInertia)`.
fn inertia_diagonal_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("inertiaTensor", span);
    function.add_input(param("axisInertia", "Real", real_type(), vec![3], span));
    function.add_output(param("I", "Real", real_type(), vec![3, 3], span));
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("I", span),
        value: Expression::BuiltinCall {
            function: BuiltinFunction::Diagonal,
            args: vec![var_ref("axisInertia", span)],
            span,
        },
        span,
    });
    function
}

fn model_with_predefined_types() -> flat::Model {
    let mut model = flat::Model::new();
    model.predefined_types.real = real_type();
    model.predefined_types.integer = integer_type();
    model
}

fn call(argument: Expression, span: Span) -> flat::Equation {
    flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("f"),
            args: vec![argument],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    )
}

fn scalar_variable(name: &str, variability: Variability, span: Span) -> flat::Variable {
    let mut variable = flat::Variable::empty_with_span(span);
    variable.name = VarName::new(name);
    variable.variability = variability;
    variable
}

fn analyze(model: &flat::Model) -> Result<FunctionShapeAnalysis, ToDaeError> {
    FunctionShapeAnalysis::analyze(model, &EvalContext::new())
}

/// ACCEPTED: an Integer literal argument proves the result extent (MLS §12.2).
#[test]
fn integer_literal_argument_proves_a_value_dependent_result_extent() {
    let mut sources = SourceMap::new();
    let source = sources.add("literal_extent.mo", "f(3);");
    let span = Span::from_offsets(source, 0, 5);
    let mut model = model_with_predefined_types();
    model.add_function(value_shaped_function(span));
    model.add_equation(call(integer_literal(3, span), span));

    let analysis = analyze(&model).expect("a literal extent is an MLS §4.4.2 evaluable dimension");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization");
    };
    assert_eq!(certificate.fixed_results(), vec![vec![3]]);
    assert_eq!(
        certificate.key.input_values,
        vec![Some(ProvenValue::Integer(3))]
    );
}

#[test]
fn identity_body_proves_the_exact_square_result_shape() {
    let mut sources = SourceMap::new();
    let source = sources.add("identity_body.mo", "identity_body(3);");
    let span = Span::from_offsets(source, 0, 17);
    let mut model = model_with_predefined_types();
    model.add_function(identity_body_function(span));
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("identity_body"),
            args: vec![integer_literal(3, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let analysis = analyze(&model).expect("identity(n) proves Integer[n,n]");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization")
    };
    assert_eq!(certificate.fixed_results(), vec![vec![3, 3]]);
}

#[test]
fn cross_body_proves_one_common_three_vector_shape() {
    let mut sources = SourceMap::new();
    let source = sources.add("cross_body.mo", "cross_body({1,2,3},{4,5,6});");
    let span = Span::from_offsets(source, 0, 31);
    let mut model = model_with_predefined_types();
    model.add_function(cross_body_function(span));
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("cross_body"),
            args: vec![array_argument(3, span), array_argument(3, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let analysis = analyze(&model).expect("cross(x,y) proves one common [3] shape");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization")
    };
    assert_eq!(certificate.fixed_results(), vec![vec![3]]);
}

#[test]
fn skew_body_proves_one_compact_three_by_three_matrix_shape() {
    let mut sources = SourceMap::new();
    let source = sources.add("skew_body.mo", "skew_body({1,2,3});");
    let span = Span::from_offsets(source, 0, 21);
    let mut model = model_with_predefined_types();
    model.add_function(skew_body_function(span));
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("skew_body"),
            args: vec![array_argument(3, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let analysis = analyze(&model).expect("skew(x) proves one compact [3,3] shape");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization")
    };
    assert_eq!(certificate.fixed_results(), vec![vec![3, 3]]);
}

#[test]
fn vector_body_proves_the_checked_product_as_one_extent() {
    let mut sources = SourceMap::new();
    let source = sources.add("vector_body.mo", "vector_body([{{1.0},{2.0},{3.0}}]);");
    let span = Span::from_offsets(source, 0, 35);
    let mut model = model_with_predefined_types();
    model.add_function(vector_body_function(span));
    let columns = [1, 2, 3]
        .into_iter()
        .map(|_| array_argument(1, span))
        .collect();
    let row = Expression::Array {
        elements: columns,
        kind: rumoca_core::ArrayConstructor::Array,
        span,
    };
    let tensor = Expression::Array {
        elements: vec![row],
        kind: rumoca_core::ArrayConstructor::Array,
        span,
    };
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("vector_body"),
            args: vec![tensor],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let analysis = analyze(&model).expect("ARR-015 vector input proves one rank-one result");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization")
    };
    assert_eq!(
        certificate.parameters,
        vec![FunctionValueShape::Fixed(vec![1, 3, 1])]
    );
    assert_eq!(certificate.fixed_results(), vec![vec![3]]);
}

#[test]
fn msl_planar_rotation_outer_product_proves_a_compact_matrix_shape() {
    let mut sources = SourceMap::new();
    let source = sources.add(
        "planar_rotation_outer_product.mo",
        "planarRotation({1.0,2.0,3.0});",
    );
    let span = Span::from_offsets(source, 0, 33);
    let mut model = model_with_predefined_types();
    model.add_function(planar_rotation_outer_product_function(span));
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("planarRotation"),
            args: vec![array_argument(3, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let analysis = analyze(&model).expect("ARR-042 retains the two vector domains compactly");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization")
    };
    assert_eq!(
        certificate.parameters,
        vec![FunctionValueShape::Fixed(vec![3])]
    );
    assert_eq!(certificate.fixed_results(), vec![vec![3, 3]]);
}

#[test]
fn msl_inertia_diagonal_proves_a_compact_square_shape() {
    let mut sources = SourceMap::new();
    let source = sources.add("inertia_diagonal.mo", "inertiaTensor({1.0,2.0,3.0});");
    let span = Span::from_offsets(source, 0, 32);
    let mut model = model_with_predefined_types();
    model.add_function(inertia_diagonal_function(span));
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("inertiaTensor"),
            args: vec![array_argument(3, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let analysis = analyze(&model).expect("ARR-041 reuses one vector domain for both axes");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization")
    };
    assert_eq!(
        certificate.parameters,
        vec![FunctionValueShape::Fixed(vec![3])]
    );
    assert_eq!(certificate.fixed_results(), vec![vec![3, 3]]);
}

#[test]
fn runtime_subscript_uses_its_proven_result_shape_without_evaluating_its_value() {
    let mut sources = SourceMap::new();
    let source = sources.add("index_shape.mo", "A[:,choose(A)]");
    let span = Span::from_offsets(source, 0, 14);
    let mut values = ShapeEnvironment::with_capacity(1);
    values.insert(VarName::new("A"), vec![3, 4]);
    let index = Expression::FunctionCall {
        name: Reference::new("choose"),
        args: vec![var_ref("A", span)],
        is_constructor: false,
        span,
    };
    let selection = Expression::Index {
        base: Box::new(var_ref("A", span)),
        subscripts: vec![
            Subscript::colon(span),
            Subscript::expr(Box::new(index), span),
        ],
        span,
    };
    for (result, expected) in [(vec![], vec![3]), (vec![2], vec![3, 2])] {
        let shape = expression_shape(&selection, &values, &mut |_, _, _, _, _| {
            Ok::<_, ToDaeError>(FunctionValueShape::Fixed(result.clone()))
        });
        assert_eq!(shape.unwrap(), expected);
    }
    assert!(expression_shape(&selection, &values, &mut reject_shape_call).is_err());
}

#[test]
fn outer_product_preserves_unequal_vector_extents_in_source_order() {
    let mut sources = SourceMap::new();
    let source = sources.add("outer_product_shape.mo", "outerProduct(x,y)");
    let span = Span::from_offsets(source, 0, 17);
    let mut values = ShapeEnvironment::with_capacity(2);
    values.insert(VarName::new("x"), vec![2]);
    values.insert(VarName::new("y"), vec![5]);
    let expression = Expression::BuiltinCall {
        function: BuiltinFunction::OuterProduct,
        args: vec![var_ref("x", span), var_ref("y", span)],
        span,
    };

    let shape = expression_shape(&expression, &values, &mut reject_shape_call)
        .expect("two vector domains own the result axes in source order");
    assert_eq!(shape, vec![2, 5]);
}

#[test]
fn matrix_builtins_reject_invalid_vector_operands() {
    let mut sources = SourceMap::new();
    let source = sources.add("matrix_operand.mo", "diagonal(A); outerProduct(A,v)");
    let span = Span::from_offsets(source, 0, 32);
    let mut values = ShapeEnvironment::with_capacity(2);
    values.insert(VarName::new("A"), vec![2, 2]);
    values.insert(VarName::new("v"), vec![3]);
    for expression in [
        Expression::BuiltinCall {
            function: BuiltinFunction::Diagonal,
            args: vec![var_ref("A", span)],
            span,
        },
        Expression::BuiltinCall {
            function: BuiltinFunction::OuterProduct,
            args: vec![var_ref("A", span), var_ref("v", span)],
            span,
        },
        Expression::BuiltinCall {
            function: BuiltinFunction::Skew,
            args: vec![var_ref("A", span)],
            span,
        },
    ] {
        let error = expression_shape(&expression, &values, &mut reject_shape_call)
            .expect_err("matrix operands must not be accepted as vectors");
        assert!(matches!(
            error,
            ToDaeError::UnsupportedFlatSemantics { feature, detail, .. }
                if feature == "function shape proof"
                    && detail == "expression shapes are inconsistent"
        ));
    }

    values.insert(VarName::new("short"), vec![2]);
    let skew = Expression::BuiltinCall {
        function: BuiltinFunction::Skew,
        args: vec![var_ref("short", span)],
        span,
    };
    assert!(expression_shape(&skew, &values, &mut reject_shape_call).is_err());
}

#[test]
fn matrix_builtins_reject_wrong_arity() {
    let mut sources = SourceMap::new();
    let source = sources.add("builtin_arity.mo", "diagonal(); outerProduct(v)");
    let span = Span::from_offsets(source, 0, 27);
    let values = ShapeEnvironment::with_capacity(0);
    let cases = [
        (
            Expression::BuiltinCall {
                function: BuiltinFunction::Diagonal,
                args: Vec::new(),
                span,
            },
            "diagonal requires one vector, found 0 arguments",
        ),
        (
            Expression::BuiltinCall {
                function: BuiltinFunction::OuterProduct,
                args: vec![var_ref("v", span)],
                span,
            },
            "outerProduct requires two vectors, found 1 arguments",
        ),
        (
            Expression::BuiltinCall {
                function: BuiltinFunction::Skew,
                args: Vec::new(),
                span,
            },
            "skew requires one 3-vector argument",
        ),
    ];
    for (expression, expected) in cases {
        let error = expression_shape(&expression, &values, &mut reject_shape_call)
            .expect_err("wrong builtin arity must remain a typed rejection");
        assert!(matches!(
            error,
            ToDaeError::UnsupportedFlatSemantics { feature, detail, .. }
                if feature == "function shape proof" && detail == expected
        ));
    }
}

/// ACCEPTED: two distinct proven values own two distinct specializations, so
/// neither result is mis-shaped by the other's extent.
#[test]
fn distinct_proven_values_own_distinct_specializations() {
    let mut sources = SourceMap::new();
    let source = sources.add("two_extents.mo", "f(3); f(5);");
    let first = Span::from_offsets(source, 0, 5);
    let second = Span::from_offsets(source, 6, 11);
    let mut model = model_with_predefined_types();
    model.add_function(value_shaped_function(first));
    model.add_equation(call(integer_literal(3, first), first));
    model.add_equation(call(integer_literal(5, second), second));

    let analysis = analyze(&model).expect("both extents are evaluable");
    let certificates = analysis.certificates();
    assert_eq!(certificates.len(), 2);
    let mut results: Vec<_> = certificates
        .iter()
        .map(|certificate| certificate.fixed_results())
        .collect();
    results.sort();
    assert_eq!(results, vec![vec![vec![3]], vec![vec![5]]]);
}

/// ACCEPTED: a model `parameter` whose binding the translation-time fixed point
/// settled is a parameter expression in the sense MLS §12.2 admits.
#[test]
fn settled_model_parameter_proves_a_value_dependent_result_extent() {
    let mut sources = SourceMap::new();
    let source = sources.add("parameter_extent.mo", "parameter Integer m = 3; f(m);");
    let span = Span::from_offsets(source, 0, 29);
    let mut model = model_with_predefined_types();
    model.add_function(value_shaped_function(span));
    let mut declaration = scalar_variable("m", Variability::Parameter(Default::default()), span);
    declaration.binding = Some(integer_literal(3, span));
    model.variables.insert(VarName::new("m"), declaration);
    model.add_equation(call(var_ref("m", span), span));

    let mut constants = EvalContext::new();
    constants.add_parameter("m", EvalValue::Integer(3));
    let analysis = FunctionShapeAnalysis::analyze(&model, &constants)
        .expect("a settled parameter is an MLS §4.5 evaluable value");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization");
    };
    assert_eq!(certificate.fixed_results(), vec![vec![3]]);
}

/// ACCEPTED: exact Integer arithmetic over a proven value is still an extent.
#[test]
fn integer_arithmetic_over_a_proven_value_is_an_extent() {
    let mut sources = SourceMap::new();
    let source = sources.add("arithmetic_extent.mo", "f(2*3);");
    let span = Span::from_offsets(source, 0, 7);
    let mut model = model_with_predefined_types();
    model.add_function(value_shaped_function(span));
    model.add_equation(call(
        Expression::Binary {
            op: rumoca_core::OpBinary::Mul,
            lhs: Box::new(integer_literal(2, span)),
            rhs: Box::new(integer_literal(3, span)),
            span,
        },
        span,
    ));

    let analysis = analyze(&model).expect("exact Integer arithmetic is evaluable");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization");
    };
    assert_eq!(certificate.fixed_results(), vec![vec![6]]);
}

/// REJECTED: a continuous-time argument has no translation-time value, so the
/// dimension it would name stays the named `ED019` rejection rather than a
/// guessed extent.
#[test]
fn unsettled_argument_keeps_the_named_value_proof_rejection() {
    let mut sources = SourceMap::new();
    let source = sources.add("runtime_extent.mo", "Real u; f(u);");
    let span = Span::from_offsets(source, 0, 13);
    let mut model = model_with_predefined_types();
    model.add_function(value_shaped_function(span));
    model.variables.insert(
        VarName::new("u"),
        scalar_variable("u", Variability::Continuous(Default::default()), span),
    );
    model.add_equation(call(var_ref("u", span), span));

    let Err(error) = analyze(&model) else {
        panic!("an extent over a simulation-time value must not be accepted");
    };
    let ToDaeError::UnsupportedFlatSemantics {
        feature, detail, ..
    } = error
    else {
        panic!("the rejection must stay the function shape proof owner");
    };
    assert_eq!(feature, "function shape proof");
    assert!(
        detail.contains("extent depends on the value of scalar `n`"),
        "the rejection must name the scalar whose value is missing, got: {detail}"
    );
}

/// REJECTED: a formal parameter must not read an enclosing model coordinate's
/// value through a shadowed flat name. `n` is settled in the model scope and
/// the call argument is not evaluable, so the extent stays unproven.
#[test]
fn a_shadowing_formal_does_not_inherit_the_model_value() {
    let mut sources = SourceMap::new();
    let source = sources.add(
        "shadowed_extent.mo",
        "parameter Integer n = 7; Real u; f(u);",
    );
    let span = Span::from_offsets(source, 0, 37);
    let mut model = model_with_predefined_types();
    model.add_function(value_shaped_function(span));
    let mut settled = scalar_variable("n", Variability::Parameter(Default::default()), span);
    settled.binding = Some(integer_literal(7, span));
    model.variables.insert(VarName::new("n"), settled);
    model.variables.insert(
        VarName::new("u"),
        scalar_variable("u", Variability::Continuous(Default::default()), span),
    );
    model.add_equation(call(var_ref("u", span), span));

    let mut constants = EvalContext::new();
    constants.add_parameter("n", EvalValue::Integer(7));
    let Err(error) = FunctionShapeAnalysis::analyze(&model, &constants) else {
        panic!("the formal `n` must not fold to the model coordinate `n`");
    };
    let ToDaeError::UnsupportedFlatSemantics { detail, .. } = error else {
        panic!("the rejection must stay the function shape proof owner");
    };
    assert!(
        detail.contains("extent depends on the value of scalar `n`"),
        "shadowing must leave the formal unproven, got: {detail}"
    );
}

/// A `Real` value is never an extent: MLS §4.4.2 restricts a dimension to
/// Integer or enumeration/Boolean, so a whole-valued `Real` must not widen it.
#[test]
fn a_real_value_does_not_name_an_extent() {
    assert_eq!(ProvenValue::from_settled(&EvalValue::Real(3.0)), None);
    assert_eq!(ProvenValue::Boolean(true).extent(), None);
    assert_eq!(ProvenValue::Integer(3).extent(), Some(3));
}

/// `function g input Real x[:]; output Real y[2]; protected Integer m = size(x, 1);
///  Real phi[m]; end g;`
fn local_shaped_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("g", span);
    function.add_input(
        param("x", "Real", real_type(), vec![0], span)
            .with_shape_expr(vec![Subscript::colon(span)]),
    );
    function.add_output(param("y", "Real", real_type(), vec![2], span));
    function.add_local(
        param("m", "Integer", integer_type(), Vec::new(), span).with_default(
            Expression::BuiltinCall {
                function: rumoca_core::BuiltinFunction::Size,
                args: vec![var_ref("x", span), integer_literal(1, span)],
                span,
            },
        ),
    );
    function.add_local(
        param("phi", "Real", real_type(), vec![0], span)
            .with_shape_expr(vec![Subscript::expr(Box::new(var_ref("m", span)), span)]),
    );
    function
}

fn simple_target(name: &str, span: Span) -> rumoca_core::ComponentReference {
    rumoca_core::ComponentReference::construct(
        true,
        span,
        vec![rumoca_core::ComponentRefPart {
            ident: name.to_string(),
            span,
            subs: Vec::new(),
            def_id: rumoca_core::DefId::new(1),
        }],
    )
    .expect("fixture assignment target is well formed")
}

fn array_argument(extent: usize, span: Span) -> Expression {
    Expression::Array {
        elements: (0..extent)
            .map(|ordinal| Expression::Literal {
                value: Literal::Real(ordinal as f64),
                span,
            })
            .collect(),
        kind: rumoca_core::ArrayConstructor::Array,
        span,
    }
}

/// ACCEPTED: MLS §12.4.4 makes a protected declaration equation the value that
/// holds on entry, so a later local's extent may be written over it.
#[test]
fn an_unassigned_local_declaration_value_proves_a_later_local_extent() {
    let mut sources = SourceMap::new();
    let source = sources.add("local_extent.mo", "g({1.0,2.0,3.0});");
    let span = Span::from_offsets(source, 0, 16);
    let mut model = model_with_predefined_types();
    model.add_function(local_shaped_function(span));
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("g"),
            args: vec![array_argument(3, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let analysis = analyze(&model).expect("`size(x, 1)` settles `m` on entry");
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization");
    };
    assert_eq!(certificate.values.get(&VarName::new("phi")).unwrap(), &[3]);
}

/// REJECTED: a local the body assigns has no single entry value, so its
/// declaration equation must not name a later extent.
#[test]
fn an_assigned_local_does_not_prove_a_later_extent() {
    let mut sources = SourceMap::new();
    let source = sources.add("assigned_local.mo", "g({1.0,2.0,3.0});");
    let span = Span::from_offsets(source, 0, 16);
    let mut model = model_with_predefined_types();
    let mut function = local_shaped_function(span);
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("m", span),
        value: integer_literal(1, span),
        span,
    });
    model.add_function(function);
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("g"),
            args: vec![array_argument(3, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let Err(error) = analyze(&model) else {
        panic!("a reassigned local must not settle a later extent");
    };
    let ToDaeError::UnsupportedFlatSemantics { detail, .. } = error else {
        panic!("the rejection must stay the function shape proof owner");
    };
    assert!(
        detail.contains("extent depends on the value of scalar `m`"),
        "a reassigned local must leave the extent unproven, got: {detail}"
    );
}

/// REJECTED: value recursion without a translation-time fixed point is bounded
/// and reported, never left to exhaust the process stack.
#[test]
fn value_recursion_without_a_fixed_point_is_bounded() {
    assert_value_recursion_bound_is_reported();
}

/// Stack a thread far smaller than any platform default runs the analysis on:
/// the proof walks a chain of distinct specializations iteratively, so its
/// native stack use does not grow with the chain the bound admits.
const SMALL_STACK_BYTES: usize = 256 * 1024;

/// The bounded rejection holds on a small native stack.
#[test]
fn value_recursion_bound_is_reported_on_a_small_stack() {
    std::thread::Builder::new()
        .stack_size(SMALL_STACK_BYTES)
        .spawn(assert_value_recursion_bound_is_reported)
        .expect("spawn the small-stack analysis")
        .join()
        .expect("the analysis stays within a small stack");
}

/// `function f input Integer n; output Real y[n]; algorithm y := f(n + 1);`
/// called as `f(1)`: every activation proves a strictly larger argument.
fn assert_value_recursion_bound_is_reported() {
    let mut sources = SourceMap::new();
    let source = sources.add("unbounded.mo", "f(1);");
    let span = Span::from_offsets(source, 0, 5);
    let mut model = model_with_predefined_types();
    let mut function = value_shaped_function(span);
    // `y := f(n + 1)` — every activation proves a strictly larger argument.
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("y", span),
        value: Expression::FunctionCall {
            name: Reference::new("f"),
            args: vec![Expression::Binary {
                op: rumoca_core::OpBinary::Add,
                lhs: Box::new(var_ref("n", span)),
                rhs: Box::new(integer_literal(1, span)),
                span,
            }],
            is_constructor: false,
            span,
        },
        span,
    });
    model.add_function(function);
    model.add_equation(call(integer_literal(1, span), span));

    let Err(error) = analyze(&model) else {
        panic!("unbounded value recursion must be reported");
    };
    let ToDaeError::UnsupportedFlatSemantics {
        feature, detail, ..
    } = error
    else {
        panic!("the rejection must be a typed unsupported-semantics report");
    };
    assert_eq!(feature, "function shape specialization");
    assert!(
        detail.contains("nested value-proven specializations"),
        "the rejection must state the bound it exceeded, got: {detail}"
    );
    assert!(
        !detail.contains("no translation-time fixed point"),
        "the report must not claim a proof this analysis does not have: {detail}"
    );
}

/// `function f input Integer n; output Real y; algorithm y := 1 + f(n - 1);`
///
/// The result is a scalar, so no declared dimension reads `n`.
fn scalar_recursive_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("f", span);
    function.add_input(param("n", "Integer", integer_type(), Vec::new(), span));
    function.add_output(param("y", "Real", real_type(), Vec::new(), span));
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("y", span),
        value: Expression::Binary {
            op: rumoca_core::OpBinary::Add,
            lhs: Box::new(Expression::Literal {
                value: Literal::Real(1.0),
                span,
            }),
            rhs: Box::new(Expression::FunctionCall {
                name: Reference::new("f"),
                args: vec![Expression::Binary {
                    op: rumoca_core::OpBinary::Sub,
                    lhs: Box::new(var_ref("n", span)),
                    rhs: Box::new(integer_literal(1, span)),
                    span,
                }],
                is_constructor: false,
                span,
            }),
            span,
        },
        span,
    });
    function
}

/// ACCEPTED: a value no declared dimension reads stays out of the key, so a
/// recursive call repeats its key and the analysis terminates on the memo.
///
/// This is the property the depth bound must never be asked to supply: nothing
/// about `f(n) = 1 + f(n - 1)` is value-dependent, so it must keep the single
/// specialization it had before values entered the key at all.
#[test]
fn scalar_valued_recursion_reuses_one_specialization() {
    let mut sources = SourceMap::new();
    let source = sources.add("scalar_recursion.mo", "f(3);");
    let span = Span::from_offsets(source, 0, 5);
    let mut model = model_with_predefined_types();
    model.add_function(scalar_recursive_function(span));
    model.add_equation(call(integer_literal(3, span), span));

    let analysis =
        analyze(&model).expect("a recursion whose shapes read no value keeps one specialization");
    assert_eq!(analysis.certificates().len(), 1);
    assert_eq!(analysis.certificates()[0].key.input_values, vec![None]);
}

/// ACCEPTED: a value-keyed recursion whose argument converges reaches its base
/// value and stops, well inside the bound.
#[test]
fn converging_value_keyed_recursion_terminates() {
    let mut sources = SourceMap::new();
    let source = sources.add("converging.mo", "q(8);");
    let span = Span::from_offsets(source, 0, 5);
    let mut model = model_with_predefined_types();
    // `function q input Integer m; output Real y[m]; algorithm y[1] := q(integer(m/2))[1];`
    let mut function = rumoca_core::Function::new("q", span);
    function.add_input(param("m", "Integer", integer_type(), Vec::new(), span));
    function.add_output(
        param("y", "Real", real_type(), vec![0], span)
            .with_shape_expr(vec![Subscript::expr(Box::new(var_ref("m", span)), span)]),
    );
    let halved = Expression::BuiltinCall {
        function: rumoca_core::BuiltinFunction::Integer,
        args: vec![Expression::Binary {
            op: rumoca_core::OpBinary::Div,
            lhs: Box::new(var_ref("m", span)),
            rhs: Box::new(integer_literal(2, span)),
            span,
        }],
        span,
    };
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("y", span),
        value: Expression::FunctionCall {
            name: Reference::new("q"),
            args: vec![halved],
            is_constructor: false,
            span,
        },
        span,
    });
    model.add_function(function);
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("q"),
            args: vec![integer_literal(8, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let analysis = analyze(&model).expect("a halving argument reaches its base value");
    // 8, 4, 2, 1, 0 — the chain stops when `integer(0/2)` repeats the key.
    let mut extents: Vec<_> = analysis
        .certificates()
        .iter()
        .map(|certificate| certificate.fixed_results())
        .collect();
    extents.sort();
    assert_eq!(
        extents,
        vec![
            vec![vec![0]],
            vec![vec![1]],
            vec![vec![2]],
            vec![vec![4]],
            vec![vec![8]]
        ]
    );
}

/// A value no dimension reads must not split specializations: ten calls that
/// differ only in such a value are one DAE function, not ten identical ones.
#[test]
fn a_value_no_dimension_reads_does_not_split_specializations() {
    let mut sources = SourceMap::new();
    let source = sources.add("unsplit.mo", "g(1,u); g(2,u);");
    let span = Span::from_offsets(source, 0, 15);
    let mut model = model_with_predefined_types();
    // `function g input Integer n; input Real u; output Real y; algorithm y := u;`
    let mut function = rumoca_core::Function::new("g", span);
    function.add_input(param("n", "Integer", integer_type(), Vec::new(), span));
    function.add_input(param("u", "Real", real_type(), Vec::new(), span));
    function.add_output(param("y", "Real", real_type(), Vec::new(), span));
    function.body.push(rumoca_core::Statement::Assignment {
        comp: simple_target("y", span),
        value: var_ref("u", span),
        span,
    });
    model.add_function(function);
    model.variables.insert(
        VarName::new("u"),
        scalar_variable("u", Variability::Continuous(Default::default()), span),
    );
    for ordinal in 1..=10 {
        model.add_equation(flat::Equation::new(
            Expression::FunctionCall {
                name: Reference::new("g"),
                args: vec![integer_literal(ordinal, span), var_ref("u", span)],
                is_constructor: false,
                span,
            },
            span,
            flat::EquationOrigin::ComponentEquation {
                component: String::new(),
            },
        ));
    }

    let analysis = analyze(&model).expect("no declared dimension reads `n`");
    assert_eq!(analysis.certificates().len(), 1);
}

/// MLS §12.7.1 gives a `derivative` function's inputs as all original inputs
/// followed by one derivative "for each input containing reals". An
/// `ExternalObject` (MLS §12.9.7) holds opaque external state and contains no
/// Real, so it is passed through without a tangent exactly like an Integer or
/// Boolean input, while an adjacent Real input still gains one. This is the
/// exact shape of the MSL `Modelica.Blocks.Tables` interpolation functions,
/// whose `tableID` input is an `ExternalObject`.
#[test]
fn an_external_object_input_carries_no_tangent_while_a_real_input_does() {
    let mut sources = SourceMap::new();
    let source = sources.add("external_object_derivative.mo", "f(1.0, 1.0);");
    let span = Span::from_offsets(source, 0, 12);

    let handle_type = TypeId::new(90);
    let handle_def_id = DefId::new(50);
    let mut model = model_with_predefined_types();

    // MLS §12.9.7: an ExternalObject value is produced only by its own
    // constructor, an external function that returns the external-object type.
    let mut constructor = rumoca_core::Function::new("Handle", span);
    constructor.add_input(param("seed", "Real", real_type(), Vec::new(), span));
    constructor.add_output(
        param("handle", "Handle", handle_type, Vec::new(), span).with_type_def_id(handle_def_id),
    );
    constructor.external = Some(rumoca_core::ExternalFunction {
        language: "C".to_string(),
        function_name: Some("make_handle".to_string()),
        output_name: Some("handle".to_string()),
        args: Vec::new(),
        annotations: Vec::new(),
    });
    model.add_function(constructor);

    // The derivative function's declared inputs are (tableID, u, der_u): the
    // ExternalObject and Real originals, then one tangent for the Real input.
    let mut derivative = rumoca_core::Function::new("f_der", span);
    derivative.add_input(
        param("tableID", "Handle", handle_type, Vec::new(), span).with_type_def_id(handle_def_id),
    );
    derivative.add_input(param("u", "Real", real_type(), Vec::new(), span));
    derivative.add_input(param("der_u", "Real", real_type(), Vec::new(), span));
    derivative.add_output(param("der_y", "Real", real_type(), Vec::new(), span));
    model.add_function(derivative);
    let derivative_instance = model.functions[&VarName::new("f_der")]
        .instance_id
        .expect("Flat assigns the derivative function an exact instance");

    let mut primal = rumoca_core::Function::new("f", span);
    primal.add_input(
        param("tableID", "Handle", handle_type, Vec::new(), span).with_type_def_id(handle_def_id),
    );
    primal.add_input(param("u", "Real", real_type(), Vec::new(), span));
    primal.add_output(param("y", "Real", real_type(), Vec::new(), span));
    primal.derivatives.push(rumoca_core::DerivativeAnnotation {
        derivative_function: exact_function_reference("f_der", derivative_instance),
        order: 1,
        inputs: vec![
            rumoca_core::FunctionDerivativeInput::Differentiate,
            rumoca_core::FunctionDerivativeInput::Differentiate,
        ],
    });
    model.add_function(primal);

    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("f"),
            args: vec![literal(1.0, span), literal(1.0, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let analysis =
        analyze(&model).expect("an ExternalObject input carries no tangent (MLS §12.7.1)");
    let [derivative_certificate] = analysis.derivatives() else {
        panic!("the primal's order-1 annotation is discovered exactly once");
    };
    let specialized = &analysis.certificates()[derivative_certificate.target];
    assert_eq!(specialized.key.function, VarName::new("f_der"));
    assert_eq!(
        specialized.key.inputs,
        vec![FunctionValueShape::Fixed(Vec::new()); 3],
        "the ExternalObject `tableID` gains no tangent while the Real `u` does, so the specialized signature is (tableID, u, der_u)"
    );
}

/// A Real-bearing record reaching derivative specialization has not been
/// decomposed into its scalar fields, so the rejection that names that
/// requirement stays reachable rather than silently dropping the record's Real
/// tangents.
#[test]
fn a_real_bearing_record_input_still_requires_decomposition() {
    let mut sources = SourceMap::new();
    let source = sources.add("record_derivative.mo", "g(1.0);");
    let span = Span::from_offsets(source, 0, 7);
    let (mut model, _pair_constructor, _left) = pair_constructor_model(span);
    model.predefined_types.real = real_type();
    model.predefined_types.integer = integer_type();

    let record_type = TypeId::new(91);
    let record_def_id = DefId::new(40);

    let mut derivative = rumoca_core::Function::new("g_der", span);
    derivative.add_input(
        param("p", "Pair", record_type, Vec::new(), span).with_type_def_id(record_def_id),
    );
    derivative.add_input(param("der_left", "Real", real_type(), Vec::new(), span));
    derivative.add_input(param("der_right", "Real", real_type(), Vec::new(), span));
    derivative.add_output(param("der_y", "Real", real_type(), Vec::new(), span));
    model.add_function(derivative);
    let derivative_instance = model.functions[&VarName::new("g_der")]
        .instance_id
        .expect("Flat assigns the derivative function an exact instance");

    let mut primal = rumoca_core::Function::new("g", span);
    primal.add_input(
        param("p", "Pair", record_type, Vec::new(), span).with_type_def_id(record_def_id),
    );
    primal.add_output(param("y", "Real", real_type(), Vec::new(), span));
    primal.derivatives.push(rumoca_core::DerivativeAnnotation {
        derivative_function: exact_function_reference("g_der", derivative_instance),
        order: 1,
        inputs: vec![rumoca_core::FunctionDerivativeInput::Differentiate],
    });
    model.add_function(primal);

    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("g"),
            args: vec![literal(1.0, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));

    let Err(error) = analyze(&model) else {
        panic!("a Real-bearing record input must keep its decomposition rejection");
    };
    assert!(
        matches!(
            error,
            ToDaeError::UnsupportedFlatSemantics {
                ref feature,
                ref detail,
                ..
            } if feature == "function derivative"
                && detail == "record inputs must be decomposed before derivative specialization"
        ),
        "unexpected error: {error:?}"
    );
}

/// `function g input Real A[:, size(A, 1)]; output Real y[2]; end g;`
fn self_extent_function(span: Span) -> rumoca_core::Function {
    let mut function = rumoca_core::Function::new("g", span);
    function.add_input(
        param("A", "Real", real_type(), vec![0, 0], span).with_shape_expr(vec![
            Subscript::colon(span),
            Subscript::expr(
                Box::new(Expression::BuiltinCall {
                    function: rumoca_core::BuiltinFunction::Size,
                    args: vec![var_ref("A", span), integer_literal(1, span)],
                    span,
                }),
                span,
            ),
        ]),
    );
    function.add_output(param("y", "Real", real_type(), vec![2], span));
    function
}

fn matrix_argument(rows: usize, columns: usize, span: Span) -> Expression {
    Expression::Array {
        elements: (0..rows).map(|_| array_argument(columns, span)).collect(),
        kind: rumoca_core::ArrayConstructor::Array,
        span,
    }
}

fn analysis_of_self_extent_call(rows: usize, columns: usize) -> Result<usize, String> {
    let mut sources = SourceMap::new();
    let source = sources.add("self_extent.mo", "g({{1.0}});");
    let span = Span::from_offsets(source, 0, 10);
    let mut model = model_with_predefined_types();
    model.add_function(self_extent_function(span));
    model.add_equation(flat::Equation::new(
        Expression::FunctionCall {
            name: Reference::new("g"),
            args: vec![matrix_argument(rows, columns, span)],
            is_constructor: false,
            span,
        },
        span,
        flat::EquationOrigin::ComponentEquation {
            component: String::new(),
        },
    ));
    let analysis = analyze(&model).map_err(|error| error.to_string())?;
    let [certificate] = analysis.certificates() else {
        panic!("one call has one specialization");
    };
    let shape = certificate
        .values
        .get(&VarName::new("A"))
        .ok_or("missing exact input shape")?;
    Ok(shape.iter().sum::<u32>() as usize)
}

/// MLS §12.2: a later dimension of a formal may read an earlier axis of the
/// same formal, which the call site's shape settles.
#[test]
fn a_formal_extent_may_read_an_earlier_axis_of_the_same_formal() {
    assert_eq!(analysis_of_self_extent_call(2, 2), Ok(4));
}

/// REJECTED: an actual whose second axis disagrees with its own first axis.
#[test]
fn an_actual_disagreeing_with_the_self_referring_extent_is_rejected() {
    assert!(analysis_of_self_extent_call(2, 3).is_err());
}
