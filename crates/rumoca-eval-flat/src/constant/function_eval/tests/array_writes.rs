//! Writes to array elements and slices in a function body, and the declared
//! extents they have to respect (MLS 3.6 §10.5).

use super::*;

/// A `Real y[n]` formal whose extent is only written in `shape_expr`.
///
/// This is the shape Flat gives
/// `Modelica.Electrical.Polyphase.Functions.symmetricOrientation`: the
/// declared dimension names an input, so `effective_type` carries `0` and
/// only `shape_expr` names `n`.
fn real_vector_param(name: &str, extent: &str) -> rumoca_core::FunctionParam {
    let real = rumoca_core::TypeId::new(1);
    let effective_type = rumoca_core::EffectiveType::new(real, real, vec![0]).expect("vector type");
    rumoca_core::FunctionParam::new(name, "Real", effective_type, test_span()).with_shape_expr(
        vec![Subscript::Expr {
            expr: Box::new(var_ref(extent)),
            span: test_span(),
        }],
    )
}

/// An `Integer y[extent]` formal whose extent is a literal dimension.
fn integer_vector_param(name: &str, extent: i64) -> rumoca_core::FunctionParam {
    let integer = rumoca_core::TypeId::new(2);
    let effective_type =
        rumoca_core::EffectiveType::new(integer, integer, vec![extent]).expect("vector type");
    rumoca_core::FunctionParam::new(name, "Integer", effective_type, test_span())
}

fn integer_vector(values: &[i64]) -> Expression {
    Expression::Array {
        elements: values.iter().copied().map(integer_literal).collect(),
        kind: rumoca_core::ArrayConstructor::Array,
        span: Span::DUMMY,
    }
}

fn array_result(values: &[i64]) -> Function {
    let mut function = Function::new("readDigits", test_span());
    function.add_output(integer_vector_param("v", values.len() as i64));
    function.body = vec![assign(component_reference("v"), integer_vector(values))];
    function
}

#[test]
fn the_first_result_keeps_its_shape_and_the_full_call_keeps_all_outputs() {
    let mut vector = array_result(&[7]);
    vector.add_output(integer_param("length"));
    vector
        .body
        .push(assign(component_reference("length"), integer_literal(1)));
    let expected = Value::Array(vec![Value::Integer(7)]);
    assert_eq!(
        fold(&vector).unwrap(),
        Value::Array(vec![expected.clone(), Value::Integer(1)])
    );
    let mut context = EvalContext::new();
    context.functions.insert("readDigits".into(), vector);
    assert_eq!(
        crate::constant::eval_expr_with_span(&call("readDigits", vec![]), &context, test_span())
            .unwrap(),
        expected
    );
}

#[test]
fn an_array_extent_does_not_determine_the_number_of_results() {
    let mut context = EvalContext::new();
    context
        .functions
        .insert("readDigits".into(), array_result(&[7, 9]));
    let mut caller = Function::new("caller", test_span());
    caller.add_output(integer_param("first"));
    caller.add_output(integer_param("second"));
    caller.body = vec![Statement::FunctionCall {
        comp: Reference::new("readDigits"),
        args: vec![],
        outputs: vec![
            Some(component_reference("first")),
            Some(component_reference("second")),
        ],
        span: test_span(),
    }];
    let result = eval_function(
        &caller,
        vec![],
        &context,
        &EvalLimits::default(),
        0,
        test_span(),
    );
    assert!(
        matches!(result, Err(EvalError::FunctionError { message, .. })
        if message.contains("2 output positions"))
    );
}

/// `function f() output Integer y[extent]; algorithm y[<target>] := <value>;`
fn slice_writer(extent: i64, target: Subscript, value: Expression) -> Function {
    let mut func = Function::new("test.sliceWriter", Span::DUMMY);
    func.add_output(integer_vector_param("y", extent));
    func.pure = true;
    func.body = vec![assign(element_target("y", vec![target]), value)];
    func
}

/// MLS 3.6 §10.4.1 gives `3:-1:1` the indices `{3, 2, 1}` (OMC 4.1.0 agrees),
/// and §10.5 writes the value into those slots in that order, so `Integer y[3]`
/// ends as `{3, 2, 1}` — the same answer OMC gives for the equivalent loop.
///
/// The unsigned slice arithmetic this replaced computed `(end - start)` on
/// `usize` and panicked with "attempt to subtract with overflow" in debug,
/// wrapping to a garbage length in release.
#[test]
fn descending_slice_target_writes_each_named_index() {
    let func = slice_writer(
        3,
        range_subscript(3, Some(-1), 1),
        integer_vector(&[1, 2, 3]),
    );
    assert_eq!(
        fold(&func).expect("descending slice folds"),
        Value::Array(vec![
            Value::Integer(3),
            Value::Integer(2),
            Value::Integer(1)
        ])
    );
}

/// MLS 3.6 §10.4.1 leaves `a:0:b` undefined and OMC rejects it ("Illegal
/// subscript 1:0:3"). It is reported, never divided by: the previous form
/// evaluated `(end - start) / step` and crashed in every profile.
#[test]
fn zero_step_slice_target_is_reported_not_divided_by() {
    let func = slice_writer(
        3,
        range_subscript(1, Some(0), 3),
        integer_vector(&[1, 2, 3]),
    );
    let error = fold(&func).expect_err("a zero step has no indices");
    assert!(
        matches!(error, EvalError::RangeError { .. }),
        "zero step is a range error: {error}"
    );
}

/// MLS 3.6 §10.6.1 requires both sides of an assignment to have the same sizes,
/// so the empty target `y[2:1]` takes an empty array and nothing else. OMC
/// rejects `y[{}] := {9}` as `Integer[0] := Integer[1]`; the previous form
/// passed its own size check, wrote nothing, and returned success.
#[test]
fn empty_slice_target_takes_only_an_empty_value() {
    let oversized = slice_writer(3, range_subscript(2, None, 1), integer_vector(&[9]));
    let error = fold(&oversized).expect_err("an empty target cannot take one element");
    assert!(
        matches!(error, EvalError::FunctionError { .. }),
        "size mismatch is reported: {error}"
    );

    let exact = slice_writer(3, range_subscript(2, None, 1), integer_vector(&[]));
    assert_eq!(
        fold(&exact).expect("an empty slice writes nothing"),
        Value::Array(vec![Value::Integer(0); 3])
    );
}

/// MLS 3.6 §10.5 gives `:` the whole dimension, so `y[:]` is a slice of exactly
/// `size(y, 1)` elements and is size-checked like any other. OMC rejects
/// `Integer[2] := Integer[4]`; treating `:` as a whole-value replacement let the
/// assignment resize the component, which is the very fallback the subscripted
/// dispatch exists to prevent.
#[test]
fn colon_slice_target_is_size_conformant_with_the_container() {
    let oversized = slice_writer(
        2,
        Subscript::Colon { span: test_span() },
        integer_vector(&[1, 2, 3, 4]),
    );
    let error = fold(&oversized).expect_err("`y[:]` cannot resize `y`");
    assert!(
        matches!(error, EvalError::FunctionError { .. }),
        "size mismatch is reported: {error}"
    );

    let exact = slice_writer(
        2,
        Subscript::Colon { span: test_span() },
        integer_vector(&[7, 8]),
    );
    assert_eq!(
        fold(&exact).expect("a conformant `y[:]` folds"),
        Value::Array(vec![Value::Integer(7), Value::Integer(8)])
    );

    let scalar = slice_writer(
        2,
        Subscript::Colon { span: test_span() },
        integer_literal(5),
    );
    assert!(
        fold(&scalar).is_err(),
        "a scalar cannot be assigned to a whole dimension"
    );
}

/// MLS 3.6 §12.2 lets a declared extent name an input, and an extent this
/// evaluator cannot settle refuses the call — exactly as an unsettleable
/// binding does. Falling back to the declared `0` built an empty container that
/// `size()` and later loops read as the component's real extent.
#[test]
fn unsettleable_declared_extent_refuses_the_call() {
    let mut func = Function::new("test.unsettled", Span::DUMMY);
    func.add_output(real_vector_param("y", "notInScope"));
    func.pure = true;
    func.body = vec![assign(
        element_target(
            "y",
            vec![Subscript::Index {
                value: 1,
                span: test_span(),
            }],
        ),
        real_literal(1.0),
    )];

    let error = fold(&func).expect_err("an unsettleable extent has no container");
    assert!(
        error.runtime_dependent_reason().is_some(),
        "an unknown extent leaves the value for the runtime: {error}"
    );
}

/// A declared extent that settles to a negative number is reported by name
/// rather than silently clamped.
#[test]
fn negative_declared_extent_is_reported() {
    let mut func = Function::new("test.negative", Span::DUMMY);
    func.add_input(integer_param("n"));
    func.add_output(real_vector_param("y", "n"));
    func.pure = true;
    func.body = vec![assign(component_reference("y"), real_literal(1.0))];

    let error = eval_function(
        &func,
        vec![Value::Integer(-2)],
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
    .expect_err("a negative extent is not a shape");
    assert!(error.to_string().contains("negative extent"), "{error}");
}

/// MLS 3.6 §10.6.13: an Integer written into a Real component is converted.
/// `Real y[2]` with `y[1] := 0` used to keep an `Integer` in the first slot, so
/// the folded array was `{Integer(0), Real(1.5)}` — structurally unequal to the
/// all-Real `{0.0, 1.5}` OMC returns, which silently broke the branch-agreement
/// comparison an if-expression fold depends on.
#[test]
fn element_write_coerces_to_the_declared_element_type() {
    let real = rumoca_core::TypeId::new(1);
    let effective_type = rumoca_core::EffectiveType::new(real, real, vec![2]).expect("vector type");
    let mut func = Function::new("test.realCoerce", Span::DUMMY);
    func.add_output(rumoca_core::FunctionParam::new(
        "y",
        "Real",
        effective_type,
        test_span(),
    ));
    func.pure = true;
    func.body = vec![
        assign(
            element_target(
                "y",
                vec![Subscript::Index {
                    value: 1,
                    span: test_span(),
                }],
            ),
            integer_literal(0),
        ),
        assign(
            element_target(
                "y",
                vec![Subscript::Index {
                    value: 2,
                    span: test_span(),
                }],
            ),
            real_literal(1.5),
        ),
    ];

    assert_eq!(
        fold(&func).expect("declared Real elements fold"),
        Value::Array(vec![Value::Real(0.0), Value::Real(1.5)])
    );
}

/// MLS 3.6 §10.5: `y[1] := 1.0; y[2] := 2.0;` writes two elements of the
/// declared `Real y[n]`, it does not replace `y` with the assigned scalar.
///
/// OMC 4.1.0 evaluates this function at `n = 3` to `{1.0, 2.0, 0.0}`; before
/// the target-dispatch fix the fold returned the scalar `2.0`, which is what
/// made `Modelica.Electrical.Polyphase.Examples.PolyphaseRectifier` read
/// `phase[4]` out of a three-element vector.
#[test]
fn element_assignment_writes_into_the_declared_extent() {
    let mut func = Function::new("test.fillTwo", Span::DUMMY);
    func.add_input(integer_param("n"));
    func.add_output(real_vector_param("y", "n"));
    func.pure = true;
    func.body = vec![
        assign(
            element_target(
                "y",
                vec![Subscript::Index {
                    value: 1,
                    span: test_span(),
                }],
            ),
            real_literal(1.0),
        ),
        assign(
            element_target(
                "y",
                vec![Subscript::Index {
                    value: 2,
                    span: test_span(),
                }],
            ),
            real_literal(2.0),
        ),
    ];

    let result = eval_function(
        &func,
        vec![Value::Integer(3)],
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
    .expect("fillTwo(3) folds");

    assert_eq!(
        result,
        Value::Array(vec![Value::Real(1.0), Value::Real(2.0), Value::Real(0.0)])
    );
}

/// An element write into an input is refused, as a whole write is (MLS 3.6
/// §12.2): the element is written in place, and an input has no slot to write.
#[test]
fn an_element_write_to_an_input_is_refused() {
    let mut func = Function::new("test.writeInput", Span::DUMMY);
    func.add_input(integer_param("n"));
    func.add_input(real_vector_param("u", "n"));
    func.add_output(real_param("y"));
    func.pure = true;
    func.body = vec![assign(
        element_target(
            "u",
            vec![Subscript::Index {
                value: 1,
                span: test_span(),
            }],
        ),
        real_literal(1.0),
    )];

    let error = eval_function(
        &func,
        vec![
            Value::Integer(2),
            Value::Array(vec![Value::Real(0.0), Value::Real(0.0)]),
        ],
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
    .expect_err("an input element is not assignable");
    assert!(
        error.to_string().contains("cannot assign to array: u"),
        "{error}"
    );
}

/// `y[4] := 1.0` into a declared `Real y[3]` is refused as out of bounds.
#[test]
fn an_element_write_past_the_extent_is_refused() {
    let mut func = Function::new("test.writePast", Span::DUMMY);
    func.add_input(integer_param("n"));
    func.add_output(real_vector_param("y", "n"));
    func.pure = true;
    func.body = vec![assign(
        element_target(
            "y",
            vec![Subscript::Index {
                value: 4,
                span: test_span(),
            }],
        ),
        real_literal(1.0),
    )];

    let error = eval_function(
        &func,
        vec![Value::Integer(3)],
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
    .expect_err("index 4 of a 3-vector");
    assert!(
        matches!(
            error,
            EvalError::IndexOutOfBounds {
                index: 4,
                size: 3,
                ..
            }
        ),
        "{error:?}"
    );
}

fn computed_index(name: &str) -> Subscript {
    Subscript::Expr {
        expr: Box::new(var_ref(name)),
        span: test_span(),
    }
}

fn computed_index_writer(value: Expression) -> Function {
    let mut func = Function::new("test.writeAt", Span::DUMMY);
    func.add_input(integer_param("n"));
    func.add_input(integer_param("k"));
    func.add_output(real_vector_param("y", "n"));
    func.pure = true;
    func.body = vec![assign(
        element_target("y", vec![computed_index("k")]),
        value,
    )];
    func
}

fn write_at(func: &Function, n: i64, k: i64) -> Result<Value, EvalError> {
    eval_function(
        func,
        vec![Value::Integer(n), Value::Integer(k)],
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
}

/// `y[k] := 7` with a computed index writes the one element, converted to the
/// declared Real, exactly as the literal `y[3] := 7` does.
#[test]
fn a_computed_index_writes_one_element() {
    let func = computed_index_writer(integer_literal(7));
    assert_eq!(
        write_at(&func, 3, 2).expect("y[2] := 7 folds"),
        Value::Array(vec![Value::Real(0.0), Value::Real(7.0), Value::Real(0.0)])
    );
}

/// A computed index past the extent is refused like a literal one.
#[test]
fn a_computed_index_past_the_extent_is_refused() {
    let func = computed_index_writer(real_literal(1.0));
    let error = write_at(&func, 3, 4).expect_err("index 4 of a 3-vector");
    assert!(
        matches!(
            error,
            EvalError::IndexOutOfBounds {
                index: 4,
                size: 3,
                ..
            }
        ),
        "{error:?}"
    );
}

fn for_loop(index: &str, end: Expression, body: Vec<Statement>) -> Statement {
    Statement::For {
        indices: vec![ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: index.into(),
            range: Expression::Range {
                start: Box::new(integer_literal(1)),
                step: None,
                end: Box::new(end),
                span: test_span(),
            },
        }],
        equations: body,
        span: test_span(),
    }
}

/// The loops a filled array is built with: `for j in 1:n loop y[j] := j;`
/// then `for j in 1:n-1 loop y[j+1] := y[j+1] + y[j];` gives the running sums
/// `{1, 3, 6, 10}` for n = 4. Each write names one element by an index computed
/// from the loop variable.
#[test]
fn loop_writes_through_computed_indices_build_the_array() {
    let next = || binary(rumoca_core::OpBinary::Add, var_ref("j"), integer_literal(1));
    let next_element = || Expression::VarRef {
        name: rumoca_core::Reference::new("y"),
        subscripts: vec![Subscript::Expr {
            expr: Box::new(next()),
            span: Span::DUMMY,
        }],
        span: Span::DUMMY,
    };
    let mut func = Function::new("test.runningSums", Span::DUMMY);
    func.add_input(integer_param("n"));
    func.add_output(real_vector_param("y", "n"));
    func.pure = true;
    func.body = vec![
        for_loop(
            "j",
            var_ref("n"),
            vec![assign(
                element_target("y", vec![computed_index("j")]),
                var_ref("j"),
            )],
        ),
        for_loop(
            "j",
            binary(rumoca_core::OpBinary::Sub, var_ref("n"), integer_literal(1)),
            vec![assign(
                element_target(
                    "y",
                    vec![Subscript::Expr {
                        expr: Box::new(next()),
                        span: test_span(),
                    }],
                ),
                binary(
                    rumoca_core::OpBinary::Add,
                    next_element(),
                    indexed("y", "j"),
                ),
            )],
        ),
    ];

    let result = eval_function(
        &func,
        vec![Value::Integer(4)],
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
    .expect("runningSums(4) folds");
    assert_eq!(
        result,
        Value::Array(vec![
            Value::Real(1.0),
            Value::Real(3.0),
            Value::Real(6.0),
            Value::Real(10.0),
        ])
    );
}

/// `x[j]` in the form Flat gives a read, an index into the plain reference
/// `x`: summing `{1, 2, 3, 4}` element by element in a loop gives 10, from an
/// input and from a local copy alike.
#[test]
fn indexed_reads_in_a_loop_read_each_element() {
    let read = |array: &str| Expression::Index {
        base: Box::new(var_ref(array)),
        subscripts: vec![computed_index("j")],
        span: Span::DUMMY,
    };
    let sum_over = |array: &str| {
        let mut func = Function::new("test.sumOver", Span::DUMMY);
        func.add_input(integer_param("n"));
        func.add_input(real_vector_param("x", "n"));
        func.add_local(real_vector_param("y", "n").with_default(var_ref("x")));
        func.add_output(real_param("s"));
        func.pure = true;
        func.body = vec![
            assign(component_reference("s"), real_literal(0.0)),
            for_loop(
                "j",
                var_ref("n"),
                vec![assign(
                    component_reference("s"),
                    binary(rumoca_core::OpBinary::Add, var_ref("s"), read(array)),
                )],
            ),
        ];
        func
    };
    let values = Value::Array((1..=4).map(|v| Value::Real(f64::from(v))).collect());
    for array in ["x", "y"] {
        let result = eval_function(
            &sum_over(array),
            vec![Value::Integer(4), values.clone()],
            &EvalContext::new(),
            &EvalLimits::default(),
            0,
            Span::DUMMY,
        )
        .unwrap_or_else(|error| panic!("summing {array} folds: {error}"));
        assert_eq!(result, Value::Real(10.0), "summing {array}");
    }
}

/// A read `x[j]` in that form past the extent is refused as out of bounds, as
/// a read of the copied array was.
#[test]
fn an_indexed_read_past_the_extent_is_refused() {
    let mut func = Function::new("test.readAt", Span::DUMMY);
    func.add_input(integer_param("n"));
    func.add_input(integer_param("k"));
    func.add_input(real_vector_param("x", "n"));
    func.add_output(real_param("s"));
    func.pure = true;
    func.body = vec![assign(
        component_reference("s"),
        Expression::Index {
            base: Box::new(var_ref("x")),
            subscripts: vec![computed_index("k")],
            span: Span::DUMMY,
        },
    )];
    let values = Value::Array(vec![Value::Real(1.0); 3]);
    let error = eval_function(
        &func,
        vec![Value::Integer(3), Value::Integer(4), values],
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
    .expect_err("reading x[4] of a Real x[3] is refused");
    assert!(
        matches!(
            error,
            EvalError::IndexOutOfBounds {
                index: 4,
                size: 3,
                ..
            }
        ),
        "{error:?}"
    );
}

/// The same rule for a range target: `y[1:2] := {1.0, 2.0}` writes the first
/// two elements of the declared `Real y[n]` and leaves the extent alone.
#[test]
fn slice_assignment_keeps_the_declared_extent() {
    let mut func = Function::new("test.fillSlice", Span::DUMMY);
    func.add_input(integer_param("n"));
    func.add_output(real_vector_param("y", "n"));
    func.pure = true;
    func.body = vec![assign(
        element_target(
            "y",
            vec![Subscript::Expr {
                expr: Box::new(Expression::Range {
                    start: Box::new(integer_literal(1)),
                    step: None,
                    end: Box::new(integer_literal(2)),
                    span: Span::DUMMY,
                }),
                span: test_span(),
            }],
        ),
        Expression::Array {
            elements: vec![real_literal(1.0), real_literal(2.0)],
            kind: rumoca_core::ArrayConstructor::Array,
            span: Span::DUMMY,
        },
    )];

    let result = eval_function(
        &func,
        vec![Value::Integer(3)],
        &EvalContext::new(),
        &EvalLimits::default(),
        0,
        Span::DUMMY,
    )
    .expect("fillSlice(3) folds");

    assert_eq!(
        result,
        Value::Array(vec![Value::Real(1.0), Value::Real(2.0), Value::Real(0.0)])
    );
}
