//! Outputs and locals declared without a binding have no value until they
//! are assigned (MLS 3.7 §12.4.4): a copy hands that on, and only a use is
//! refused; a `for` index of the same name is the index, not that local.

use super::*;

/// `for i in 1:3 loop <body> end for;`
fn one_to_three(body: Vec<Statement>) -> Statement {
    Statement::For {
        indices: vec![ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: "i".into(),
            range: Expression::Range {
                start: Box::new(integer_literal(1)),
                step: None,
                end: Box::new(integer_literal(3)),
                span: test_span(),
            },
        }],
        equations: body,
        span: test_span(),
    }
}

/// `s := s + <term>;`
fn add_to_s(term: Expression) -> Statement {
    assign(
        component_reference("s"),
        binary(rumoca_core::OpBinary::Add, var_ref("s"), term),
    )
}

/// `function test.sum output Real s; protected Integer i; algorithm s := 0;
/// for i in 1:3 loop s := s + i; end for; end test.sum;`, and with
/// `read_after` a final `s := s + i` after the loop.
fn sum_over_a_local_named_index(read_after: bool) -> Function {
    let mut func = Function::new("test.sum", test_span());
    func.add_output(real_param("s"));
    func.add_local(integer_param("i"));
    func.pure = true;
    func.body = vec![
        assign(component_reference("s"), real_literal(0.0)),
        one_to_three(vec![add_to_s(var_ref("i"))]),
    ];
    if read_after {
        func.body.push(add_to_s(var_ref("i")));
    }
    func
}

/// A `for` index that shares its name with an unbound local is the index
/// inside the loop: the loop reads its values, and the function folds.
#[test]
fn a_for_index_named_like_an_unbound_local_is_read_inside_the_loop() {
    let value = fold(&sum_over_a_local_named_index(false)).expect("the loop reads its own index");
    assert_eq!(value, Value::Real(6.0));
}

/// Once the loop is left the name is the local again, which nothing
/// assigned: a read of it after the loop is absent, not the last index.
#[test]
fn the_local_a_for_index_shadowed_is_still_unassigned_after_the_loop() {
    let error =
        fold(&sum_over_a_local_named_index(true)).expect_err("the local `i` was never assigned");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "i"),
        "{error:?}"
    );
}

/// `function <name> input Real x; input Real y; output Real z; algorithm
/// z := <body>; end <name>;`
fn two_input_callee(name: &str, body: Expression) -> Function {
    let mut func = Function::new(name, test_span());
    func.add_input(real_param("x"));
    func.add_input(real_param("y"));
    func.add_output(real_param("z"));
    func.pure = true;
    func.body = vec![assign(component_reference("z"), body)];
    func
}

/// `function test.caller input Boolean given; output Real r; protected Real
/// b; algorithm if given then b := 3; end if; r := <call>; end test.caller;`
fn caller_of(call: Expression) -> Function {
    let mut func = Function::new("test.caller", test_span());
    func.add_input(boolean_param("given"));
    func.add_output(real_param("r"));
    func.add_local(real_param("b"));
    func.pure = true;
    func.body = vec![
        Statement::If {
            cond_blocks: vec![StatementBlock {
                cond: var_ref("given"),
                stmts: vec![assign(component_reference("b"), real_literal(3.0))],
            }],
            else_block: None,
            span: test_span(),
        },
        assign(component_reference("r"), call),
    ];
    func
}

/// `test.caller(given)` with the callees of `callees` in scope.
fn fold_caller(call: Expression, callees: Vec<Function>, given: bool) -> Result<Value, EvalError> {
    let mut ctx = EvalContext::new();
    for callee in callees {
        ctx.add_function(callee);
    }
    eval_function(
        &caller_of(call),
        vec![Value::Bool(given)],
        &ctx,
        &EvalLimits::default(),
        0,
        test_span(),
    )
}

fn ignores_y() -> Function {
    two_input_callee("test.ignoresY", var_ref("x"))
}

/// Handing an unwritten local to a function is a copy: a callee that never
/// reads that input folds, as the run carries the input's state and checks
/// only a read.
#[test]
fn a_callee_that_ignores_an_absent_argument_folds() {
    let call = call("test.ignoresY", vec![real_literal(2.0), var_ref("b")]);
    assert_eq!(
        fold_caller(call, vec![ignores_y()], false).expect("`y` is never read"),
        Value::Real(2.0)
    );
}

/// A callee that computes with the absent input is refused, by the name of
/// the caller's local nothing assigned, which the argument handed on. (`z :=
/// y` alone would be a copy, leaving the output without a value.)
#[test]
fn a_callee_that_reads_an_absent_argument_is_absent_by_the_unwritten_name() {
    let reads_y = two_input_callee(
        "test.readsY",
        binary(rumoca_core::OpBinary::Add, var_ref("x"), var_ref("y")),
    );
    let call = call("test.readsY", vec![real_literal(2.0), var_ref("b")]);
    let error = fold_caller(call.clone(), vec![reads_y.clone()], false)
        .expect_err("`y` is read and has no value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
    assert_eq!(
        fold_caller(call, vec![reads_y], true).expect("written"),
        Value::Real(5.0)
    );
}

/// A callee may hand the absent input on to a third function; if that one
/// ignores it, the whole call folds.
#[test]
fn an_absent_argument_handed_on_to_a_function_that_ignores_it_folds() {
    let relay = two_input_callee(
        "test.relay",
        call("test.ignoresY", vec![var_ref("x"), var_ref("y")]),
    );
    let call = call("test.relay", vec![real_literal(2.0), var_ref("b")]);
    assert_eq!(
        fold_caller(call, vec![relay, ignores_y()], false).expect("nobody reads `y`"),
        Value::Real(2.0)
    );
}

/// A builtin takes values only: an absent argument to it is a use.
#[test]
fn a_builtin_on_an_absent_argument_is_absent() {
    let call = call("sin", vec![var_ref("b")]);
    let error = fold_caller(call, Vec::new(), false).expect_err("`sin` reads `b`");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
}

/// Something computed from an absent value is a use, even as an argument.
#[test]
fn a_computed_argument_from_an_absent_value_is_absent() {
    let negated = Expression::Unary {
        op: rumoca_core::OpUnary::Minus,
        rhs: Box::new(var_ref("b")),
        span: test_span(),
    };
    let call = call("test.ignoresY", vec![real_literal(2.0), negated]);
    let error = fold_caller(call, vec![ignores_y()], false).expect_err("`-b` reads `b`");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
}

/// `function test.pair input Boolean given; output Real a; output Real b;
/// algorithm a := 1; if given then b := 2; end if; end test.pair;`
fn pair() -> Function {
    let mut func = Function::new("test.pair", test_span());
    func.add_input(boolean_param("given"));
    func.add_output(real_param("a"));
    func.add_output(real_param("b"));
    func.pure = true;
    func.body = vec![
        assign(component_reference("a"), real_literal(1.0)),
        Statement::If {
            cond_blocks: vec![StatementBlock {
                cond: var_ref("given"),
                stmts: vec![assign(component_reference("b"), real_literal(2.0))],
            }],
            else_block: None,
            span: test_span(),
        },
    ];
    func
}

/// `function test.takes input Boolean given; output Real r; protected Real
/// p; Real q; algorithm (<targets>) := test.pair(given); r := <result>; end
/// test.takes;` folded with `given`.
fn fold_outputs_taken(
    targets: Vec<Option<&str>>,
    result: Expression,
    given: bool,
) -> Result<Value, EvalError> {
    let mut func = Function::new("test.takes", test_span());
    func.add_input(boolean_param("given"));
    func.add_output(real_param("r"));
    func.add_local(real_param("p"));
    func.add_local(real_param("q"));
    func.pure = true;
    func.body = vec![
        Statement::FunctionCall {
            comp: rumoca_core::Reference::new("test.pair"),
            args: vec![var_ref("given")],
            outputs: targets
                .into_iter()
                .map(|target| target.map(component_reference))
                .collect(),
            span: test_span(),
        },
        assign(component_reference("r"), result),
    ];
    let mut ctx = EvalContext::new();
    ctx.add_function(pair());
    eval_function(
        &func,
        vec![Value::Bool(given)],
        &ctx,
        &EvalLimits::default(),
        0,
        test_span(),
    )
}

/// The outputs of a call with several are copied one by one: an output
/// nothing assigned leaves its target without a value, and the others
/// arrive, whether that target is named or left out.
#[test]
fn an_unwritten_output_of_several_leaves_only_its_target_without_a_value() {
    assert_eq!(
        fold_outputs_taken(vec![Some("p"), Some("q")], var_ref("p"), false)
            .expect("`q` is never read"),
        Value::Real(1.0)
    );
    assert_eq!(
        fold_outputs_taken(vec![Some("p"), None], var_ref("p"), false)
            .expect("the second output is not taken"),
        Value::Real(1.0)
    );
}

/// A read of the target an unwritten output left without a value is
/// refused by the output's name.
#[test]
fn a_read_of_an_unwritten_output_of_several_is_absent() {
    let sum = binary(rumoca_core::OpBinary::Add, var_ref("p"), var_ref("q"));
    let error = fold_outputs_taken(vec![Some("p"), Some("q")], sum.clone(), false)
        .expect_err("`q` is read and has no value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "b"),
        "{error:?}"
    );
    assert_eq!(
        fold_outputs_taken(vec![Some("p"), Some("q")], sum, true).expect("written"),
        Value::Real(3.0)
    );
}

/// `function test.declared output Real r; protected Real a; Real b = a;
/// algorithm r := <result>; end test.declared;`
fn declared_copy(result: Expression) -> Function {
    let mut func = Function::new("test.declared", test_span());
    func.add_output(real_param("r"));
    func.add_local(real_param("a"));
    let mut b = real_param("b");
    b.default = Some(var_ref("a"));
    func.add_local(b);
    func.pure = true;
    func.body = vec![assign(component_reference("r"), result)];
    func
}

/// A declaration equation that is exactly a copy hands the missing value on,
/// as `b := a` does: unused, the function folds; used, it is refused by the
/// name of the local nothing assigned.
#[test]
fn a_declaration_equation_copying_an_unwritten_local_hands_it_on() {
    assert_eq!(
        fold(&declared_copy(real_literal(1.0))).expect("`b` is never used"),
        Value::Real(1.0)
    );
    let used = binary(rumoca_core::OpBinary::Add, var_ref("b"), real_literal(1.0));
    let error = fold(&declared_copy(used)).expect_err("`b + 1` uses the copy of `a`");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "a"),
        "{error:?}"
    );
}

/// A slot nothing assigned gives no value through either reading: a copy
/// hands on the name of the variable, and computing with it is refused by
/// that name. No value stands in for it.
#[test]
fn an_unset_slot_gives_its_name_and_no_value() {
    assert_eq!(Slot::Unset.held("a"), Held::Absent("a".to_string()));
    let error = Slot::Unset
        .value("a", test_span())
        .expect_err("an unset slot has no value");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "a"),
        "{error:?}"
    );
}

/// `function test.reads output Real y; protected Real a; algorithm y := 0;
/// <then> end test.reads;`
fn reads_an_unset_local(then: Statement) -> Function {
    let mut func = Function::new("test.reads", test_span());
    func.add_output(real_param("y"));
    func.add_local(real_param("a"));
    func.pure = true;
    func.body = vec![assign(component_reference("y"), real_literal(0.0)), then];
    func
}

/// Every way into a local nothing assigned meets the same gate: a read in a
/// loop, an element read and a slice write into it are each refused by the
/// local's name, never computed with a value. Only scalars start unset, so
/// the element and slice forms are ill-typed on `a`; they still get no value
/// out of the slot. An element write has nothing to read and is refused as
/// a write into a non-array.
#[test]
fn every_way_into_an_unset_local_is_refused_by_its_name() {
    let element = Expression::VarRef {
        name: rumoca_core::Reference::new("a"),
        subscripts: vec![Subscript::Index {
            value: 1,
            span: test_span(),
        }],
        span: Span::DUMMY,
    };
    let ways = [
        (
            "a read in a loop",
            one_to_three(vec![assign(
                component_reference("y"),
                binary(rumoca_core::OpBinary::Add, var_ref("y"), var_ref("a")),
            )]),
        ),
        ("an element read", assign(component_reference("y"), element)),
        (
            "a slice write",
            assign(
                element_target("a", vec![range_subscript(1, None, 1)]),
                Expression::Array {
                    elements: vec![real_literal(1.0)],
                    kind: rumoca_core::ArrayConstructor::Array,
                    span: Span::DUMMY,
                },
            ),
        ),
    ];
    for (way, statement) in ways {
        let error = fold(&reads_an_unset_local(statement)).expect_err(way);
        assert!(
            matches!(&error, EvalError::Absent { name, .. } if name == "a"),
            "{way}: {error:?}"
        );
    }
    let element_write = assign(
        element_target(
            "a",
            vec![Subscript::Index {
                value: 1,
                span: test_span(),
            }],
        ),
        real_literal(1.0),
    );
    let error = fold(&reads_an_unset_local(element_write)).expect_err("an element write");
    assert!(
        matches!(&error, EvalError::TypeMismatch { expected, actual, .. }
            if expected == "Array" && actual == "absent value"),
        "{error:?}"
    );
}

/// `function test.ordered output Integer first; output Integer second =
/// third + 1; output Integer third = 5; end test.ordered;`: the entry
/// bindings run `third` before `second` (MLS 3.7 §12.4.4), and `first`,
/// declared without a binding and never assigned, has no value.
fn ordered() -> Function {
    let mut func = Function::new("test.ordered", test_span());
    func.add_output(integer_param("first"));
    func.add_output(integer_param("second").with_default(binary(
        rumoca_core::OpBinary::Add,
        var_ref("third"),
        integer_literal(1),
    )));
    func.add_output(integer_param("third").with_default(integer_literal(5)));
    func.pure = true;
    func
}

/// `function test.reads output Integer y; protected Integer f; Integer s;
/// Integer t; algorithm (<first>, s, t) := test.ordered(); y := <result>;
/// end test.reads;`, with `f` as the first target when `take_first`.
fn fold_ordered(take_first: bool, result: Expression) -> Result<Value, EvalError> {
    let mut func = Function::new("test.reads", test_span());
    func.add_output(integer_param("y"));
    for local in ["f", "s", "t"] {
        func.add_local(integer_param(local));
    }
    func.pure = true;
    func.body = vec![
        Statement::FunctionCall {
            comp: rumoca_core::Reference::new("test.ordered"),
            args: vec![],
            outputs: vec![
                take_first.then(|| component_reference("f")),
                Some(component_reference("s")),
                Some(component_reference("t")),
            ],
            span: test_span(),
        },
        assign(component_reference("y"), result),
    ];
    let mut ctx = EvalContext::new();
    ctx.add_function(ordered());
    eval_function(&func, vec![], &ctx, &EvalLimits::default(), 0, test_span())
}

/// `10 s + t`, which tells `second` and `third` apart by position.
fn ten_s_plus_t() -> Expression {
    binary(
        rumoca_core::OpBinary::Add,
        binary(
            rumoca_core::OpBinary::Mul,
            integer_literal(10),
            var_ref("s"),
        ),
        var_ref("t"),
    )
}

/// Results follow the output declarations, not the order the entry bindings
/// ran in, also when an output before them has no value: `second` = 6 and
/// `third` = 5 arrive in their own positions (65, not 56), and the unwritten
/// `first` is no error while nothing reads it.
#[test]
fn an_unwritten_output_keeps_its_position_among_reordered_bindings() {
    for take_first in [false, true] {
        assert_eq!(
            fold_ordered(take_first, ten_s_plus_t())
                .unwrap_or_else(|error| panic!("take_first = {take_first}: {error:?}")),
            Value::Integer(65),
            "take_first = {take_first}"
        );
    }
}

/// Reading the target that the unwritten `first` left is refused by the
/// output's name, from its declared position.
#[test]
fn a_read_of_an_unwritten_output_before_reordered_bindings_is_absent() {
    let error = fold_ordered(true, var_ref("f")).expect_err("`first` is never assigned");
    assert!(
        matches!(&error, EvalError::Absent { name, .. } if name == "first"),
        "{error:?}"
    );
}
