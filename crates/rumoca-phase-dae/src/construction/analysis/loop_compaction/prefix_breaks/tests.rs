use super::super::preservation_corpus::{assign, binary, branch, element, integer, span, var};
use super::super::preservation_interpreter::interpret;
use super::super::preservation_values::{Environment, Value};
use super::*;

fn loop_source(lower: i64, step: i64, upper: i64, body: Vec<Statement>) -> Vec<Statement> {
    vec![Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: "i".into(),
            range: Expression::Range {
                start: Box::new(integer(lower)),
                step: Some(Box::new(integer(step))),
                end: Box::new(integer(upper)),
                span: span(),
            },
        }],
        equations: body,
        span: span(),
    }]
}

fn leading_break(condition: Expression) -> Statement {
    branch(
        vec![(condition, vec![Statement::Break { span: span() }])],
        None,
    )
}

fn entry() -> Environment {
    Environment::from([
        (VarName::new("i"), Value::Integer(42)),
        (VarName::new("u"), Value::Real(1.0)),
        (VarName::new("y"), Value::Real(0.0)),
        (VarName::new("t"), Value::Array(vec![Value::Real(0.0); 3])),
    ])
}

fn compare_execution(
    range: (i64, i64, i64),
    operator: &OpBinary,
    threshold: i64,
    reverse: bool,
) -> bool {
    let (lower, step, upper) = range;
    let (lhs, rhs) = if reverse {
        (integer(threshold), var("i"))
    } else {
        (var("i"), integer(threshold))
    };
    let source = loop_source(
        lower,
        step,
        upper,
        vec![
            leading_break(binary(operator.clone(), lhs, rhs)),
            assign(
                "y",
                binary(
                    OpBinary::Add,
                    var("y"),
                    binary(OpBinary::Add, var("u"), var("i")),
                ),
            ),
        ],
    );
    let after = truncate_prefix_breaks(&source, &RuntimeBounds::of_names(&[]));
    let expected = interpret(&source, &entry()).expect("bounded source executes its break");
    let actual = interpret(&after, &entry()).expect("bounded compact prefix executes");
    assert_eq!(
        actual, expected,
        "{lower}:{step}:{upper}, {operator:?}, {threshold}, reverse={reverse}"
    );
    source != after
}

#[test]
fn finite_prefix_breaks_preserve_observable_execution_in_both_directions() {
    let operators = [
        OpBinary::Eq,
        OpBinary::Neq,
        OpBinary::Lt,
        OpBinary::Le,
        OpBinary::Gt,
        OpBinary::Ge,
    ];
    let mut rewritten = 0;
    for (lower, step, upper) in [
        (-8, 1, 8),
        (-8, 3, 8),
        (8, -1, -8),
        (8, -3, -8),
        (2, 1, 1),
        (1, -1, 2),
    ] {
        for operator in &operators {
            for (threshold, reverse) in
                (-10..=10).flat_map(|threshold| [false, true].map(|reverse| (threshold, reverse)))
            {
                rewritten += usize::from(compare_execution(
                    (lower, step, upper),
                    operator,
                    threshold,
                    reverse,
                ));
            }
        }
    }
    assert_eq!(
        rewritten, 1512,
        "every tested prefix received its exact rewrite"
    );
}

#[test]
fn breaking_first_does_not_evaluate_an_invalid_suffix() {
    let source = loop_source(
        1,
        1,
        5,
        vec![
            leading_break(binary(OpBinary::Eq, var("i"), integer(1))),
            assign("y", element("t", integer(999))),
        ],
    );
    let after = truncate_prefix_breaks(&source, &RuntimeBounds::of_names(&[]));
    assert!(after.is_empty());
    assert_eq!(
        interpret(&source, &entry()).unwrap(),
        interpret(&after, &entry()).unwrap()
    );
}

#[test]
fn runtime_or_nonleading_breaks_keep_their_source_owner() {
    let update = assign("y", binary(OpBinary::Add, var("y"), integer(1)));
    for body in [
        vec![
            leading_break(binary(OpBinary::Gt, var("u"), integer(0))),
            update.clone(),
        ],
        vec![
            update,
            leading_break(binary(OpBinary::Eq, var("i"), integer(4))),
        ],
    ] {
        let source = loop_source(1, 1, 5, body);
        assert_eq!(
            truncate_prefix_breaks(&source, &RuntimeBounds::of_names(&[])),
            source
        );
    }
}

#[test]
fn nested_shadowed_binders_break_only_their_own_loop() {
    let inner = loop_source(
        1,
        1,
        5,
        vec![
            leading_break(binary(OpBinary::Eq, var("i"), integer(3))),
            assign("y", binary(OpBinary::Add, var("y"), var("i"))),
        ],
    );
    let source = loop_source(1, 1, 4, inner);
    let after = truncate_prefix_breaks(&source, &RuntimeBounds::of_names(&[]));
    let actual = interpret(&after, &entry()).unwrap();
    assert_eq!(actual, interpret(&source, &entry()).unwrap());
    assert_eq!(actual[&VarName::new("y")], Value::Real(12.0));
    assert_eq!(actual[&VarName::new("i")], Value::Integer(42));
}

#[test]
fn oversized_progression_metadata_is_refused_without_traversal() {
    let source = loop_source(
        0,
        1,
        i64::MAX,
        vec![
            leading_break(binary(OpBinary::Eq, var("i"), integer(4))),
            assign("y", integer(1)),
        ],
    );
    assert_eq!(
        truncate_prefix_breaks(&source, &RuntimeBounds::of_names(&[])),
        source
    );
}

fn ascending_loop(step: Option<Expression>, body: Vec<Statement>) -> Statement {
    Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: "i".into(),
            range: Expression::Range {
                start: Box::new(integer(1)),
                step: step.map(Box::new),
                end: Box::new(integer(4)),
                span: span(),
            },
        }],
        equations: body,
        span: span(),
    }
}

fn accumulate() -> Statement {
    assign(
        "y",
        binary(
            OpBinary::Add,
            var("y"),
            binary(OpBinary::Add, var("u"), var("i")),
        ),
    )
}

fn breaks_after(bound: &str) -> Vec<Statement> {
    vec![ascending_loop(
        None,
        vec![
            leading_break(binary(OpBinary::Gt, var("i"), var(bound))),
            accumulate(),
        ],
    )]
}

/// The bounds the production path admits for the harness function holding
/// `body`.
fn harness_bounds(body: &[Statement]) -> RuntimeBounds {
    RuntimeBounds::of(
        &super::super::preservation_corpus::harness_function(body.to_vec()),
        &super::super::preservation_corpus::harness_flat(),
        body,
    )
}

fn with_entry(name: &str, value: Value) -> Environment {
    let mut environment = entry();
    environment.insert(VarName::new(name), value);
    environment
}

fn selection_of(statements: &[Statement]) -> Option<&Expression> {
    let [Statement::For { equations, .. }] = statements else {
        return None;
    };
    let [
        Statement::If {
            cond_blocks,
            else_block: None,
            ..
        },
    ] = equations.as_slice()
    else {
        return None;
    };
    let [block] = cond_blocks.as_slice() else {
        return None;
    };
    Some(&block.cond)
}

#[test]
fn a_leading_break_on_an_integer_input_selects_the_rest_of_the_body() {
    for written in [
        binary(OpBinary::Gt, var("i"), var("n")),
        binary(OpBinary::Lt, var("n"), var("i")),
    ] {
        let source = vec![ascending_loop(
            None,
            vec![leading_break(written.clone()), accumulate()],
        )];
        let after = truncate_prefix_breaks(&source, &harness_bounds(&source));
        assert_eq!(
            selection_of(&after),
            Some(&binary(OpBinary::Le, var("i"), var("n"))),
            "{written:?}"
        );
        // Before the range, inside it, at its end and past it.
        for bound in [-2, 0, 1, 2, 4, 7] {
            let environment = with_entry("n", Value::Integer(bound));
            assert_eq!(
                interpret(&after, &environment).expect("selected body executes"),
                interpret(&source, &environment).expect("breaking source executes"),
                "{written:?} with n = {bound}"
            );
        }
    }
}

#[test]
fn a_literal_positive_step_is_selected_and_a_run_time_step_is_kept() {
    let body = |step| {
        vec![ascending_loop(
            Some(step),
            vec![
                leading_break(binary(OpBinary::Gt, var("i"), var("n"))),
                accumulate(),
            ],
        )]
    };
    let literal = body(integer(2));
    let after = truncate_prefix_breaks(&literal, &harness_bounds(&literal));
    assert!(selection_of(&after).is_some());
    for bound in [0, 1, 3, 9] {
        let environment = with_entry("n", Value::Integer(bound));
        assert_eq!(
            interpret(&after, &environment).expect("selected body executes"),
            interpret(&literal, &environment).expect("breaking source executes"),
        );
    }
    let run_time = body(var("k"));
    assert_eq!(
        truncate_prefix_breaks(&run_time, &harness_bounds(&run_time)),
        run_time
    );
    let descending = body(integer(-1));
    assert_eq!(
        truncate_prefix_breaks(&descending, &harness_bounds(&descending)),
        descending
    );
}

/// A Real bound is refused: `i > u` is false for a NaN `u`, so the source runs
/// every pass, while a selection `i <= u` would run none.
#[test]
fn a_real_bound_is_refused_because_a_nan_bound_never_breaks() {
    // The body only counts passes, so the NaN is read by the test alone.
    let source = vec![ascending_loop(
        None,
        vec![
            leading_break(binary(OpBinary::Gt, var("i"), var("u"))),
            assign("y", binary(OpBinary::Add, var("y"), var("i"))),
        ],
    )];
    assert_eq!(
        truncate_prefix_breaks(&source, &harness_bounds(&source)),
        source
    );
    let selected = truncate_prefix_breaks(&source, &RuntimeBounds::of_names(&["u"]));
    let nan = with_entry("u", Value::Real(f64::NAN));
    let all_passes = interpret(&source, &nan).expect("the source runs every pass");
    assert_ne!(
        interpret(&selected, &nan).expect("a selection by i <= u runs"),
        all_passes,
        "a NaN bound tells the two forms apart"
    );
}

#[test]
fn a_bound_the_body_can_assign_or_a_loop_can_bind_is_kept() {
    // An Integer local can be assigned anywhere in the body.
    let local = breaks_after("k");
    assert_eq!(
        truncate_prefix_breaks(&local, &harness_bounds(&local)),
        local
    );
    // An input whose name a loop binds is that loop's binder inside it.
    let shadowed = vec![Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: "n".into(),
            range: Expression::Range {
                start: Box::new(integer(1)),
                step: None,
                end: Box::new(integer(2)),
                span: span(),
            },
        }],
        equations: breaks_after("n"),
        span: span(),
    }];
    assert_eq!(
        truncate_prefix_breaks(&shadowed, &harness_bounds(&shadowed)),
        shadowed
    );
}

#[test]
fn a_break_that_is_not_first_or_shares_its_loop_with_another_exit_is_kept() {
    let late = vec![ascending_loop(
        None,
        vec![
            accumulate(),
            leading_break(binary(OpBinary::Gt, var("i"), var("n"))),
        ],
    )];
    assert_eq!(truncate_prefix_breaks(&late, &harness_bounds(&late)), late);
    let second_exit = vec![ascending_loop(
        None,
        vec![
            leading_break(binary(OpBinary::Gt, var("i"), var("n"))),
            accumulate(),
            leading_break(binary(OpBinary::Gt, var("y"), var("u"))),
        ],
    )];
    assert_eq!(
        truncate_prefix_breaks(&second_exit, &harness_bounds(&second_exit)),
        second_exit
    );
}

#[test]
fn only_the_inner_loop_of_a_nest_is_selected() {
    let source = vec![Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: "j".into(),
            range: Expression::Range {
                start: Box::new(integer(1)),
                step: None,
                end: Box::new(integer(2)),
                span: span(),
            },
        }],
        equations: breaks_after("n"),
        span: span(),
    }];
    let after = truncate_prefix_breaks(&source, &harness_bounds(&source));
    let [Statement::For { equations, .. }] = after.as_slice() else {
        panic!("the outer loop stays a loop");
    };
    assert!(selection_of(equations).is_some());
    for bound in [0, 2, 5] {
        let environment = with_entry("n", Value::Integer(bound));
        assert_eq!(
            interpret(&after, &environment).expect("selected nest executes"),
            interpret(&source, &environment).expect("breaking nest executes"),
        );
    }
}

/// A `break` in a nested loop leaves only that loop, so the outer loop is
/// still selected; the nested loop keeps its own break.
#[test]
fn a_nested_loops_own_break_does_not_keep_the_outer_loop() {
    let inner = vec![Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: "j".into(),
            range: Expression::Range {
                start: Box::new(integer(1)),
                step: None,
                end: Box::new(integer(3)),
                span: span(),
            },
        }],
        equations: vec![
            leading_break(binary(OpBinary::Gt, var("j"), var("i"))),
            assign("y", binary(OpBinary::Add, var("y"), var("j"))),
        ],
        span: span(),
    }];
    let source = vec![ascending_loop(
        None,
        std::iter::once(leading_break(binary(OpBinary::Gt, var("i"), var("n"))))
            .chain(inner)
            .collect(),
    )];
    let after = truncate_prefix_breaks(&source, &harness_bounds(&source));
    assert!(selection_of(&after).is_some(), "{after:#?}");
    for bound in [0, 2, 3, 6] {
        let environment = with_entry("n", Value::Integer(bound));
        assert_eq!(
            interpret(&after, &environment).expect("selected nest executes"),
            interpret(&source, &environment).expect("breaking nest executes"),
            "n = {bound}"
        );
    }
}

/// A `break` under a conditional at this loop's level leaves this loop, so
/// the loop is kept.
#[test]
fn a_conditional_break_at_this_loops_level_is_kept() {
    let source = vec![ascending_loop(
        None,
        vec![
            leading_break(binary(OpBinary::Gt, var("i"), var("n"))),
            accumulate(),
            branch(
                vec![(
                    binary(OpBinary::Gt, var("y"), var("u")),
                    vec![assign("y", var("u")), Statement::Break { span: span() }],
                )],
                None,
            ),
        ],
    )];
    assert_eq!(
        truncate_prefix_breaks(&source, &harness_bounds(&source)),
        source
    );
}

/// A `return` leaves the function, so every enclosing loop with it, even
/// from inside a nested loop: the loop is kept.
#[test]
fn a_return_at_any_depth_keeps_the_loop() {
    let inner = Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: "j".into(),
            range: Expression::Range {
                start: Box::new(integer(1)),
                step: None,
                end: Box::new(integer(3)),
                span: span(),
            },
        }],
        equations: vec![branch(
            vec![(
                binary(OpBinary::Gt, var("y"), var("u")),
                vec![Statement::Return { span: span() }],
            )],
            None,
        )],
        span: span(),
    };
    let source = vec![ascending_loop(
        None,
        vec![
            leading_break(binary(OpBinary::Gt, var("i"), var("n"))),
            accumulate(),
            inner,
        ],
    )];
    assert_eq!(
        truncate_prefix_breaks(&source, &harness_bounds(&source)),
        source
    );
}
