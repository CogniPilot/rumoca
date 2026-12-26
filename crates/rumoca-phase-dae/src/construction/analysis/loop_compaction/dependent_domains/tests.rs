use super::super::preservation_corpus::{
    ENTRY_VALUES, assign, assign_element, binary, element, for_loop, integer, real, span, var,
};
use super::super::preservation_interpreter::interpret;
use super::super::preservation_values::Value;
use super::*;

fn dynamic_loop(
    start: Expression,
    step: Option<i64>,
    end: Expression,
    body: Vec<rumoca_core::Statement>,
) -> rumoca_core::Statement {
    rumoca_core::Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: "j".to_string(),
            range: Expression::Range {
                start: Box::new(start),
                step: step.map(|value| Box::new(integer(value))),
                end: Box::new(end),
                span: span(),
            },
        }],
        equations: body,
        span: span(),
    }
}

fn ordered_update() -> rumoca_core::Statement {
    assign(
        "y",
        binary(
            OpBinary::Add,
            binary(OpBinary::Mul, var("y"), real(10.0)),
            var("j"),
        ),
    )
}

#[test]
fn bounds_a_moving_window_without_changing_selected_points_or_order() {
    assert_moving_window(1, 455);
    assert_moving_window(-1, 784);
}

/// A binder that selects the element a body writes keeps its own range and
/// membership guard, which the definedness proof covers the output from.
#[test]
fn a_binder_that_selects_a_written_element_keeps_its_range() {
    let issued = rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(84));
    let clipped = Expression::BuiltinCall {
        function: BuiltinFunction::Min,
        args: vec![binary(OpBinary::Add, var("i"), integer(3)), integer(19)],
        span: span(),
    };
    let mut inner = dynamic_loop(
        var("i"),
        None,
        clipped,
        vec![assign_element("z", var("j"), real(1.0))],
    );
    let rumoca_core::Statement::For { indices, .. } = &mut inner else {
        unreachable!()
    };
    indices[0].binder = issued;
    let source = vec![for_loop("i", 16, vec![inner])];
    let compacted = rectangularize_dependent_loops(
        &source,
        &HashMap::new(),
        &ShapeEnvironment::default(),
        &ValueKinds::default(),
    )
    .unwrap();
    let rumoca_core::Statement::For { equations, .. } = &compacted[0] else {
        panic!("outer domain")
    };
    let rumoca_core::Statement::For { indices, .. } = &equations[0] else {
        panic!("inner domain")
    };
    assert_eq!(indices[0].ident, "j");
    assert_eq!(indices[0].binder, issued);
}

fn assert_moving_window(step: i64, expected: i64) {
    let issued = rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(84));
    let coordinate = Expression::VarRef {
        name: issued.reference("j", span()).unwrap(),
        subscripts: Vec::new(),
        span: span(),
    };
    let clipped = Expression::BuiltinCall {
        function: BuiltinFunction::Min,
        args: vec![binary(OpBinary::Add, var("i"), integer(3)), integer(19)],
        span: span(),
    };
    let (start, end) = if step == 1 {
        (var("i"), clipped)
    } else {
        (clipped, var("i"))
    };
    let mut inner = dynamic_loop(
        start,
        (step == -1).then_some(step),
        end,
        vec![assign(
            "y",
            Expression::BuiltinCall {
                function: BuiltinFunction::Mod,
                args: vec![
                    binary(
                        OpBinary::Add,
                        binary(OpBinary::Mul, var("y"), integer(10)),
                        coordinate,
                    ),
                    integer(997),
                ],
                span: span(),
            },
        )],
    );
    let rumoca_core::Statement::For { indices, .. } = &mut inner else {
        unreachable!()
    };
    indices[0].binder = issued;
    let source = vec![assign("y", integer(0)), for_loop("i", 21, vec![inner])];
    let compacted = rectangularize_dependent_loops(
        &source,
        &HashMap::new(),
        &ShapeEnvironment::default(),
        &ValueKinds::default(),
    )
    .unwrap();
    let rumoca_core::Statement::For { equations, .. } = &compacted[1] else {
        panic!("outer domain")
    };
    let rumoca_core::Statement::For { indices, .. } = &equations[0] else {
        panic!("window domain")
    };
    assert_eq!(indices[0].range, oriented_integer_range(0, 3, step, span()));
    for entry in ENTRY_VALUES {
        let result = VarName::new("y");
        let mut environment = entry.environment();
        environment.insert(result.clone(), Value::Integer(0));
        let before = interpret(&source, &environment).unwrap();
        let after = interpret(&compacted, &environment).unwrap();
        assert_eq!(before.get(&result), Some(&Value::Integer(expected)));
        assert_eq!(before.get(&result), after.get(&result));
    }
}

#[test]
fn compacts_a_masked_window_using_its_preceding_end_assignment() {
    for step in [1, -1] {
        let source = masked_window(step, "unrelated");
        assert_masked_window(&source, step);
    }
}

#[test]
fn a_written_width_operand_prevents_compacting_the_reverse_window() {
    let source = masked_window(-1, "first");
    let (compacted, _) = compact_masked_window(&source);
    let range = masked_axis(&compacted);
    assert_eq!(range, &oriented_integer_range(1, 21, -1, span()));
}

#[test]
fn nested_triangular_iterations_reuse_the_checked_four_point_window() {
    for step in [1, -1] {
        let mut source = masked_window(step, "unrelated");
        let child = triangular_part(step);
        masked_body(&mut source).push(child);
        let (mut compacted, last) = compact_masked_window(&source);
        let [_, rumoca_core::Statement::For { indices, .. }] =
            masked_body(&mut compacted).as_slice()
        else {
            panic!("inner domain");
        };
        let expected_span = Span::from_offsets(rumoca_core::SourceId::DUMMY, 2, 3);
        assert_eq!(
            indices[0].range,
            oriented_integer_range(0, 3, step, expected_span)
        );
        for entry in ENTRY_VALUES {
            let mut environment = entry.environment();
            environment.insert(last.clone(), Value::Integer(1));
            environment.insert(VarName::new("first"), Value::Integer(1));
            environment.insert(VarName::new("unrelated"), Value::Integer(0));
            assert_eq!(
                interpret(&source, &environment).unwrap(),
                interpret(&compacted, &environment).unwrap()
            );
        }
    }
}

fn masked_body(statements: &mut [rumoca_core::Statement]) -> &mut Vec<rumoca_core::Statement> {
    use rumoca_core::Statement;
    let [Statement::For { equations, .. }] = statements else {
        panic!("outer domain")
    };
    let Statement::For { equations, .. } = &mut equations[3] else {
        panic!("window domain")
    };
    let [Statement::If { cond_blocks, .. }] = equations.as_mut_slice() else {
        panic!("window selection")
    };
    &mut cond_blocks[0].stmts
}

fn triangular_part(step: i64) -> rumoca_core::Statement {
    let point = source_scalar("k", 85);
    let row = source_scalar("j", 84);
    let (lower, upper) = if step == 1 {
        (
            binary(OpBinary::Ge, point.clone(), source_scalar("first", 3)),
            binary(OpBinary::Lt, point.clone(), row),
        )
    } else {
        (
            binary(OpBinary::Gt, point.clone(), row),
            binary(OpBinary::Le, point.clone(), source_scalar("last", 1)),
        )
    };
    let at = Span::from_offsets(rumoca_core::SourceId::DUMMY, 2, 3);
    rumoca_core::Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(85)),
            ident: "k".into(),
            range: oriented_integer_range(1, 21, step, at),
        }],
        equations: vec![rumoca_core::Statement::If {
            cond_blocks: vec![rumoca_core::StatementBlock {
                cond: binary(OpBinary::And, lower, upper),
                stmts: vec![assign("y", binary(OpBinary::Sub, point, var("y")))],
            }],
            else_block: None,
            span: at,
        }],
        span: at,
    }
}

fn source_scalar(name: &str, identity: u64) -> Expression {
    Expression::VarRef {
        name: rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(identity))
            .reference(name, span())
            .unwrap(),
        subscripts: Vec::new(),
        span: span(),
    }
}

fn masked_window(step: i64, reset: &str) -> Vec<rumoca_core::Statement> {
    let id = rumoca_core::DefId::new(84);
    let issued = rumoca_core::IndexBinderProvenance::Source(id);
    let coordinate = Expression::VarRef {
        name: issued.reference("j", span()).unwrap(),
        subscripts: Vec::new(),
        span: span(),
    };
    let upper = Expression::VarRef {
        name: rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(1))
            .reference("last", span())
            .unwrap(),
        subscripts: Vec::new(),
        span: span(),
    };
    let clipped = Expression::BuiltinCall {
        function: BuiltinFunction::Min,
        args: vec![binary(OpBinary::Add, var("first"), integer(3)), integer(19)],
        span: span(),
    };
    let selection = binary(
        OpBinary::And,
        binary(OpBinary::Ge, coordinate.clone(), source_scalar("first", 3)),
        binary(OpBinary::Le, coordinate.clone(), upper),
    );
    let mut masked = dynamic_loop(
        integer(if step == 1 { 1 } else { 21 }),
        (step == -1).then_some(step),
        integer(if step == 1 { 21 } else { 1 }),
        vec![rumoca_core::Statement::If {
            cond_blocks: vec![rumoca_core::StatementBlock {
                cond: selection,
                stmts: vec![assign("y", binary(OpBinary::Sub, coordinate, var("y")))],
            }],
            else_block: None,
            span: span(),
        }],
    );
    let rumoca_core::Statement::For { indices, .. } = &mut masked else {
        unreachable!()
    };
    indices[0].binder = issued;
    let mut reset = assign(reset, integer(1));
    let rumoca_core::Statement::Assignment { comp, .. } = &mut reset else {
        unreachable!()
    };
    let mut target = comp.parts()[0].clone();
    target.def_id = rumoca_core::DefId::new(2);
    *comp = comp.with_replaced_parts(vec![target]).unwrap();
    vec![for_loop(
        "i",
        21,
        vec![
            assign("first", var("i")),
            assign("last", clipped),
            reset,
            masked,
        ],
    )]
}

fn compact_masked_window(
    source: &[rumoca_core::Statement],
) -> (Vec<rumoca_core::Statement>, VarName) {
    let mut shapes = ShapeEnvironment::default();
    let last = VarName::new("last");
    shapes.bind_integer_bounds(VarName::new("first"), 1, 21);
    shapes.bind_integer_bounds(last.clone(), 1, 19);
    let compacted =
        rectangularize_dependent_loops(source, &HashMap::new(), &shapes, &ValueKinds::default())
            .unwrap();
    (compacted, last)
}

fn masked_axis(statements: &[rumoca_core::Statement]) -> &Expression {
    let rumoca_core::Statement::For { equations, .. } = &statements[0] else {
        panic!("outer domain")
    };
    let rumoca_core::Statement::For { indices, .. } = &equations[3] else {
        panic!("window domain")
    };
    &indices[0].range
}

fn assert_masked_window(source: &[rumoca_core::Statement], step: i64) {
    let (compacted, last) = compact_masked_window(source);
    assert_eq!(
        masked_axis(&compacted),
        &oriented_integer_range(0, 3, step, span())
    );
    let mut capacity = compacted.clone();
    use_entire_window_as_an_array_index(&mut capacity);
    for entry in ENTRY_VALUES {
        let mut environment = entry.environment();
        environment.insert(last.clone(), Value::Integer(1));
        environment.insert(VarName::new("first"), Value::Integer(1));
        environment.insert(VarName::new("unrelated"), Value::Integer(0));
        assert_eq!(
            interpret(source, &environment).unwrap(),
            interpret(&compacted, &environment).unwrap()
        );
        environment.insert(VarName::new("t"), Value::Array(vec![Value::Real(0.0); 21]));
        interpret(&capacity, &environment).expect("masked offsets also have in-range coordinates");
    }
}

fn use_entire_window_as_an_array_index(statements: &mut [rumoca_core::Statement]) {
    use rumoca_core::Statement;
    let [Statement::For { equations, .. }] = statements else {
        panic!("outer domain")
    };
    let Statement::For { equations, .. } = &mut equations[3] else {
        panic!("window domain")
    };
    let [Statement::If { cond_blocks, .. }] = equations.as_slice() else {
        panic!("window selection")
    };
    let [
        Statement::Assignment {
            value: Expression::Binary { lhs, .. },
            ..
        },
    ] = cond_blocks[0].stmts.as_slice()
    else {
        panic!("selected coordinate")
    };
    *equations = vec![assign_element("t", (**lhs).clone(), real(1.0))];
}

#[test]
fn bounded_dynamic_strides_preserve_point_order_empty_domains_and_array_aliases() {
    for step in [1, 2, -1, -2] {
        let (start, end) = if step > 0 {
            (var("i"), integer(3))
        } else {
            (var("i"), integer(1))
        };
        let body = vec![
            assign("y", real(0.0)),
            assign("t", var("r")),
            for_loop(
                "i",
                3,
                vec![dynamic_loop(
                    start,
                    Some(step),
                    end,
                    vec![
                        assign_element(
                            "t",
                            var("j"),
                            binary(OpBinary::Add, element("t", var("j")), var("y")),
                        ),
                        ordered_update(),
                    ],
                )],
            ),
            assign("w", var("t")),
        ];
        let compacted = rectangularize_dependent_loops(
            &body,
            &HashMap::new(),
            &ShapeEnvironment::default(),
            &ValueKinds::default(),
        )
        .expect("immutable bounded strided domains have a compact owner");
        assert_ne!(format!("{body:?}"), format!("{compacted:?}"));
        for entry in ENTRY_VALUES {
            let environment = entry.environment();
            let before =
                interpret(&body, &environment).expect("source fixture is finite and in bounds");
            let after = interpret(&compacted, &environment)
                .expect("compact fixture executes the same points");
            for name in ["y", "w"] {
                assert_eq!(
                    before.get(&VarName::new(name)),
                    after.get(&VarName::new(name)),
                    "step{step} {name}"
                );
            }
        }
    }
    let body = vec![
        assign("y", real(0.0)),
        for_loop(
            "i",
            3,
            vec![dynamic_loop(
                var("i"),
                Some(-1),
                integer(4),
                vec![ordered_update()],
            )],
        ),
    ];
    let compacted = rectangularize_dependent_loops(
        &body,
        &HashMap::new(),
        &ShapeEnvironment::default(),
        &ValueKinds::default(),
    )
    .expect("the empty descending envelope remains compact");
    for entry in ENTRY_VALUES {
        assert_eq!(
            interpret(&body, &entry.environment()),
            interpret(&compacted, &entry.environment())
        );
    }
}

#[test]
fn mutable_range_operand_requires_entry_snapshot_instead_of_live_membership_reads() {
    let body = vec![dynamic_loop(
        integer(1),
        None,
        var("k"),
        vec![ordered_update(), assign("k", integer(0))],
    )];
    let mut shapes = ShapeEnvironment::default();
    shapes.bind_integer_bounds(VarName::new("k"), 0, 3);
    let error =
        rectangularize_dependent_loops(&body, &HashMap::new(), &shapes, &ValueKinds::default())
            .expect_err("a body write cannot change the entry range");
    assert!(format!("{error:?}").contains("entry snapshot"));
}

#[test]
fn shape_query_range_operand_needs_no_entry_snapshot_but_element_read_does() {
    let body = vec![ordered_update(), assign("x", integer(0))];
    let size_end = Expression::BuiltinCall {
        function: rumoca_core::BuiltinFunction::Size,
        args: vec![var("x"), integer(1)],
        span: span(),
    };
    require_entry_invariant_range(&size_end, &body, span())
        .expect("a declared-shape query is not a value read");
    let error = require_entry_invariant_range(&element("x", integer(1)), &body, span())
        .expect_err("an element read of a written operand needs the snapshot");
    assert!(format!("{error:?}").contains("entry snapshot"));
}

#[test]
fn full14400_parent_domain_does_not_expand_statement_storage() {
    let body = vec![for_loop(
        "i",
        14400,
        vec![dynamic_loop(
            var("i"),
            Some(-2),
            integer(1),
            vec![assign("y", binary(OpBinary::Add, var("y"), var("j")))],
        )],
    )];
    let compacted = rectangularize_dependent_loops(
        &body,
        &HashMap::new(),
        &ShapeEnvironment::default(),
        &ValueKinds::default(),
    )
    .expect("the full finite parent keeps one bounded nested domain");
    let [rumoca_core::Statement::For { equations, .. }] = compacted.as_slice() else {
        panic!("outer source loop remains one owner")
    };
    let [
        rumoca_core::Statement::For {
            indices, equations, ..
        },
    ] = equations.as_slice()
    else {
        panic!("inner source loop remains one owner")
    };
    assert_eq!(indices.len(), 1);
    assert_eq!(equations.len(), 1);
    assert!(matches!(&equations[0], rumoca_core::Statement::If { .. }));
}

#[test]
fn nonlinear_range_start_keeps_interior_points_in_its_conservative_envelope() {
    let outer = rumoca_core::Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: "i".to_string(),
            range: Expression::Range {
                start: Box::new(integer(-3)),
                step: None,
                end: Box::new(integer(3)),
                span: span(),
            },
        }],
        equations: vec![dynamic_loop(
            binary(OpBinary::Mul, var("i"), var("i")),
            None,
            integer(9),
            vec![assign("y", binary(OpBinary::Add, var("y"), var("j")))],
        )],
        span: span(),
    };
    let body = vec![assign("y", real(0.0)), outer];
    let compacted = rectangularize_dependent_loops(
        &body,
        &HashMap::new(),
        &ShapeEnvironment::default(),
        &ValueKinds::default(),
    )
    .expect("checked interval arithmetic bounds the nonlinear start");
    for entry in ENTRY_VALUES {
        let before = interpret(&body, &entry.environment()).expect("source is finite");
        let after = interpret(&compacted, &entry.environment())
            .expect("compact mask preserves all interior points");
        assert_eq!(
            before.get(&VarName::new("y")),
            after.get(&VarName::new("y"))
        );
    }
}

#[test]
fn empty_dynamic_domain_preserves_the_initial_signed_zero() {
    use super::super::preservation_values::Value;
    let body = vec![
        assign("y", real(-0.0)),
        for_loop(
            "i",
            3,
            vec![dynamic_loop(
                var("i"),
                None,
                integer(0),
                vec![assign("y", var("j"))],
            )],
        ),
    ];
    let compacted = rectangularize_dependent_loops(
        &body,
        &HashMap::new(),
        &ShapeEnvironment::default(),
        &ValueKinds::default(),
    )
    .expect("a proven empty envelope has a compact owner");
    assert_ne!(format!("{body:?}"), format!("{compacted:?}"));
    for entry in ENTRY_VALUES {
        for statements in [&body, &compacted] {
            let values =
                interpret(statements, &entry.environment()).expect("the empty domain terminates");
            let Some(Value::Real(value)) = values.get(&VarName::new("y")) else {
                panic!("the Real output retains its initial type")
            };
            assert_eq!(value.to_bits(), (-0.0_f64).to_bits());
        }
    }
}

#[test]
fn enclosing_binder_shadows_settled_outer_values_during_envelope_recognition() {
    let body = vec![
        assign("y", real(0.0)),
        for_loop(
            "i",
            3,
            vec![dynamic_loop(
                var("i"),
                Some(2),
                integer(3),
                vec![ordered_update()],
            )],
        ),
    ];
    let mut shapes = ShapeEnvironment::default();
    shapes.bind_scalar_value(VarName::new("i"), EvalValue::Integer(987));
    let static_integers = HashMap::from([(VarName::new("i"), 987)]);
    let compacted =
        rectangularize_dependent_loops(&body, &static_integers, &shapes, &ValueKinds::default())
            .expect("the inner range reads the lexical binder");
    assert_ne!(format!("{body:?}"), format!("{compacted:?}"));
    for entry in ENTRY_VALUES {
        let before = interpret(&body, &entry.environment()).expect("source is finite");
        let after = interpret(&compacted, &entry.environment()).expect("compact source is finite");
        assert_eq!(
            before.get(&VarName::new("y")),
            after.get(&VarName::new("y"))
        );
    }
}

#[test]
fn generated_stride_difference_requires_checked_integer_bounds() {
    let body = vec![dynamic_loop(
        var("limit"),
        Some(2),
        integer(0),
        vec![ordered_update()],
    )];
    let mut shapes = ShapeEnvironment::default();
    shapes.bind_integer_bounds(VarName::new("limit"), i64::MIN, i64::MIN + 1);
    let compacted =
        rectangularize_dependent_loops(&body, &HashMap::new(), &shapes, &ValueKinds::default())
            .expect("a missing arithmetic proof leaves the source for typed refusal");
    assert_eq!(
        format!("{body:?}"),
        format!("{compacted:?}"),
        "an overflowing generated difference cannot gain an owner"
    );
}

#[test]
fn membership_guard_uses_issued_source_id_with_unused_or_shadowed_body() {
    let issued = rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(42));
    let inner = rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(43));
    let nested = rumoca_core::Statement::For {
        indices: vec![rumoca_core::ForIndex {
            binder: inner,
            ident: "j".into(),
            range: integer_range(1, 2, span()),
        }],
        equations: vec![assign(
            "y",
            Expression::VarRef {
                name: inner.reference("j", span()).unwrap(),
                subscripts: Vec::new(),
                span: span(),
            },
        )],
        span: span(),
    };
    for body in [vec![assign("y", real(7.0))], vec![nested]] {
        let mut statement = dynamic_loop(integer(1), None, var("k"), body);
        let rumoca_core::Statement::For { indices, .. } = &mut statement else {
            unreachable!()
        };
        indices[0].binder = issued;
        let mut shapes = ShapeEnvironment::default();
        shapes.bind_integer_bounds(VarName::new("k"), 1, 3);
        let compacted = rectangularize_dependent_loops(
            &[statement],
            &HashMap::new(),
            &shapes,
            &ValueKinds::default(),
        )
        .unwrap();
        let rumoca_core::Statement::For { equations, .. } = &compacted[0] else {
            panic!("compact loop")
        };
        let rumoca_core::Statement::If { cond_blocks, .. } = &equations[0] else {
            panic!("membership guard")
        };
        assert_guard_identity(&cond_blocks[0].cond, issued);
    }
}

fn assert_guard_identity(guard: &Expression, binder: rumoca_core::IndexBinderProvenance) {
    struct References(Vec<Reference>);
    impl rumoca_core::ExpressionVisitor for References {
        fn visit_call_result(&mut self, _id: rumoca_core::CallResultId) {}
        fn visit_var_ref(&mut self, reference: &Reference, subscripts: &[Subscript]) {
            if reference.as_str() == "j" {
                self.0.push(reference.clone());
            }
            self.walk_var_ref(reference, subscripts);
        }
    }
    let mut references = References(Vec::new());
    rumoca_core::ExpressionVisitor::visit_expression(&mut references, guard);
    assert!(!references.0.is_empty());
    for reference in references.0 {
        match binder {
            rumoca_core::IndexBinderProvenance::Source(id) => {
                assert_eq!(reference.target_def_id(), Some(id))
            }
            rumoca_core::IndexBinderProvenance::Generated => assert!(reference.is_generated()),
        }
    }
}

#[test]
fn membership_guard_constructor_preserves_generated_and_refuses_reserved_source_id() {
    let range_span = Span::from_offsets(
        rumoca_core::SourceId::from_source_name("membership_guard.mo"),
        2,
        6,
    );
    let range = integer_range(1, 3, range_span);
    let guard = range_membership_guard(
        rumoca_core::IndexBinderProvenance::Generated,
        "j",
        &range,
        1,
        span(),
    )
    .unwrap();
    assert_guard_identity(&guard, rumoca_core::IndexBinderProvenance::Generated);
    let error = range_membership_guard(
        rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(0)),
        "j",
        &range,
        1,
        span(),
    )
    .unwrap_err();
    assert!(
        matches!(error, ToDaeError::UnsupportedFlatSemantics { feature, detail, span: actual } if feature == "function loop iterator" && detail.contains("reserved unresolved DefId(0)") && actual == range_span)
    );
}

#[test]
fn membership_guard_comprehension_preserves_body_read_admission_and_issued_identity() {
    let issued = rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(42));
    let foreign = rumoca_core::IndexBinderProvenance::Source(rumoca_core::DefId::new(41));
    let mut shapes = ShapeEnvironment::default();
    shapes.bind_integer_bounds(VarName::new("k"), 1, 3);
    let bounds = HashMap::from([(VarName::new("k"), (1, 3))]);
    let integers = HashMap::new();
    for (binder, body, admitted) in [
        (issued, integer(7), false),
        (
            issued,
            Expression::VarRef {
                name: foreign.reference("j", span()).unwrap(),
                subscripts: Vec::new(),
                span: span(),
            },
            false,
        ),
        (
            rumoca_core::IndexBinderProvenance::Generated,
            Expression::VarRef {
                name: foreign.reference("j", span()).unwrap(),
                subscripts: Vec::new(),
                span: span(),
            },
            false,
        ),
        (
            issued,
            Expression::VarRef {
                name: issued.reference("j", span()).unwrap(),
                subscripts: Vec::new(),
                span: span(),
            },
            true,
        ),
    ] {
        let expression = Expression::ArrayComprehension {
            expr: Box::new(body),
            indices: vec![rumoca_core::ComprehensionIndex {
                binder,
                name: "j".into(),
                range: Expression::Range {
                    start: Box::new(integer(1)),
                    step: None,
                    end: Box::new(var("k")),
                    span: span(),
                },
            }],
            filter: None,
            span: span(),
        };
        let mut rewriter = MaskedComprehensionRewriter {
            static_integers: &integers,
            shapes: &shapes,
            bounds: &bounds,
            error: None,
        };
        let rewritten = rewriter.rewrite_expression(&expression);
        assert!(rewriter.error.is_none());
        if !admitted {
            assert_eq!(rewritten, expression);
            continue;
        }
        let Expression::ArrayComprehension { expr, .. } = rewritten else {
            panic!("constructor")
        };
        let Expression::If { branches, .. } = *expr else {
            panic!("admitted membership guard")
        };
        assert_guard_identity(&branches[0].0, issued);
    }
}

#[test]
fn indexed_runtime_domain_preserves_empty_short_and_invalid_iterations() {
    use super::super::preservation_values::Value;
    let body = vec![dynamic_loop(
        integer(1),
        None,
        var("n"),
        vec![assign(
            "y",
            binary(
                OpBinary::Add,
                var("y"),
                element(
                    "r",
                    Expression::VarRef {
                        name: Reference::generated("j"),
                        subscripts: vec![],
                        span: span(),
                    },
                ),
            ),
        )],
    )];
    let mut shapes = ShapeEnvironment::default();
    shapes.insert(VarName::new("r"), vec![3]);
    let normalized =
        rectangularize_dependent_loops(&body, &HashMap::new(), &shapes, &ValueKinds::default())
            .unwrap();
    assert_ne!(normalized, body);
    for count in [-1, 0, 1, 3, 4, 10] {
        let mut values = ENTRY_VALUES[0].environment();
        values.insert(VarName::new("n"), Value::Integer(count));
        let expected = interpret(&body, &values);
        let actual = interpret(&normalized, &values);
        assert_eq!(expected.is_err(), count > 3);
        assert_eq!(expected, actual);
    }
}

#[test]
fn guarded_indexed_scan_requires_a_repeatable_iterator_independent_predicate() {
    let iterator = Expression::VarRef {
        name: Reference::generated("j"),
        subscripts: vec![],
        span: span(),
    };
    let mut shapes = ShapeEnvironment::default();
    shapes.insert(VarName::new("r"), vec![3]);
    let condition = |lhs| rumoca_core::Statement::If {
        cond_blocks: vec![rumoca_core::StatementBlock {
            cond: binary(
                OpBinary::And,
                lhs,
                binary(OpBinary::Gt, element("r", iterator.clone()), real(2.0)),
            ),
            stmts: vec![assign("y", real(7.0))],
        }],
        else_block: None,
        span: span(),
    };
    for (lhs, accepted) in [
        (var("enabled"), true),
        (binary(OpBinary::Gt, iterator.clone(), integer(7)), false),
    ] {
        let source = vec![dynamic_loop(
            integer(1),
            None,
            var("n"),
            vec![for_loop("i", 3, vec![condition(lhs)])],
        )];
        let actual = rectangularize_dependent_loops(
            &source,
            &HashMap::new(),
            &shapes,
            &ValueKinds::default(),
        )
        .unwrap();
        assert_eq!(source != actual, accepted);
    }
}
