//! Structural controls for branch-selection captures and their scope proof.

use rumoca_core::{ComponentRefPart, ComponentReference, DefId, ForIndex, SourceMap, Statement};

use super::*;

fn span(start: usize) -> Span {
    let mut sources = SourceMap::new();
    let source = sources.add("captures.mo", &" ".repeat(256));
    Span::from_offsets(source, start, start + 1)
}

fn target(name: &str, id: u32, at: Span) -> ComponentReference {
    ComponentReference::construct(
        true,
        at,
        vec![ComponentRefPart {
            ident: name.into(),
            span: at,
            subs: vec![],
            def_id: DefId::new(u64::from(id)),
        }],
    )
    .unwrap()
}

fn read(name: &str, at: Span) -> Expression {
    Expression::VarRef {
        name: Reference::generated(name),
        subscripts: vec![],
        span: at,
    }
}

fn assign(name: &str, id: u32, value: Expression, at: Span) -> Statement {
    Statement::Assignment {
        comp: target(name, id, at),
        value,
        span: at,
    }
}

fn boolean(value: bool, at: Span) -> Expression {
    Expression::Literal {
        value: Literal::Boolean(value),
        span: at,
    }
}

fn for_loop(binder: &str, body: Vec<Statement>, at: Span) -> Statement {
    Statement::For {
        indices: vec![ForIndex {
            binder: rumoca_core::IndexBinderProvenance::Generated,
            ident: binder.into(),
            range: Expression::Range {
                start: Box::new(Expression::Literal {
                    value: Literal::Integer(1),
                    span: at,
                }),
                step: None,
                end: Box::new(Expression::Literal {
                    value: Literal::Integer(2),
                    span: at,
                }),
                span: at,
            },
        }],
        equations: body,
        span: at,
    }
}

/// `for i loop if valid then valid := false; for j loop x := 1 end for end if end for`
fn nested_mutable_gate() -> Vec<Statement> {
    let inner = for_loop(
        "j",
        vec![assign("x", 2, boolean(true, span(40)), span(41))],
        span(42),
    );
    let gate = Statement::If {
        cond_blocks: vec![rumoca_core::StatementBlock {
            cond: read("valid", span(20)),
            stmts: vec![
                assign("valid", 1, boolean(false, span(30)), span(31)),
                inner,
            ],
        }],
        else_block: None,
        span: span(21),
    };
    vec![for_loop("i", vec![gate], span(10))]
}

#[test]
fn a_conditional_inside_a_loop_body_is_captured_in_that_body() {
    let mut guards = Vec::new();
    let normalized = snapshot_loop_conditionals(&nested_mutable_gate(), &mut guards).unwrap();
    let [guard] = guards.as_slice() else {
        panic!("one capture for one mutable selection: {guards:?}")
    };
    // The capture reads the source predicate at the conditional's position.
    assert_eq!(guard.value, read("valid", span(20)));
    let [Statement::For { equations, .. }] = normalized.as_slice() else {
        panic!("the outer loop is preserved: {normalized:#?}")
    };
    assert!(
        matches!(&equations[0], Statement::Empty { span: at, generated_boolean: Some(rumoca_core::GeneratedBooleanId(0)) } if *at == guard.span),
        "the capture is the first statement of each outer iteration: {equations:#?}"
    );
    // The predicate's own write and the inner loop body run under the capture,
    // never under the live source predicate.
    let selection = read(guard.target.as_str(), guard.span);
    let Statement::If { cond_blocks, .. } = &equations[1] else {
        panic!("the prefix write is guarded: {equations:#?}")
    };
    assert_eq!(cond_blocks[0].cond, selection);
    let Statement::For {
        equations: inner, ..
    } = &equations[2]
    else {
        panic!("the inner loop stays a loop: {equations:#?}")
    };
    let Statement::If { cond_blocks, .. } = &inner[0] else {
        panic!("the guard moves into the inner loop body: {inner:#?}")
    };
    assert_eq!(cond_blocks[0].cond, selection);
}

#[test]
fn a_branch_prefix_before_a_loop_keeps_one_ordered_statement_sequence() {
    let write = assign("valid", 1, boolean(false, span(30)), span(31));
    let read_after_write = assign("x", 2, read("valid", span(32)), span(33));
    let body = [Statement::If {
        cond_blocks: vec![rumoca_core::StatementBlock {
            cond: read("valid", span(20)),
            stmts: vec![
                write.clone(),
                read_after_write.clone(),
                for_loop(
                    "j",
                    vec![assign("x", 2, read("x", span(34)), span(35))],
                    span(36),
                ),
            ],
        }],
        else_block: None,
        span: span(21),
    }];
    let mut guards = Vec::new();
    let normalized = snapshot_loop_conditionals(&body, &mut guards).unwrap();
    let [
        Statement::Empty { .. },
        Statement::If {
            cond_blocks,
            else_block: None,
            ..
        },
        Statement::For { .. },
    ] = normalized.as_slice()
    else {
        panic!("expected one guarded prefix ahead of the loop: {normalized:#?}");
    };
    assert_eq!(
        cond_blocks[0].cond,
        read(guards[0].target.as_str(), guards[0].span)
    );
    assert_eq!(cond_blocks[0].stmts, [write, read_after_write]);
}

#[test]
fn an_immutable_selection_issues_no_capture() {
    let mut guards = vec![GeneratedBooleanDefinition {
        mutable: false,
        target: VarName::new("returned"),
        value: boolean(true, span(5)),
        span: span(5),
    }];
    let body = vec![
        marker(0, span(5)),
        Statement::If {
            cond_blocks: vec![rumoca_core::StatementBlock {
                cond: read("returned", span(6)),
                stmts: vec![for_loop(
                    "j",
                    vec![assign("x", 2, boolean(true, span(40)), span(41))],
                    span(42),
                )],
            }],
            else_block: None,
            span: span(7),
        },
    ];
    snapshot_loop_conditionals(&body, &mut guards).unwrap();
    assert_eq!(
        guards.len(),
        1,
        "an immutable condition is its own selection"
    );
}

fn capture(name: &str, at: Span) -> GeneratedBooleanDefinition {
    GeneratedBooleanDefinition {
        mutable: false,
        target: VarName::new(name),
        value: boolean(true, at),
        span: at,
    }
}

fn marker(id: usize, span: Span) -> Statement {
    Statement::Empty {
        span,
        generated_boolean: Some(rumoca_core::GeneratedBooleanId(id)),
    }
}

#[test]
fn a_read_before_its_capture_is_refused() {
    let guards = [capture("g", span(50))];
    let body = vec![
        assign("x", 2, read("g", span(51)), span(52)),
        marker(0, span(50)),
    ];
    assert!(certify_generated_scopes(&body, &guards).is_err());
}

#[test]
fn a_read_after_its_sequence_ends_is_refused() {
    let guards = [capture("g", span(50))];
    let body = vec![
        for_loop("i", vec![marker(0, span(50))], span(53)),
        assign("x", 2, read("g", span(51)), span(52)),
    ];
    assert!(certify_generated_scopes(&body, &guards).is_err());
}

#[test]
fn a_nested_read_after_its_capture_is_in_scope() {
    let guards = [capture("g", span(50))];
    let body = vec![
        marker(0, span(50)),
        for_loop(
            "i",
            vec![assign("x", 2, read("g", span(51)), span(52))],
            span(53),
        ),
    ];
    certify_generated_scopes(&body, &guards).unwrap();
}

#[test]
fn a_repeated_capture_in_one_scope_is_refused() {
    let guards = [capture("g", span(50))];
    let body = vec![marker(0, span(50)), marker(0, span(50))];
    assert!(certify_generated_scopes(&body, &guards).is_err());
}

#[test]
fn copied_source_occurrences_issue_distinct_captures() {
    let original = nested_mutable_gate();
    let body = [original.clone(), original].concat();
    let mut guards = Vec::new();
    let normalized = snapshot_loop_conditionals(&body, &mut guards).unwrap();
    assert_eq!(guards.len(), 2);
    assert_eq!(guards[0].span, guards[1].span);
    assert_ne!(guards[0].target, guards[1].target);
    certify_generated_scopes(&normalized, &guards).unwrap();
}

#[test]
fn a_repeated_id_in_disjoint_scopes_is_refused() {
    let guards = [capture("g", span(50))];
    let body = vec![
        for_loop("i", vec![marker(0, span(50))], span(51)),
        for_loop("j", vec![marker(0, span(50))], span(52)),
    ];
    assert!(certify_generated_scopes(&body, &guards).is_err());
}

#[test]
fn an_unissued_id_or_changed_provenance_is_refused() {
    let guards = [capture("g", span(50))];
    for statement in [marker(1, span(50)), marker(0, span(51))] {
        assert!(certify_generated_scopes(&[statement], &guards).is_err());
    }
}

#[test]
fn a_catalog_lookup_refuses_an_unissued_marker_without_panicking() {
    use super::super::function_returns::{generated_boolean_definition, issued_generated_boolean};
    let guards = [capture("g", span(50))];
    let issued = marker(0, span(50));
    assert!(matches!(
        generated_boolean_definition(&issued, &guards),
        Ok(Some(guard)) if guard.target == VarName::new("g")
    ));
    for statement in [marker(1, span(50)), marker(0, span(51))] {
        assert!(generated_boolean_definition(&statement, &guards).is_err());
        assert!(issued_generated_boolean(&statement, &guards).is_none());
    }
}

#[test]
fn an_ordinary_empty_statement_does_not_define_a_capture() {
    let guards = [capture("g", span(50))];
    let body = vec![
        Statement::Empty {
            span: span(50),
            generated_boolean: None,
        },
        assign("x", 2, read("g", span(51)), span(52)),
    ];
    assert!(certify_generated_scopes(&body, &guards).is_err());
}

#[test]
fn lexical_loop_entries_bind_only_the_actual_normalized_source() {
    let mut guards = Vec::new();
    let (normalized, entries) =
        snapshot_loop_conditionals_with_entries(&nested_mutable_gate(), &mut guards).unwrap();
    let bound = bind_loop_selections(&normalized, &entries);
    assert_eq!(bound.len(), 2);
    let [Statement::For { equations, .. }] = normalized.as_slice() else {
        panic!("outer loop")
    };
    let Statement::For {
        equations: inner, ..
    } = &equations[2]
    else {
        panic!("selected child")
    };
    let selection = bound[1]
        .condition_for(inner)
        .expect("normalizer owns the child selection");
    assert_eq!(selection, &read(guards[0].target.as_str(), guards[0].span));
    assert!(bound[0].condition_for(equations).is_none());
    let foreign = inner.clone();
    assert!(bound[1].condition_for(&foreign).is_none());
}

#[test]
#[should_panic(expected = "the same normalized loop has an issued decision")]
fn lexical_loop_binding_refuses_missing_normalizer_decisions() {
    let mut guards = Vec::new();
    let (normalized, _) =
        snapshot_loop_conditionals_with_entries(&nested_mutable_gate(), &mut guards).unwrap();
    bind_loop_selections(&normalized, &[]);
}

#[test]
fn selected_nested_loop_resets_its_private_break_state_before_reading_it() {
    let inner = for_loop("k", vec![Statement::Break { span: span(40) }], span(41));
    let outer = for_loop("j", vec![inner], span(42));
    let body = vec![Statement::If {
        cond_blocks: vec![rumoca_core::StatementBlock {
            cond: read("visible", span(30)),
            stmts: vec![outer],
        }],
        else_block: None,
        span: span(31),
    }];
    let mut exits = normalize_function_returns(&body, span(0)).unwrap();
    let normalized = snapshot_loop_conditionals(&exits.statements, &mut exits.guards).unwrap();
    let Statement::For { equations, .. } = &normalized[1] else {
        panic!("expected outer loop");
    };
    let reset = super::function_returns::generated_boolean_definition(&equations[0], &exits.guards)
        .unwrap()
        .unwrap();
    assert!(reset.mutable);
    assert!(matches!(
        reset.value,
        Expression::Literal {
            value: Literal::Boolean(false),
            ..
        }
    ));
}
