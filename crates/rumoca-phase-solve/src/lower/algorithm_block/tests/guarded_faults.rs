//! Ordered stores and faults across guards and loops.

use super::*;

/// DoStep stores `out := 1.0`, then `count := k + 1`, which overflows for
/// `k = i32::MAX`; `looped` puts both in a two-iteration loop, else they sit
/// under `if flag`.
fn guarded_block(looped: bool) -> Block {
    use rumoca_ir_galec::ast::ForLoop;
    let mut block = Block::new(n("Guarded"));
    block.interface = vec![
        InterfaceVariable {
            kind: InterfaceKind::Input,
            decl: VariableDeclaration::scalar(ScalarType::Boolean, n("flag")),
            start: None,
        },
        InterfaceVariable {
            kind: InterfaceKind::Input,
            decl: VariableDeclaration::scalar(ScalarType::Integer, n("k")),
            start: None,
        },
        InterfaceVariable {
            kind: InterfaceKind::Output,
            decl: real_decl(n("out")),
            start: None,
        },
        InterfaceVariable {
            kind: InterfaceKind::TunableParameter,
            decl: real_decl(n("period")),
            start: Some(r(0.01)),
        },
    ];
    block.protected = vec![ProtectedEntity {
        kind: ProtectedKind::State,
        decl: VariableDeclaration::scalar(ScalarType::Integer, n("count")),
        start: None,
    }];
    block.initialize_states_and_outputs.statements = vec![
        plain(state("out"), r(0.0)),
        plain(state("count"), Expression::Integer(0)),
    ];
    let body = vec![
        plain(state("out"), r(1.0)),
        plain(
            state("count"),
            bin(BinaryOp::Add, sref("k"), Expression::Integer(1)),
        ),
    ];
    let statement = if looped {
        Statement::for_loop(ForLoop::new(
            Some(n("step")),
            Expression::Integer(1),
            None,
            Expression::Integer(2),
            body,
        ))
    } else {
        Statement::If(IfStatement::new(
            vec![IfBranch {
                condition: Condition::Expression(sref("flag")),
                body,
                span: Span::DUMMY,
            }],
            None,
        ))
    };
    block.do_step.statements = vec![Spanned::dummy(statement)];
    respan(&mut block);
    block
}

#[test]
fn an_if_body_publishes_each_statement_and_a_loop_that_could_lose_one_is_refused() {
    use rumoca_eval_galec::{Evaluator, IntegerDomain, Value};
    use rumoca_ir_solve::SolveBlockMethodKind;

    // Split `if`: `out` is stored before `count` overflows, on both sides.
    let package = try_package(guarded_block(false)).expect("the guarded block validates");
    let solve = lower_algorithm_block(&package, binary64()).expect("a split if is exact");
    let checked =
        rumoca_ir_galec::package::CheckedAlgorithmBlock::construct(package.block().clone())
            .unwrap();
    let mut oracle = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
    let names = ["flag", "k", "out", "period", "count"];
    let mut state = initialized_constants(&solve);
    oracle.set_state("flag", Value::Boolean(true)).unwrap();
    oracle
        .set_state("k", Value::Integer(i32::MAX.into()))
        .unwrap();
    oracle.set_state("period", Value::Real(0.01)).unwrap();
    state[0] = Some(boolean(true));
    state[1] = Some(int32(i32::MAX.into()));
    state[3] = Some(real64(0.01));
    oracle.startup().unwrap();
    rumoca_eval_solve::eval_algorithm_method(
        &solve,
        SolveBlockMethodKind::InitializeStatesAndOutputs,
        &mut state,
    )
    .unwrap();
    assert!(oracle.do_step().is_err());
    assert!(
        rumoca_eval_solve::eval_algorithm_method(&solve, SolveBlockMethodKind::DoStep, &mut state)
            .is_err()
    );
    for (slot, name) in names.iter().enumerate() {
        assert_eq!(
            solve_bits(state[slot].as_ref()),
            oracle_bits(oracle.state(name).unwrap()),
            "after the fault: {name}"
        );
    }
    assert_eq!(solve_bits(state[2].as_ref()), Bits::Real(1.0f64.to_bits()));

    // In a loop the first iteration's store precedes the second's fault, and
    // the loop is one region: refused.
    let package = try_package(guarded_block(true)).expect("the looped block validates");
    let Err(error) = lower_algorithm_block(&package, binary64()) else {
        panic!("an effect before a fault inside one loop region is refused");
    };
    assert_eq!(error.code(), EL007_UNSUPPORTED_ALGORITHM_CODE);
    assert!(error.to_string().contains("fault after"), "{error}");
}

fn recalibration(shape: &[i64], statements: Vec<Spanned<Statement>>) -> Block {
    let mut block = Block::new(n("Calibration"));
    block.interface = vec![
        InterfaceVariable {
            kind: InterfaceKind::TunableParameter,
            decl: decl(ScalarType::Boolean, "flag", 1),
            start: Some(Expression::Bool(true)),
        },
        InterfaceVariable {
            kind: InterfaceKind::TunableParameter,
            decl: decl(ScalarType::Integer, "i", 2),
            start: Some(Expression::Integer(6)),
        },
    ];
    block.protected.push(ProtectedEntity {
        kind: ProtectedKind::DependentParameter,
        decl: dims(decl(ScalarType::Integer, "p", 3), shape),
        start: None,
    });
    block.initialize_dependent_parameters.statements = statements;
    respan(&mut block);
    block
}

fn increment() -> Expression {
    bin(BinaryOp::Add, sref("i"), Expression::Integer(1))
}

fn guarded_initializer(otherwise: Expression) -> Spanned<Statement> {
    Spanned::dummy(Statement::If(IfStatement::new(
        vec![IfBranch {
            condition: Condition::Expression(sref("flag")),
            body: vec![plain(state("p"), Expression::Integer(3))],
            span: Span::DUMMY,
        }],
        Some(vec![plain(state("p"), otherwise)]),
    )))
}

fn reject_exposed_seed(
    block: Block,
    before: rumoca_eval_galec::Value,
    after: rumoca_eval_galec::Value,
) {
    use rumoca_eval_galec::{EvaluationError, Evaluator, IntegerDomain, Value};
    let package = package(block);
    let mut oracle = Evaluator::new(package.checked_block(), IntegerDomain::signed_32()).unwrap();
    oracle.startup().unwrap();
    assert_eq!(oracle.state("p"), Ok(&before));
    oracle.set_state("flag", Value::Boolean(false)).unwrap();
    oracle
        .set_state("i", Value::Integer(i32::MAX.into()))
        .unwrap();
    assert_eq!(oracle.recalibrate(), Err(EvaluationError::IntegerOverflow));
    assert_eq!(oracle.state("p"), Ok(&after));
    let error = lower_algorithm_block(&package, binary64()).unwrap_err();
    assert_eq!(error.code(), EL007_UNSUPPORTED_ALGORITHM_CODE);
    assert!(
        error.to_string().contains("synthetic initializer seed"),
        "{error}"
    );
    assert_eq!(
        error.source_span(),
        package
            .block()
            .initialize_dependent_parameters
            .statements
            .last()
            .map(|s| s.span)
    );
}

#[test]
fn non_atomic_initializer_cannot_publish_an_untaken_assignment_before_overflow() {
    use rumoca_eval_galec::Value::Integer;
    reject_exposed_seed(
        recalibration(&[], vec![guarded_initializer(increment())]),
        Integer(3),
        Integer(3),
    );

    let safe = recalibration(&[], vec![guarded_initializer(Expression::Integer(4))]);
    lower_algorithm_block(&package(safe), binary64()).expect("both arms complete without a fault");
}

#[test]
fn non_atomic_initializer_cannot_publish_untouched_elements_before_overflow() {
    use rumoca_eval_galec::Value::{Array, Integer};
    use rumoca_ir_galec::ast::ForLoop;
    let partial = plain(
        element("p", vec![Expression::Integer(1)]),
        Expression::Integer(3),
    );
    let looped = Spanned::dummy(Statement::for_loop(ForLoop::new(
        Some(n("j")),
        Expression::Integer(1),
        None,
        Expression::Integer(2),
        vec![partial.clone()],
    )));
    for write in [partial, looped] {
        let whole = plain(
            state("p"),
            Expression::Array(vec![increment(), Expression::Integer(9)]),
        );
        reject_exposed_seed(
            recalibration(&[2], vec![write, whole]),
            Array(vec![Integer(7), Integer(9)]),
            Array(vec![Integer(3), Integer(9)]),
        );
    }
}

#[test]
fn non_atomic_initializer_keeps_a_prior_whole_store_on_fault() {
    use rumoca_eval_solve::eval_algorithm_method;
    let block = recalibration(
        &[],
        vec![
            plain(state("p"), Expression::Integer(8)),
            guarded_initializer(increment()),
        ],
    );
    let solve = lower_algorithm_block(&package(block), binary64()).unwrap();
    let mut slots = initialized_constants(&solve);
    let kind = SolveBlockMethodKind::InitializeDependentParameters;
    eval_algorithm_method(
        &solve,
        SolveBlockMethodKind::InitializeTunableParameters,
        &mut slots,
    )
    .unwrap();
    eval_algorithm_method(&solve, kind, &mut slots).unwrap();
    assert_eq!(solve_bits(slots[2].as_ref()), Bits::Integer(3));
    slots[0] = Some(boolean(false));
    slots[1] = Some(int32(i32::MAX.into()));
    assert!(eval_algorithm_method(&solve, kind, &mut slots).is_err());
    assert_eq!(solve_bits(slots[2].as_ref()), Bits::Integer(8));
}
