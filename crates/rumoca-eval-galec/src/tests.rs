use rumoca_ir_galec::ast::{
    Block, Expression, InterfaceKind, InterfaceVariable, Name, Reference, ScalarType, Spanned,
    Statement, VariableDeclaration,
};
use rumoca_ir_galec::package::CheckedAlgorithmBlock;

use crate::{EvaluationError, Evaluator, IntegerDomain, Value};

fn declaration(kind: ScalarType, name: &str) -> VariableDeclaration {
    VariableDeclaration::scalar(kind, Name::ident(name))
}

fn interface(
    kind: InterfaceKind,
    scalar: ScalarType,
    name: &str,
    start: Option<Expression>,
) -> InterfaceVariable {
    InterfaceVariable {
        kind,
        decl: declaration(scalar, name),
        start,
    }
}

fn assignment(name: &str, value: Expression) -> Spanned<Statement> {
    Spanned::dummy(Statement::Assignment {
        target: Reference::state(Name::ident(name)),
        value,
    })
}

fn lifecycle_block(input_start: Option<Expression>) -> CheckedAlgorithmBlock {
    let mut block = Block::new(Name::ident("Lifecycle"));
    block.interface = vec![
        interface(InterfaceKind::Input, ScalarType::Real, "u", input_start),
        interface(InterfaceKind::Output, ScalarType::Real, "y", None),
    ];
    block.initialize_inputs.statements = vec![assignment(
        "u",
        block.interface[0]
            .start
            .clone()
            .unwrap_or(Expression::Real(0.0)),
    )];
    block.initialize_states_and_outputs.statements = vec![assignment("y", Expression::Real(2.0))];
    CheckedAlgorithmBlock::construct(block).expect("lifecycle fixture must be checked")
}

#[test]
fn created_block_rejects_state_reads_and_runtime_methods() {
    let block = lifecycle_block(Some(Expression::Real(1.0)));
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");

    assert!(matches!(
        evaluator.state("u"),
        Err(EvaluationError::Lifecycle {
            operation: "read state",
            state: "created",
        })
    ));
    assert!(matches!(
        evaluator.recalibrate(),
        Err(EvaluationError::Lifecycle {
            operation: "invoke Recalibrate",
            state: "created",
        })
    ));
    assert!(matches!(
        evaluator.do_step(),
        Err(EvaluationError::Lifecycle {
            operation: "invoke DoStep",
            state: "created",
        })
    ));
}

#[test]
fn startup_preserves_host_inputs_and_cannot_repeat() {
    let block = lifecycle_block(None);
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");

    evaluator
        .set_state("u", Value::Real(3.0))
        .expect("initialize control input");
    evaluator.startup().expect("first Startup succeeds");

    assert_eq!(evaluator.state("u"), Ok(&Value::Real(3.0)));
    assert_eq!(evaluator.state("y"), Ok(&Value::Real(2.0)));
    assert!(matches!(
        evaluator.startup(),
        Err(EvaluationError::Lifecycle {
            operation: "invoke Startup",
            state: "started",
        })
    ));
    evaluator.recalibrate().expect("Recalibrate after Startup");
    evaluator.do_step().expect("DoStep after Startup");
}

#[test]
fn declared_external_start_is_not_exposed_before_startup() {
    let block = lifecycle_block(Some(Expression::Real(4.0)));
    let mut evaluator =
        Evaluator::new(&block, IntegerDomain::signed_32()).expect("create evaluator");

    assert!(matches!(
        evaluator.state("u"),
        Err(EvaluationError::Lifecycle { .. })
    ));
    evaluator
        .startup()
        .expect("Startup uses declared input start");
    assert_eq!(evaluator.state("u"), Ok(&Value::Real(4.0)));
}

#[test]
fn startup_cannot_publish_partially_initialized_block_state() {
    let mut block = Block::new(Name::ident("IncompleteStartup"));
    block.interface = vec![
        interface(
            InterfaceKind::Input,
            ScalarType::Real,
            "u",
            Some(Expression::Real(1.0)),
        ),
        interface(InterfaceKind::Output, ScalarType::Real, "y", None),
    ];
    assert!(CheckedAlgorithmBlock::construct(block).is_err());
}

#[test]
fn tuning_requires_recalibration_before_sampling() {
    let mut block = Block::new(Name::ident("Tuning"));
    block.interface = vec![
        interface(
            InterfaceKind::Input,
            ScalarType::Real,
            "u",
            Some(Expression::Real(3.0)),
        ),
        interface(
            InterfaceKind::Output,
            ScalarType::Real,
            "y",
            Some(Expression::Real(0.0)),
        ),
        interface(
            InterfaceKind::TunableParameter,
            ScalarType::Real,
            "p",
            Some(Expression::Real(2.0)),
        ),
    ];
    block.initialize_from_starts();
    block.do_step.statements = vec![assignment(
        "y",
        Expression::Ref(Reference::state(Name::ident("p"))),
    )];
    let block = CheckedAlgorithmBlock::construct(block).unwrap();
    let mut eval = Evaluator::new(&block, IntegerDomain::signed_32()).unwrap();
    assert!(eval.initialize_inputs().is_err());
    eval.initialize_constants().unwrap();
    assert!(eval.initialize_dependent_parameters().is_err());
    eval.initialize_tunable_parameters().unwrap();
    eval.initialize_dependent_parameters().unwrap();
    assert!(eval.initialize_states_and_outputs().is_err());
    eval.initialize_inputs().unwrap();
    eval.initialize_states_and_outputs().unwrap();
    eval.do_step().unwrap();
    assert_eq!(eval.state("y"), Ok(&Value::Real(2.0)));
    eval.set_state("p", Value::Real(4.0)).unwrap();
    assert!(eval.do_step().is_err());
    eval.initialize_dependent_parameters().unwrap();
    eval.do_step().unwrap();
    assert_eq!(eval.state("y"), Ok(&Value::Real(4.0)));
}

#[test]
fn caught_signal_skips_fallback_with_observable_nan() {
    use rumoca_ir_galec::ast::{
        BinaryOp, Condition, FunctionCall, Identifier, IfBranch, IfStatement, PredefinedSignal,
        SignalCheck,
    };
    let mut block = Block::new(Name::ident("Fallback"));
    block.do_step.signals = vec![PredefinedSignal::Nan];
    block.do_step.statements = vec![
        Spanned::dummy(Statement::Signal(vec![Identifier::new("INVALID_ARGUMENT")])),
        Spanned::dummy(Statement::If(IfStatement::new(
            vec![IfBranch {
                condition: Condition::SignalCheck(SignalCheck {
                    closure: None,
                    test: None,
                    fallback: Some(Expression::binary(
                        BinaryOp::Gt,
                        Expression::Call(FunctionCall {
                            function: Name::ident("nan"),
                            arguments: vec![],
                        }),
                        Expression::Real(0.0),
                    )),
                }),
                body: vec![],
                span: rumoca_core::Span::DUMMY,
            }],
            None,
        ))),
    ];
    let checked = CheckedAlgorithmBlock::construct(block).expect("checked signal test");
    let mut evaluator = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
    evaluator.startup().unwrap();
    evaluator.do_step().unwrap();
    assert!(evaluator.active_signals().is_empty());
}

#[test]
fn startup_stops_and_preserves_the_first_initializer_signal() {
    use rumoca_ir_galec::ast::{BlockMethodKind as Method, Identifier, PredefinedSignal};
    for kind in Method::ALL.into_iter().take(5) {
        let mut block = lifecycle_block(None).block().clone();
        let method = block.method_mut(kind);
        method.signals.push(PredefinedSignal::InvalidArgument);
        method
            .statements
            .push(Spanned::dummy(Statement::Signal(vec![Identifier::new(
                "INVALID_ARGUMENT",
            )])));
        let checked = CheckedAlgorithmBlock::construct(block).unwrap();
        let mut eval = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
        assert_eq!(
            eval.startup(),
            Err(EvaluationError::InitializationSignals {
                method: kind.name(),
                signals: vec!["INVALID_ARGUMENT".into()]
            })
        );
        assert!(eval.active_signals().contains("INVALID_ARGUMENT"));
        assert!(eval.do_step().is_err());
        assert!(eval.state("y").is_err());
    }
}

#[test]
fn only_satisfied_fallback_clears_its_static_test_set() {
    use rumoca_ir_galec::ast::{
        Condition, Direction, FunctionCall, FunctionKind, Identifier, IfBranch, IfStatement,
        Parameter, PredefinedSignal, SignalCheck, SignalTest, UserFunction,
    };
    let branch = |condition, body| {
        Spanned::dummy(Statement::If(IfStatement::new(
            vec![IfBranch {
                condition,
                body,
                span: rumoca_core::Span::DUMMY,
            }],
            None,
        )))
    };
    for success in [false, true] {
        let nan = Identifier::new("NAN");
        let overflow = Identifier::new("OVERFLOW");
        for test in [
            None,
            Some(SignalTest {
                negated: false,
                signals: vec![nan.clone()],
            }),
            Some(SignalTest {
                negated: true,
                signals: vec![overflow.clone()],
            }),
        ] {
            let mut block = Block::new(Name::ident("FallbackEffects"));
            let raised = vec![nan.clone(), overflow.clone()];
            block.protected_functions.push(UserFunction {
                kind: FunctionKind::Stateless,
                name: Name::ident("probe"),
                signals: raised.clone(),
                parameters: vec![Parameter {
                    direction: Direction::Output,
                    decl: declaration(ScalarType::Boolean, "result"),
                }],
                locals: vec![],
                statements: vec![
                    Spanned::dummy(Statement::Signal(raised)),
                    Spanned::dummy(Statement::Assignment {
                        target: Reference::local(Name::ident("result")),
                        value: Expression::Bool(success),
                    }),
                ],
                span: rumoca_core::Span::DUMMY,
            });
            block.do_step.signals = vec![PredefinedSignal::Nan, PredefinedSignal::Overflow];
            block.do_step.statements = vec![
                // NAN is reachable before the test but clear at runtime.
                branch(
                    Condition::Expression(Expression::Bool(false)),
                    vec![Spanned::dummy(Statement::Signal(vec![nan.clone()]))],
                ),
                branch(
                    Condition::SignalCheck(SignalCheck {
                        closure: None,
                        test,
                        fallback: Some(Expression::Call(FunctionCall {
                            function: Name::ident("probe"),
                            arguments: vec![],
                        })),
                    }),
                    vec![],
                ),
            ];
            let checked = CheckedAlgorithmBlock::construct(block.clone()).unwrap();
            assert_eq!(checked.block(), &block);
            let mut eval = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
            eval.startup().unwrap();
            eval.do_step().unwrap();
            assert_eq!(eval.active_signals().contains("NAN"), !success);
            assert!(eval.active_signals().contains("OVERFLOW"));
        }
    }
}

#[test]
fn implicit_step_follows_the_inclusive_bounds() {
    use rumoca_ir_galec::ast::{BinaryOp, ForLoop};
    for (start, stop, expected) in [(3, 1, 321), (2, 2, 2), (1, 3, 123)] {
        let mut block = Block::new(Name::ident("LoopOrder"));
        block.interface = vec![interface(
            InterfaceKind::Output,
            ScalarType::Integer,
            "y",
            None,
        )];
        block.initialize_states_and_outputs.statements =
            vec![assignment("y", Expression::Integer(0))];
        let prefix = Expression::binary(
            BinaryOp::Mul,
            Expression::Ref(Reference::state(Name::ident("y"))),
            Expression::Integer(10),
        );
        let digit = Expression::Ref(Reference::local(Name::ident("i")));
        block.do_step.statements = vec![Spanned::dummy(Statement::for_loop(ForLoop::new(
            Some(Name::ident("i")),
            Expression::Integer(start),
            None,
            Expression::Integer(stop),
            vec![assignment(
                "y",
                Expression::binary(BinaryOp::Add, prefix, digit),
            )],
        )))];
        let checked = CheckedAlgorithmBlock::construct(block).unwrap();
        let mut evaluator = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
        evaluator.startup().unwrap();
        evaluator.do_step().unwrap();
        assert_eq!(evaluator.state("y"), Ok(&Value::Integer(expected)));
    }
}

#[test]
fn limit_bounds_failure_does_not_remove_the_state_slot() {
    use rumoca_ir_galec::ast::{BinaryOp, Dimension, LimitTarget, RefPart};
    let mut block = Block::new(Name::ident("LimitBounds"));
    let mut y = interface(InterfaceKind::Output, ScalarType::Real, "y", None);
    y.decl
        .dimensions
        .push(Dimension::Expr(Expression::Integer(1)));
    block.interface.push(y);
    block.initialize_states_and_outputs.statements = vec![assignment(
        "y",
        Expression::Array(vec![Expression::Real(7.0)]),
    )];
    let mut part = RefPart::plain(Name::ident("y"));
    part.subscripts.push(Expression::binary(
        BinaryOp::Add,
        Expression::Integer(1),
        Expression::Integer(1),
    ));
    block.do_step.statements = vec![Spanned::dummy(Statement::Limit(vec![
        LimitTarget::Reference(Reference::State(vec![part])),
    ]))];
    let checked = CheckedAlgorithmBlock::construct(block).unwrap();
    let mut evaluator = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
    evaluator.startup().unwrap();
    for _ in 0..2 {
        assert!(matches!(
            evaluator.do_step(),
            Err(EvaluationError::Bounds {
                index: 2,
                length: 1
            })
        ));
        assert_eq!(
            evaluator.state("y"),
            Ok(&Value::Array(vec![Value::Real(7.0)]))
        );
    }
}

#[test]
fn quoted_helper_is_not_dispatched_as_a_builtin() {
    use rumoca_ir_galec::ast::{Direction, FunctionCall, FunctionKind, Parameter, UserFunction};
    let mut block = Block::new(Name::ident("Quoted"));
    block.interface = vec![interface(
        InterfaceKind::Output,
        ScalarType::Real,
        "y",
        None,
    )];
    block.initialize_states_and_outputs.statements = vec![assignment("y", Expression::Real(0.0))];
    let parameter = |direction, name| Parameter {
        direction,
        decl: declaration(ScalarType::Real, name),
    };
    let name = Name::quoted("rmax");
    block.protected_functions.push(UserFunction {
        name: name.clone(),
        kind: FunctionKind::Stateless,
        signals: vec![],
        parameters: vec![
            parameter(Direction::Input, "a"),
            parameter(Direction::Input, "b"),
            parameter(Direction::Output, "r"),
        ],
        locals: vec![],
        statements: vec![Spanned::dummy(Statement::Assignment {
            target: Reference::local(Name::ident("r")),
            value: Expression::Ref(Reference::local(Name::ident("a"))),
        })],
        span: name.span(),
    });
    block.do_step.statements = vec![assignment(
        "y",
        Expression::Call(FunctionCall {
            function: name,
            arguments: vec![Expression::Real(1.0), Expression::Real(2.0)],
        }),
    )];
    let checked = CheckedAlgorithmBlock::construct(block).unwrap();
    let mut evaluator = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
    evaluator.startup().unwrap();
    evaluator.do_step().unwrap();
    assert_eq!(evaluator.state("y"), Ok(&Value::Real(1.0)));
}
