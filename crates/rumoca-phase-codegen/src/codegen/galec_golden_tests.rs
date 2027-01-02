//! Golden `.alg` template tests: an independently authored fixed-sample
//! discrete PID-shaped block, a 2D-array/for-loop block proving
//! array-nativeness (GAL-026), and a signal-machinery block (GAL-018).
//! All fixtures are original constructions — no standard text reproduced.

use rumoca_core::Span;
use rumoca_ir_galec::ast::{
    BinaryOp, Block, BlockMethod, Condition, Dimension, Direction, Expression, ForLoop,
    FunctionCall, FunctionKind, Identifier, IfBranch, IfExpression, IfStatement, InterfaceKind,
    InterfaceVariable, LimitTarget, Name, Parameter, PredefinedSignal, ProtectedEntity,
    ProtectedKind, RangeAttributes, RefPart, Reference, ScalarType, SignalCheck, SignalTest,
    Spanned, Statement, UserFunction, VariableDeclaration,
};
use rumoca_ir_galec::package::CheckedAlgorithmBlock;

fn render_block(block: &Block) -> Result<String, String> {
    let checked =
        CheckedAlgorithmBlock::construct(block.clone()).map_err(|error| error.to_string())?;
    let template = crate::templates::builtin_template_source("galec", "model.alg.jinja")
        .ok_or_else(|| "missing built-in GALEC template".to_owned())?;
    crate::render_checked_algorithm_block_template_with_artifact(
        &checked,
        &(),
        template,
        block.name.lexeme(),
    )
    .map_err(|error| error.to_string())
}

fn n(name: &str) -> Name {
    Name::ident(name)
}

fn id(name: &str) -> Identifier {
    Identifier::new(name)
}

fn real_decl(name: Name) -> VariableDeclaration {
    VariableDeclaration::scalar(ScalarType::Real, name)
}

fn ranged(mut decl: VariableDeclaration, min: f64, max: f64) -> VariableDeclaration {
    decl.range = RangeAttributes {
        min: Some(Expression::Real(min)),
        max: Some(Expression::Real(max)),
    };
    decl
}

fn dims(mut decl: VariableDeclaration, sizes: &[i64]) -> VariableDeclaration {
    decl.dimensions = sizes
        .iter()
        .map(|s| Dimension::Expr(Expression::Integer(*s)))
        .collect();
    decl
}

fn interface(
    kind: InterfaceKind,
    decl: VariableDeclaration,
    start: Option<Expression>,
) -> InterfaceVariable {
    InterfaceVariable { kind, decl, start }
}

fn entity(
    kind: ProtectedKind,
    decl: VariableDeclaration,
    start: Option<Expression>,
) -> ProtectedEntity {
    ProtectedEntity { kind, decl, start }
}

fn state(name: &str) -> Reference {
    Reference::state(n(name))
}

fn stateq(content: &str) -> Reference {
    Reference::state(Name::quoted(content))
}

fn state_idx(name: &str, subscripts: Vec<Expression>) -> Reference {
    Reference::State(vec![RefPart {
        name: n(name),
        subscripts,
        span: Span::DUMMY,
    }])
}

fn local(name: &str) -> Reference {
    Reference::local(n(name))
}

fn local_idx(name: &str, index: i64) -> Reference {
    Reference::Local(RefPart {
        name: n(name),
        subscripts: vec![Expression::Integer(index)],
        span: Span::DUMMY,
    })
}

fn sref(name: &str) -> Expression {
    Expression::Ref(state(name))
}

fn lref(name: &str) -> Expression {
    Expression::Ref(local(name))
}

fn r(value: f64) -> Expression {
    Expression::Real(value)
}

fn bin(op: BinaryOp, lhs: Expression, rhs: Expression) -> Expression {
    Expression::binary(op, lhs, rhs)
}

fn assign(target: Reference, value: Expression) -> Spanned<Statement> {
    Spanned::dummy(Statement::Assignment { target, value })
}

fn call(function: &str, arguments: Vec<Expression>) -> FunctionCall {
    FunctionCall {
        function: n(function),
        arguments,
    }
}

fn rate_controller_interface() -> Vec<InterfaceVariable> {
    vec![
        interface(
            InterfaceKind::Input,
            ranged(real_decl(n("speedSetpoint")), -500.0, 500.0),
            None,
        ),
        interface(
            InterfaceKind::Input,
            ranged(real_decl(n("speedMeasured")), -500.0, 500.0),
            None,
        ),
        interface(
            InterfaceKind::Output,
            ranged(real_decl(n("drive")), -50.0, 50.0),
            Some(r(0.0)),
        ),
        interface(
            InterfaceKind::TunableParameter,
            ranged(real_decl(n("gain")), 0.0, 100.0),
            Some(r(2.5)),
        ),
        interface(
            InterfaceKind::TunableParameter,
            ranged(real_decl(n("integralTime")), 0.000_001, 1000.0),
            Some(r(0.5)),
        ),
        interface(
            InterfaceKind::TunableParameter,
            ranged(real_decl(n("derivativeTime")), 0.0, 10.0),
            Some(r(0.01)),
        ),
        interface(
            InterfaceKind::TunableParameter,
            ranged(real_decl(n("period")), 0.000_001, 1.0),
            Some(r(0.005)),
        ),
    ]
}

fn rate_controller_protected() -> Vec<ProtectedEntity> {
    vec![
        entity(
            ProtectedKind::DependentParameter,
            real_decl(n("integralGain")),
            None,
        ),
        entity(
            ProtectedKind::State,
            ranged(real_decl(n("integralState")), -100.0, 100.0),
            Some(r(0.0)),
        ),
        entity(
            ProtectedKind::State,
            real_decl(Name::quoted("previous(trackingError)")),
            Some(r(0.0)),
        ),
        entity(
            ProtectedKind::State,
            VariableDeclaration::scalar(ScalarType::Boolean, n("firstTick")),
            Some(Expression::Bool(true)),
        ),
    ]
}

/// Recompute after setting tunables.
fn dependent_gain_update() -> Spanned<Statement> {
    assign(
        state("integralGain"),
        bin(BinaryOp::Div, sref("gain"), sref("integralTime")),
    )
}

fn rate_controller_initial_states() -> BlockMethod {
    BlockMethod {
        statements: vec![
            assign(state("integralState"), r(0.0)),
            assign(stateq("previous(trackingError)"), r(0.0)),
            assign(state("firstTick"), Expression::Bool(true)),
            assign(state("drive"), r(0.0)),
        ],
        ..Default::default()
    }
}

fn rate_controller_do_step() -> BlockMethod {
    let first_tick_branch = IfBranch {
        condition: Condition::Expression(sref("firstTick")),
        body: vec![
            assign(state("firstTick"), Expression::Bool(false)),
            assign(local("derivativeEstimate"), r(0.0)),
        ],
        span: Span::DUMMY,
    };
    let error_delta = bin(
        BinaryOp::Sub,
        lref("trackingError"),
        Expression::Ref(stateq("previous(trackingError)")),
    );
    let integrate = vec![
        assign(
            local("derivativeEstimate"),
            bin(
                BinaryOp::Div,
                Expression::Paren(Box::new(error_delta)),
                sref("period"),
            ),
        ),
        assign(
            state("integralState"),
            bin(
                BinaryOp::Add,
                sref("integralState"),
                bin(
                    BinaryOp::Mul,
                    bin(BinaryOp::Mul, sref("integralGain"), lref("trackingError")),
                    sref("period"),
                ),
            ),
        ),
    ];
    let limiter = Expression::If(IfExpression::new(
        vec![
            (bin(BinaryOp::Gt, lref("unboundedDrive"), r(50.0)), r(50.0)),
            (
                bin(BinaryOp::Lt, lref("unboundedDrive"), r(-50.0)),
                r(-50.0),
            ),
        ],
        lref("unboundedDrive"),
    ));
    BlockMethod {
        signals: vec![PredefinedSignal::Nan],
        locals: vec![
            real_decl(n("trackingError")),
            real_decl(n("derivativeEstimate")),
            real_decl(n("unboundedDrive")),
        ],
        statements: vec![
            assign(
                local("trackingError"),
                bin(BinaryOp::Sub, sref("speedSetpoint"), sref("speedMeasured")),
            ),
            Spanned::dummy(Statement::If(IfStatement::new(
                vec![first_tick_branch],
                Some(integrate),
            ))),
            Spanned::dummy(Statement::Limit(vec![LimitTarget::Reference(state(
                "integralState",
            ))])),
            assign(
                local("unboundedDrive"),
                bin(
                    BinaryOp::Add,
                    bin(
                        BinaryOp::Add,
                        bin(BinaryOp::Mul, sref("gain"), lref("trackingError")),
                        sref("integralState"),
                    ),
                    bin(
                        BinaryOp::Mul,
                        sref("derivativeTime"),
                        lref("derivativeEstimate"),
                    ),
                ),
            ),
            assign(state("drive"), limiter),
            // `'previous(x)'` state committed at the END of DoStep (trap T2).
            assign(stateq("previous(trackingError)"), lref("trackingError")),
        ],
        span: Span::DUMMY,
    }
}

fn rate_controller() -> Block {
    Block {
        interface: rate_controller_interface(),
        protected: rate_controller_protected(),
        initialize_tunable_parameters: BlockMethod {
            statements: vec![
                assign(state("gain"), r(2.5)),
                assign(state("integralTime"), r(0.5)),
                assign(state("derivativeTime"), r(0.01)),
                assign(state("period"), r(0.005)),
            ],
            ..Default::default()
        },
        initialize_inputs: BlockMethod {
            statements: vec![
                assign(state("speedSetpoint"), r(0.0)),
                assign(state("speedMeasured"), r(0.0)),
            ],
            ..Default::default()
        },
        initialize_states_and_outputs: rate_controller_initial_states(),
        initialize_dependent_parameters: BlockMethod {
            statements: vec![dependent_gain_update()],
            ..Default::default()
        },
        do_step: rate_controller_do_step(),
        ..Block::new(n("RateController"))
    }
}

const RATE_CONTROLLER_ALG: &str = "block RateController
    input Real speedSetpoint(min = -5.0e+2, max = 5.0e+2);
    input Real speedMeasured(min = -5.0e+2, max = 5.0e+2);
    output Real drive(min = -5.0e+1, max = 5.0e+1);
    parameter Real gain(min = 0.0, max = 1.0e+2);
    parameter Real integralTime(min = 1.0e-6, max = 1.0e+3);
    parameter Real derivativeTime(min = 0.0, max = 1.0e+1);
    parameter Real period(min = 1.0e-6, max = 1.0);
protected
    parameter Real integralGain;
    Real integralState(min = -1.0e+2, max = 1.0e+2);
    Real 'previous(trackingError)';
    Boolean firstTick;
public
    function InitializeConstants
    protected
    algorithm
    end InitializeConstants;
    function InitializeTunableParameters
    protected
    algorithm
        block.gain := 2.5;
        block.integralTime := 5.0e-1;
        block.derivativeTime := 1.0e-2;
        block.period := 5.0e-3;
    end InitializeTunableParameters;
    function InitializeDependentParameters
    protected
    algorithm
        block.integralGain := block.gain / block.integralTime;
    end InitializeDependentParameters;
    function InitializeInputs
    protected
    algorithm
        block.speedSetpoint := 0.0;
        block.speedMeasured := 0.0;
    end InitializeInputs;
    function InitializeStatesAndOutputs
    protected
    algorithm
        block.integralState := 0.0;
        block.'previous(trackingError)' := 0.0;
        block.firstTick := true;
        block.drive := 0.0;
    end InitializeStatesAndOutputs;
    function DoStep
        signals NAN;
    protected
        Real trackingError;
        Real derivativeEstimate;
        Real unboundedDrive;
    algorithm
        trackingError := block.speedSetpoint - block.speedMeasured;
        if block.firstTick then
            block.firstTick := false;
            derivativeEstimate := 0.0;
        else
            derivativeEstimate := (trackingError - block.'previous(trackingError)') / block.period;
            block.integralState := block.integralState + (block.integralGain * trackingError * block.period);
        end if;
        limit block.integralState;
        unboundedDrive := (block.gain * trackingError) + block.integralState + (block.derivativeTime * derivativeEstimate);
        block.drive := (if unboundedDrive > 5.0e+1 then 5.0e+1 elseif unboundedDrive < (-5.0e+1) then -5.0e+1 else unboundedDrive);
        block.'previous(trackingError)' := trackingError;
    end DoStep;
end RateController;
";

#[test]
fn golden_pid_shaped_block() {
    let printed = render_block(&rate_controller()).expect("fixture must render");
    assert_eq!(printed, RATE_CONTROLLER_ALG);
}

#[test]
fn golden_pid_shaped_block_validates() {
    rumoca_ir_galec::validate(&rate_controller()).expect("golden PID fixture must validate");
}

fn matrix_initial_states() -> BlockMethod {
    let zero_row = || Expression::Array(vec![r(0.0), r(0.0), r(0.0)]);
    BlockMethod {
        statements: vec![
            assign(
                state("accumulator"),
                Expression::Array(vec![zero_row(), zero_row()]),
            ),
            assign(state("rowMean"), Expression::Array(vec![r(0.0), r(0.0)])),
        ],
        ..Default::default()
    }
}

fn matrix_do_step() -> BlockMethod {
    let size_dim = |d: i64| Expression::Size {
        array: state("accumulator"),
        dimension: Box::new(Expression::Integer(d)),
    };
    let ij = || vec![lref("i"), lref("j")];
    let inner = Spanned::dummy(Statement::for_loop(ForLoop::new(
        Some(n("j")),
        Expression::Integer(1),
        None,
        size_dim(2),
        vec![
            assign(
                state_idx("accumulator", ij()),
                Expression::Ref(state_idx("samples", ij())),
            ),
            assign(
                local("total"),
                bin(
                    BinaryOp::Add,
                    lref("total"),
                    Expression::Ref(state_idx("accumulator", ij())),
                ),
            ),
        ],
    )));
    let outer = Spanned::dummy(Statement::for_loop(ForLoop::new(
        Some(n("i")),
        Expression::Integer(1),
        None,
        size_dim(1),
        vec![
            assign(local("total"), r(0.0)),
            inner,
            assign(
                state_idx("rowMean", vec![lref("i")]),
                bin(BinaryOp::Div, lref("total"), r(3.0)),
            ),
        ],
    )));
    BlockMethod {
        locals: vec![real_decl(n("total"))],
        statements: vec![outer],
        ..Default::default()
    }
}

fn matrix_averager() -> Block {
    Block {
        interface: vec![
            interface(
                InterfaceKind::Input,
                ranged(dims(real_decl(n("samples")), &[2, 3]), -1000.0, 1000.0),
                None,
            ),
            interface(
                InterfaceKind::Output,
                dims(real_decl(n("rowMean")), &[2]),
                Some(Expression::Array(vec![r(0.0), r(0.0)])),
            ),
            interface(
                InterfaceKind::TunableParameter,
                ranged(real_decl(n("period")), 0.001, 1.0),
                Some(r(0.01)),
            ),
        ],
        protected: vec![entity(
            ProtectedKind::State,
            dims(real_decl(n("accumulator")), &[2, 3]),
            None,
        )],
        initialize_inputs: BlockMethod {
            statements: vec![assign(
                state("samples"),
                Expression::Array(vec![Expression::Array(vec![r(0.0); 3]); 2]),
            )],
            ..Default::default()
        },
        initialize_tunable_parameters: BlockMethod {
            statements: vec![assign(state("period"), r(0.01))],
            ..Default::default()
        },
        initialize_states_and_outputs: matrix_initial_states(),
        do_step: matrix_do_step(),
        ..Block::new(n("MatrixAverager"))
    }
}

const MATRIX_AVERAGER_ALG: &str = "block MatrixAverager
    input Real samples[2, 3](min = -1.0e+3, max = 1.0e+3);
    output Real rowMean[2];
    parameter Real period(min = 1.0e-3, max = 1.0);
protected
    Real accumulator[2, 3];
public
    function InitializeConstants
    protected
    algorithm
    end InitializeConstants;
    function InitializeTunableParameters
    protected
    algorithm
        block.period := 1.0e-2;
    end InitializeTunableParameters;
    function InitializeDependentParameters
    protected
    algorithm
    end InitializeDependentParameters;
    function InitializeInputs
    protected
    algorithm
        block.samples := {{0.0, 0.0, 0.0}, {0.0, 0.0, 0.0}};
    end InitializeInputs;
    function InitializeStatesAndOutputs
    protected
    algorithm
        block.accumulator := {{0.0, 0.0, 0.0}, {0.0, 0.0, 0.0}};
        block.rowMean := {0.0, 0.0};
    end InitializeStatesAndOutputs;
    function DoStep
    protected
        Real total;
    algorithm
        for i in 1:size(block.accumulator, 1) loop
            total := 0.0;
            for j in 1:size(block.accumulator, 2) loop
                block.accumulator[i, j] := block.samples[i, j];
                total := total + block.accumulator[i, j];
            end for;
            block.rowMean[i] := total / 3.0;
        end for;
    end DoStep;
end MatrixAverager;
";

#[test]
fn golden_array_native_block() {
    let printed = render_block(&matrix_averager()).expect("fixture must render");
    assert_eq!(printed, MATRIX_AVERAGER_ALG);
}

#[test]
fn golden_array_native_block_validates() {
    rumoca_ir_galec::validate(&matrix_averager()).expect("array-native fixture must validate");
}

fn classify_function() -> UserFunction {
    UserFunction {
        kind: FunctionKind::Stateless,
        name: n("classify"),
        signals: vec![id("sensorFault"), id("NAN")],
        parameters: vec![
            Parameter {
                direction: Direction::Input,
                decl: real_decl(n("v")),
            },
            Parameter {
                direction: Direction::Output,
                decl: VariableDeclaration::scalar(ScalarType::Boolean, n("ok")),
            },
        ],
        locals: vec![],
        statements: vec![Spanned::dummy(Statement::If(IfStatement::new(
            vec![IfBranch {
                condition: Condition::Expression(bin(
                    BinaryOp::Gt,
                    Expression::Call(call("absolute", vec![lref("v")])),
                    r(99.0),
                )),
                body: vec![
                    Spanned::dummy(Statement::Signal(vec![id("sensorFault")])),
                    assign(local("ok"), Expression::Bool(false)),
                ],
                span: Span::DUMMY,
            }],
            Some(vec![assign(local("ok"), Expression::Bool(true))]),
        )))],
        span: Span::DUMMY,
    }
}

/// DoStep body with a coherent §3.2.5 signal dataflow: after the solves,
/// {sensorFault, SOLVE_LINEAR_EQUATIONS_FAILED} may be pending and a
/// conditional `signal NAN;` adds NAN; the guard's first branch catches the
/// two fault signals (leaving NAN), the `not in` branch catches NAN, the
/// unrestricted final check catches any remainder and deliberately
/// re-raises NAN so DoStep's declared escape set is exactly {NAN}.
fn signal_guard_statements() -> Vec<Spanned<Statement>> {
    let identity = Expression::Array(vec![
        Expression::Array(vec![r(2.0), r(0.0)]),
        Expression::Array(vec![r(0.0), r(4.0)]),
    ]);
    let nan_raise = IfStatement::new(
        vec![IfBranch {
            condition: Condition::Expression(Expression::Call(call(
                "isNan",
                vec![Expression::Ref(local_idx("solution", 1))],
            ))),
            body: vec![Spanned::dummy(Statement::Signal(vec![id("NAN")]))],
            span: Span::DUMMY,
        }],
        None,
    );
    let guard = IfStatement::new(
        vec![
            IfBranch {
                condition: Condition::SignalCheck(SignalCheck {
                    closure: Some(id("s")),
                    test: Some(SignalTest {
                        negated: false,
                        signals: vec![id("sensorFault"), id("SOLVE_LINEAR_EQUATIONS_FAILED")],
                    }),
                    fallback: Some(Expression::Not(Box::new(lref("ok")))),
                }),
                body: vec![assign(state("filtered"), r(0.0))],
                span: Span::DUMMY,
            },
            IfBranch {
                condition: Condition::SignalCheck(SignalCheck {
                    closure: None,
                    test: Some(SignalTest {
                        negated: true,
                        signals: vec![id("sensorFault")],
                    }),
                    fallback: None,
                }),
                body: vec![assign(
                    state("filtered"),
                    Expression::Ref(local_idx("solution", 1)),
                )],
                span: Span::DUMMY,
            },
        ],
        Some(vec![assign(
            state("filtered"),
            bin(
                BinaryOp::Div,
                Expression::Ref(local_idx("solution", 1)),
                r(2.0),
            ),
        )]),
    );
    let final_catch = IfStatement::new(
        vec![IfBranch {
            condition: Condition::SignalCheck(SignalCheck {
                closure: None,
                test: None,
                fallback: None,
            }),
            body: vec![
                assign(state("filtered"), r(0.0)),
                Spanned::dummy(Statement::Signal(vec![id("NAN")])),
            ],
            span: Span::DUMMY,
        }],
        None,
    );
    vec![
        assign(
            local("ok"),
            Expression::Call(call("classify", vec![sref("reading")])),
        ),
        assign(
            local("solution"),
            Expression::Call(call(
                "solveLinearEquations",
                vec![identity, Expression::Array(vec![sref("reading"), r(0.0)])],
            )),
        ),
        Spanned::dummy(Statement::If(nan_raise)),
        Spanned::dummy(Statement::If(guard)),
        Spanned::dummy(Statement::If(final_catch)),
    ]
}

fn signal_guard() -> Block {
    Block {
        interface: vec![
            interface(
                InterfaceKind::Input,
                ranged(real_decl(n("reading")), -100.0, 100.0),
                None,
            ),
            interface(
                InterfaceKind::Output,
                real_decl(n("filtered")),
                Some(r(0.0)),
            ),
        ],
        error_signals: vec![id("sensorFault")],
        protected_functions: vec![classify_function()],
        initialize_inputs: BlockMethod {
            statements: vec![assign(state("reading"), r(0.0))],
            ..Default::default()
        },
        initialize_states_and_outputs: BlockMethod {
            statements: vec![assign(state("filtered"), r(0.0))],
            ..Default::default()
        },
        do_step: BlockMethod {
            signals: vec![PredefinedSignal::Nan],
            locals: vec![
                VariableDeclaration::scalar(ScalarType::Boolean, n("ok")),
                dims(real_decl(n("solution")), &[2]),
            ],
            statements: signal_guard_statements(),
            span: Span::DUMMY,
        },
        ..Block::new(n("SignalGuard"))
    }
}

const SIGNAL_GUARD_ALG: &str = "block SignalGuard
    input Real reading(min = -1.0e+2, max = 1.0e+2);
    output Real filtered;
protected
    signal sensorFault;
    function classify
        signals sensorFault, NAN;
        input Real v;
        output Boolean ok;
    protected
    algorithm
        if absolute(v) > 9.9e+1 then
            signal sensorFault;
            ok := false;
        else
            ok := true;
        end if;
    end classify;
public
    function InitializeConstants
    protected
    algorithm
    end InitializeConstants;
    function InitializeTunableParameters
    protected
    algorithm
    end InitializeTunableParameters;
    function InitializeDependentParameters
    protected
    algorithm
    end InitializeDependentParameters;
    function InitializeInputs
    protected
    algorithm
        block.reading := 0.0;
    end InitializeInputs;
    function InitializeStatesAndOutputs
    protected
    algorithm
        block.filtered := 0.0;
    end InitializeStatesAndOutputs;
    function DoStep
        signals NAN;
    protected
        Boolean ok;
        Real solution[2];
    algorithm
        ok := classify(block.reading);
        solution := solveLinearEquations({{2.0, 0.0}, {0.0, 4.0}}, {block.reading, 0.0});
        if isNan(solution[1]) then
            signal NAN;
        end if;
        if signal s in sensorFault, SOLVE_LINEAR_EQUATIONS_FAILED or not (ok) then
            block.filtered := 0.0;
        elseif signal not in sensorFault then
            block.filtered := solution[1];
        else
            block.filtered := solution[1] / 2.0;
        end if;
        if signal then
            block.filtered := 0.0;
            signal NAN;
        end if;
    end DoStep;
end SignalGuard;
";

#[test]
fn golden_signal_machinery_block() {
    let printed = render_block(&signal_guard()).expect("fixture must render");
    assert_eq!(printed, SIGNAL_GUARD_ALG);
}

#[test]
fn golden_signal_machinery_block_validates() {
    rumoca_ir_galec::validate(&signal_guard()).expect("signal fixture must validate");
}

fn minimal_block(statements: Vec<Spanned<Statement>>) -> Block {
    let mut block = Block::new(n("Minimal"));
    block.do_step.statements = statements;
    block
}

#[test]
fn for_loop_with_step_prints_start_step_stop() {
    let mut block = minimal_block(vec![Spanned::dummy(Statement::for_loop(ForLoop::new(
        Some(n("k")),
        Expression::Integer(8),
        Some(Expression::Integer(-2)),
        Expression::Integer(2),
        vec![assign(local("k2"), lref("k"))],
    )))]);
    block.do_step.locals = vec![VariableDeclaration::scalar(ScalarType::Integer, n("k2"))];
    let printed = render_block(&block).expect("block must render");
    assert!(
        printed.contains("for k in 8:-2:2 loop"),
        "missing stepped loop head in:\n{printed}"
    );
}

#[test]
fn empty_limit_statement_is_a_stable_error() {
    let block = minimal_block(vec![Spanned::dummy(Statement::Limit(vec![]))]);
    let error = render_block(&block).expect_err("empty limit must fail");
    assert!(error.contains("[EG005]"), "{error}");
    let message = error;
    assert!(
        message.contains("block Minimal / method DoStep / statement 0"),
        "location path missing in: {message}"
    );
}

#[test]
fn empty_signal_statement_is_a_stable_error() {
    let block = minimal_block(vec![Spanned::dummy(Statement::Signal(vec![]))]);
    let error = render_block(&block).expect_err("empty signal must fail");
    assert!(error.contains("[EG004]"), "{error}");
}

#[test]
fn if_statement_without_branches_is_a_stable_error() {
    let block = minimal_block(vec![Spanned::dummy(Statement::If(IfStatement::new(
        vec![],
        None,
    )))]);
    let error = render_block(&block).expect_err("branchless if must fail");
    assert!(error.contains("[EG006]"), "{error}");
}

#[test]
fn empty_signal_test_list_is_a_stable_error() {
    let block = minimal_block(vec![Spanned::dummy(Statement::If(IfStatement::new(
        vec![IfBranch {
            condition: Condition::SignalCheck(SignalCheck {
                closure: None,
                test: Some(SignalTest {
                    negated: false,
                    signals: vec![],
                }),
                fallback: None,
            }),
            body: vec![],
            span: Span::DUMMY,
        }],
        None,
    )))]);
    let error = render_block(&block).expect_err("empty signal test list must fail");
    assert!(error.contains("[EG008]"), "{error}");
}

#[test]
fn beta_two_excludes_record_definitions() {
    let mut block = minimal_block(vec![]);
    block.compartments = vec![rumoca_ir_galec::ast::StateCompartment {
        name: n("Cfg"),
        entities: vec![
            entity(
                ProtectedKind::DependentParameter,
                real_decl(n("k")),
                Some(r(1.0)),
            ),
            entity(ProtectedKind::Constant, real_decl(n("c")), Some(r(2.0))),
            entity(ProtectedKind::State, real_decl(n("s")), Some(r(0.0))),
        ],
        span: Span::DUMMY,
    }];
    assert!(render_block(&block).unwrap_err().contains("EG043"));
}

#[test]
fn empty_dependent_parameter_initializer_is_still_emitted() {
    let block = minimal_block(vec![]);
    let printed = render_block(&block).expect("block must render");
    assert!(
        printed.contains("function InitializeDependentParameters\n    protected\n    algorithm\n    end InitializeDependentParameters;"),
        "empty InitializeDependentParameters missing in:\n{printed}"
    );
}
