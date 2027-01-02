//! WI-6 round-trip property suite (contract §5, §6, §7): the single place that
//! earns the SPEC_0034 GAL-021 "GALEC language conformance" rung by proving the
//! parser (`parse` / `parse_expression`) agrees with the checked Algorithm Code
//! MiniJinja template and with readable expression fixtures.
//!
//! Three properties are asserted here:
//!
//! * **Primary — text-level idempotence (§5.1):** for every checked block `a`,
//!   `template(parse(template(a))) == template(a)`. This is the property that
//!   unlocks the conformance rung. Asserted over all block fixtures.
//! * **Secondary — AST-level equality (§5.2):** `parse(template(a)) == a` on a
//!   *canonical generator* — ASTs with `start: None`, finite Reals, and only
//!   observable parentheses. Redundant `Paren` nodes are stripped to a fixpoint
//!   on both sides before comparison (the target template re-inserts grouping
//!   from precedence, so rendering is not injective in operand position). Run over
//!   F1–F11 and over the `rumoca-ir-galec` `tests/integration/validate.rs`-style canonical blocks
//!   (`minimal`, `estimator`).
//! * **Negative parse cases (§7.3):** each malformed / non-conformant input maps
//!   to a specific typed `GalecSyntaxError` variant carrying the stable code
//!   EG050–EG055.
//!
//! Every fixture is a Rust-built `ast::Block` / `ast::Expression` value produced
//! by our own in-tree builders (the same independently-authored style as the
//! checked construction and template golden fixtures).
//! No CC-BY-SA standard prose or examples are reproduced (GAL-023 / D10).

use rumoca_core::Span;
use rumoca_ir_galec::ast::{
    BinaryOp, Block, BlockMethod, Condition, Dimension, Direction, Expression, ForLoop,
    FunctionCall, FunctionKind, Identifier, IfBranch, IfExpression, IfStatement, InterfaceKind,
    InterfaceVariable, LimitTarget, Name, Parameter, PredefinedSignal, ProtectedEntity,
    ProtectedKind, RangeAttributes, RefPart, Reference, ScalarType, SignalCheck, SignalTest,
    Spanned, Statement, TypeRef, UserFunction, VariableDeclaration,
};
use rumoca_ir_galec::package::CheckedAlgorithmBlock;
use rumoca_phase_codegen::{render_checked_algorithm_block_template_with_artifact, templates};

use crate::GalecSyntaxError;
use crate::parse::{parse_block as parse, parse_expression};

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

fn int(value: i64) -> Expression {
    Expression::Integer(value)
}

fn bin(op: BinaryOp, lhs: Expression, rhs: Expression) -> Expression {
    Expression::binary(op, lhs, rhs)
}

fn assign(target: Reference, value: Expression) -> Spanned<Statement> {
    Spanned::dummy(Statement::Assignment { target, value })
}

fn fcall(function: &str, arguments: Vec<Expression>) -> FunctionCall {
    FunctionCall {
        function: n(function),
        arguments,
    }
}

fn ecall(function: &str, arguments: Vec<Expression>) -> Expression {
    Expression::Call(fcall(function, arguments))
}

fn in_real(name: &str) -> Parameter {
    Parameter {
        direction: Direction::Input,
        decl: real_decl(n(name)),
    }
}

fn out_real(name: &str) -> Parameter {
    Parameter {
        direction: Direction::Output,
        decl: real_decl(n(name)),
    }
}

fn render_block(block: &Block) -> Result<String, String> {
    let checked =
        CheckedAlgorithmBlock::construct(block.clone()).map_err(|error| error.to_string())?;
    let template = templates::builtin_template_source("galec", "model.alg.jinja")
        .ok_or_else(|| "missing built-in GALEC template".to_owned())?;
    render_checked_algorithm_block_template_with_artifact(
        &checked,
        &(),
        template,
        block.name.lexeme(),
    )
    .map_err(|error| error.to_string())
}

/// Primary property (§5.1): template(parse(template(b))) == template(b).
fn assert_block_text_stable(block: &Block) {
    let text = render_block(block).expect("fixture must render");
    let parsed = parse(&text, "roundtrip")
        .unwrap_or_else(|err| panic!("parse failed:\n{text}\nerror: {err}"));
    let rendered_again = render_block(&parsed).expect("reparsed block must render");
    assert_eq!(rendered_again, text, "render stability failed");
}

/// Secondary property (§5.2): `parse(template(b)) == b`, normalized —
/// manifest-bound `start` values (absent from `.alg` syntax) to `None`, and
/// redundant `Paren` nodes stripped (the target template re-inserts grouping
/// from precedence, so rendering is not injective in operand position).
fn assert_block_ast_stable(block: &Block) {
    let text = render_block(block).expect("fixture must render");
    let mut parsed = parse(&text, "roundtrip").expect("fixture must parse");
    normalize(&mut parsed);
    let mut expected = block.clone();
    normalize(&mut expected);
    assert_eq!(parsed, expected, "ast round-trip failed for:\n{text}");
}

/// Both properties over a single block fixture.
fn assert_block_round_trips(block: &Block) {
    assert_block_text_stable(block);
    assert_block_ast_stable(block);
}

fn reparse_expr(text: &str) -> Expression {
    parse_expression(text, "roundtrip")
        .unwrap_or_else(|err| panic!("parse failed for {text:?}: {err}"))
}

/// Parse readable GALEC expression text and compare its semantic tree.
fn assert_expr_parses_as(text: &str, expression: &Expression) {
    let mut reparsed = reparse_expr(text);
    norm_expr(&mut reparsed);
    let mut expected = expression.clone();
    norm_expr(&mut expected);
    assert_eq!(&reparsed, &expected, "ast round-trip failed for {text:?}");
}

/// Normalize a block to the canonical comparison form: drop every
/// manifest-bound `start`, strip all `Paren` wrappers (pure syntactic grouping
/// already carried by the `Binary` tree shape), and reset every node's source
/// span to [`Span::DUMMY`]. Spans are provenance, not structure: the parsed
/// side carries real `.alg` spans while the fixtures carry `DUMMY`, so they
/// must be canonicalized away before the structural `assert_eq!`.
fn normalize(block: &mut Block) {
    block.span = Span::DUMMY;
    norm_name(&mut block.name);
    for variable in &mut block.interface {
        variable.start = None;
        norm_decl(&mut variable.decl);
    }
    for entity in &mut block.protected {
        entity.start = None;
        norm_decl(&mut entity.decl);
    }
    for compartment in &mut block.compartments {
        compartment.span = Span::DUMMY;
        norm_name(&mut compartment.name);
        for entity in &mut compartment.entities {
            entity.start = None;
            norm_decl(&mut entity.decl);
        }
    }
    for function in block
        .protected_functions
        .iter_mut()
        .chain(block.public_functions.iter_mut())
    {
        function.span = Span::DUMMY;
        norm_name(&mut function.name);
        for parameter in &mut function.parameters {
            norm_decl(&mut parameter.decl);
        }
        norm_body(&mut function.locals, &mut function.statements);
    }
    for kind in rumoca_ir_galec::ast::BlockMethodKind::ALL {
        let method = block.method_mut(kind);
        method.span = Span::DUMMY;
        norm_body(&mut method.locals, &mut method.statements);
    }
}

/// Reset a [`Name`]'s span slot to [`Span::DUMMY`] in place.
fn norm_name(name: &mut Name) {
    match name {
        Name::Ident(_, span) | Name::Quoted(_, span) => *span = Span::DUMMY,
    }
}

fn norm_body(locals: &mut [VariableDeclaration], statements: &mut [Spanned<Statement>]) {
    for local in locals {
        norm_decl(local);
    }
    norm_stmts(statements);
}

/// Reset each statement's carrier span, then recurse into the statement node.
fn norm_stmts(statements: &mut [Spanned<Statement>]) {
    for statement in statements {
        statement.span = Span::DUMMY;
        norm_stmt(&mut statement.node);
    }
}

fn norm_decl(decl: &mut VariableDeclaration) {
    decl.span = Span::DUMMY;
    norm_name(&mut decl.name);
    if let TypeRef::Compartment(name) = &mut decl.ty {
        norm_name(name);
    }
    for dimension in &mut decl.dimensions {
        if let Dimension::Expr(e) = dimension {
            norm_expr(e);
        }
    }
    if let Some(min) = &mut decl.range.min {
        norm_expr(min);
    }
    if let Some(max) = &mut decl.range.max {
        norm_expr(max);
    }
}

fn norm_stmt(statement: &mut Statement) {
    match statement {
        Statement::Assignment { target, value } => {
            norm_ref(target);
            norm_expr(value);
        }
        Statement::MultiAssignment { targets, call } => {
            targets.iter_mut().for_each(norm_ref);
            norm_name(&mut call.function);
            call.arguments.iter_mut().for_each(norm_expr);
        }
        Statement::Call(call) => {
            norm_name(&mut call.function);
            call.arguments.iter_mut().for_each(norm_expr);
        }
        Statement::If(if_statement) => {
            for branch in &mut if_statement.branches {
                branch.span = Span::DUMMY;
                norm_condition(&mut branch.condition);
                norm_stmts(&mut branch.body);
            }
            if let Some(else_body) = &mut if_statement.else_body {
                norm_stmts(else_body);
            }
        }
        Statement::For(for_loop) => {
            if let Some(iterator) = &mut for_loop.iterator {
                norm_name(iterator);
            }
            norm_expr(&mut for_loop.start);
            if let Some(step) = &mut for_loop.step {
                norm_expr(step);
            }
            norm_expr(&mut for_loop.stop);
            norm_stmts(&mut for_loop.body);
        }
        Statement::Limit(targets) => {
            for target in targets {
                if let LimitTarget::Reference(reference) = target {
                    norm_ref(reference);
                }
            }
        }
        Statement::Signal(_) => {}
    }
}

fn norm_condition(condition: &mut Condition) {
    match condition {
        Condition::Expression(e) => norm_expr(e),
        Condition::SignalCheck(check) => {
            if let Some(fallback) = &mut check.fallback {
                norm_expr(fallback);
            }
        }
    }
}

fn norm_ref(reference: &mut Reference) {
    let parts = match reference {
        Reference::Local(part) => std::slice::from_mut(part),
        Reference::State(parts) => parts.as_mut_slice(),
    };
    for part in parts {
        part.span = Span::DUMMY;
        norm_name(&mut part.name);
        part.subscripts.iter_mut().for_each(norm_expr);
    }
}

fn norm_expr(expression: &mut Expression) {
    // Collapse `Paren(inner)` to a normalized `inner`, repeatedly.
    while let Expression::Paren(inner) = expression {
        *expression = std::mem::replace(inner.as_mut(), Expression::Bool(false));
    }
    match expression {
        Expression::Bool(_) | Expression::Integer(_) | Expression::Real(_) => {}
        Expression::Ref(reference) | Expression::Neg(reference) => norm_ref(reference),
        Expression::Size { array, dimension } => {
            norm_ref(array);
            norm_expr(dimension);
        }
        Expression::Call(call) => {
            norm_name(&mut call.function);
            call.arguments.iter_mut().for_each(norm_expr);
        }
        Expression::Paren(_) => unreachable!("Paren collapsed above"),
        Expression::If(if_expression) => {
            for (condition, value) in &mut if_expression.branches {
                norm_expr(condition);
                norm_expr(value);
            }
            norm_expr(&mut if_expression.else_value);
        }
        Expression::Array(elements) => elements.iter_mut().for_each(norm_expr),
        Expression::Not(inner) => norm_expr(inner),
        Expression::Binary { lhs, rhs, .. } => {
            norm_expr(lhs);
            norm_expr(rhs);
        }
    }
}

#[test]
fn cascade_levels_round_trip() {
    assert_expr_parses_as(
        "a or b or c",
        &bin(
            BinaryOp::Or,
            bin(BinaryOp::Or, lref("a"), lref("b")),
            lref("c"),
        ),
    );
    assert_expr_parses_as(
        "a and b and c",
        &bin(
            BinaryOp::And,
            bin(BinaryOp::And, lref("a"), lref("b")),
            lref("c"),
        ),
    );
    assert_expr_parses_as("a == b", &bin(BinaryOp::Eq, lref("a"), lref("b")));
    assert_expr_parses_as("a <> b", &bin(BinaryOp::Ne, lref("a"), lref("b")));
    assert_expr_parses_as("a < b", &bin(BinaryOp::Lt, lref("a"), lref("b")));
    assert_expr_parses_as("a >= b", &bin(BinaryOp::Ge, lref("a"), lref("b")));
    assert_expr_parses_as(
        "a - b + c",
        &bin(
            BinaryOp::Add,
            bin(BinaryOp::Sub, lref("a"), lref("b")),
            lref("c"),
        ),
    );
    assert_expr_parses_as(
        "a / b * c",
        &bin(
            BinaryOp::Mul,
            bin(BinaryOp::Div, lref("a"), lref("b")),
            lref("c"),
        ),
    );
    assert_expr_parses_as(
        "a ^ b ^ c",
        &bin(
            BinaryOp::Pow,
            lref("a"),
            bin(BinaryOp::Pow, lref("b"), lref("c")),
        ),
    );
}

#[test]
fn constants_round_trip() {
    assert_expr_parses_as("true", &Expression::Bool(true));
    assert_expr_parses_as("false", &Expression::Bool(false));
    assert_expr_parses_as("42", &Expression::Integer(42));
    assert_expr_parses_as("-7", &Expression::Integer(-7));
    assert_expr_parses_as("3.5", &Expression::Real(3.5));
    assert_expr_parses_as("-2.5", &Expression::Real(-2.5));
}

#[test]
fn references_round_trip() {
    assert_expr_parses_as("x", &lref("x"));
    assert_expr_parses_as("block.y", &sref("y"));
    assert_expr_parses_as("solution[1]", &Expression::Ref(local_idx("solution", 1)));
    assert_expr_parses_as(
        "block.shaft.gear[2]",
        &Expression::Ref(Reference::State(vec![
            RefPart::plain(n("shaft")),
            RefPart {
                name: n("gear"),
                subscripts: vec![int(2)],
                span: Span::DUMMY,
            },
        ])),
    );
}

fn minimal_do_step(do_step: BlockMethod) -> Block {
    Block {
        do_step,
        ..Block::new(n("Minimal"))
    }
}

#[test]
fn f1_scalar_assignment() {
    let block = minimal_do_step(BlockMethod {
        locals: vec![real_decl(n("k")), real_decl(n("e")), real_decl(n("x"))],
        statements: vec![
            assign(local("k"), r(2.0)),
            assign(local("e"), r(1.0)),
            assign(local("x"), bin(BinaryOp::Mul, lref("k"), lref("e"))),
        ],
        ..Default::default()
    });
    assert_block_round_trips(&block);
}

#[test]
fn f2_quoted_state_commit() {
    let previous = stateq("previous(trackingError)");
    let block = Block {
        protected: vec![entity(
            ProtectedKind::State,
            real_decl(Name::quoted("previous(trackingError)")),
            None,
        )],
        initialize_states_and_outputs: BlockMethod {
            statements: vec![assign(previous.clone(), r(0.0))],
            ..Default::default()
        },
        do_step: BlockMethod {
            locals: vec![real_decl(n("trackingError"))],
            statements: vec![
                assign(local("trackingError"), r(1.0)),
                assign(previous, lref("trackingError")),
            ],
            ..Default::default()
        },
        ..Block::new(n("Minimal"))
    };
    assert_block_round_trips(&block);
}

#[test]
fn f3_if_expression() {
    let limiter = Expression::If(IfExpression::new(
        vec![
            (bin(BinaryOp::Gt, lref("u"), r(50.0)), r(50.0)),
            (bin(BinaryOp::Lt, lref("u"), r(-50.0)), r(-50.0)),
        ],
        lref("u"),
    ));
    assert_expr_parses_as(
        "(if u > 5.0e+1 then 5.0e+1 elseif u < (-5.0e+1) then -5.0e+1 else u)",
        &limiter,
    );
}

#[test]
fn f4_builtin_calls() {
    assert_expr_parses_as("absolute(v)", &ecall("absolute", vec![lref("v")]));
    assert_expr_parses_as(
        "isNan(solution[1])",
        &ecall("isNan", vec![Expression::Ref(local_idx("solution", 1))]),
    );
    assert_expr_parses_as("sqrt(x)", &ecall("sqrt", vec![lref("x")]));
    assert_expr_parses_as("now()", &ecall("now", vec![]));
}

#[test]
fn f5_quoted_names() {
    // block.'shaft[2].gear'[1].w — inner [2] is literal lexeme text; outer [1]
    // and .w are structural.
    let nested = Expression::Ref(Reference::State(vec![
        RefPart {
            name: Name::quoted("shaft[2].gear"),
            subscripts: vec![int(1)],
            span: Span::DUMMY,
        },
        RefPart::plain(n("w")),
    ]));
    assert_expr_parses_as("block.'shaft[2].gear'[1].w", &nested);

    assert_expr_parses_as(
        "block.'previous(feedback.y)'",
        &Expression::Ref(Reference::state(Name::quoted("previous(feedback.y)"))),
    );
    assert_expr_parses_as(
        "'derivative(PID.I.x)'",
        &Expression::Ref(Reference::local(Name::quoted("derivative(PID.I.x)"))),
    );
}

#[test]
fn f6_matrix_assignment() {
    let zero_row = || Expression::Array(vec![r(0.0), r(0.0), r(0.0)]);
    let block = Block {
        protected: vec![entity(
            ProtectedKind::State,
            dims(real_decl(n("accumulator")), &[2, 3]),
            None,
        )],
        initialize_states_and_outputs: BlockMethod {
            statements: vec![assign(
                state("accumulator"),
                Expression::Array(vec![zero_row(), zero_row()]),
            )],
            ..Default::default()
        },
        ..Block::new(n("Matrix"))
    };
    assert_block_round_trips(&block);
}

fn dependent_gain_update() -> Spanned<Statement> {
    assign(
        state("integralGain"),
        bin(BinaryOp::Div, sref("gain"), sref("integralTime")),
    )
}

fn pid_do_step() -> BlockMethod {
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
            assign(stateq("previous(trackingError)"), lref("trackingError")),
        ],
        span: Span::DUMMY,
    }
}

fn pid_block() -> Block {
    Block {
        interface: vec![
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
        ],
        protected: vec![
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
        ],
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
        initialize_states_and_outputs: BlockMethod {
            statements: vec![
                assign(state("integralState"), r(0.0)),
                assign(stateq("previous(trackingError)"), r(0.0)),
                assign(state("firstTick"), Expression::Bool(true)),
                assign(state("drive"), r(0.0)),
            ],
            ..Default::default()
        },
        initialize_dependent_parameters: BlockMethod {
            statements: vec![dependent_gain_update()],
            ..Default::default()
        },
        do_step: pid_do_step(),
        ..Block::new(n("RateController"))
    }
}

#[test]
fn f7_pid_block() {
    assert_block_round_trips(&pid_block());
}

fn matrix_do_step() -> BlockMethod {
    let size_dim = |d: i64| Expression::Size {
        array: state("accumulator"),
        dimension: Box::new(Expression::Integer(d)),
    };
    let ij = || vec![lref("i"), lref("j")];
    let inner = Spanned::dummy(Statement::for_loop(ForLoop::new(
        Some(n("j")),
        int(1),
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
        int(1),
        Some(int(1)),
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
        ],
        initialize_inputs: BlockMethod {
            statements: vec![assign(
                state("samples"),
                Expression::Array(vec![Expression::Array(vec![r(0.0); 3]); 2]),
            )],
            ..Default::default()
        },
        protected: vec![entity(
            ProtectedKind::State,
            dims(real_decl(n("accumulator")), &[2, 3]),
            None,
        )],
        initialize_states_and_outputs: BlockMethod {
            statements: vec![
                assign(state("rowMean"), Expression::Array(vec![r(0.0); 2])),
                assign(
                    state("accumulator"),
                    Expression::Array(vec![
                        Expression::Array(vec![r(0.0), r(0.0), r(0.0)]),
                        Expression::Array(vec![r(0.0), r(0.0), r(0.0)]),
                    ]),
                ),
            ],
            ..Default::default()
        },
        do_step: matrix_do_step(),
        ..Block::new(n("MatrixAverager"))
    }
}

#[test]
fn f8_matrix_averager() {
    assert_block_round_trips(&matrix_averager());
}

fn classify_function() -> UserFunction {
    UserFunction {
        kind: FunctionKind::Stateless,
        name: n("classify"),
        signals: vec![id("sensorFault"), id("NAN")],
        parameters: vec![
            in_real("v"),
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
                    ecall("absolute", vec![lref("v")]),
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

fn signal_guard_statements() -> Vec<Spanned<Statement>> {
    let identity = Expression::Array(vec![
        Expression::Array(vec![r(2.0), r(0.0)]),
        Expression::Array(vec![r(0.0), r(4.0)]),
    ]);
    let nan_raise = IfStatement::new(
        vec![IfBranch {
            condition: Condition::Expression(ecall(
                "isNan",
                vec![Expression::Ref(local_idx("solution", 1))],
            )),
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
        assign(local("ok"), ecall("classify", vec![sref("reading")])),
        assign(
            local("solution"),
            Expression::Call(fcall(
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

#[test]
fn f9_signal_guard() {
    assert_block_round_trips(&signal_guard());
}

/// The lexer accepts each conformant spelling and yields the exact `f64`, which
/// then prints stably.
#[test]
fn f10_real_literals_accepted() {
    let accepted = [
        "1.0",
        "0.0",
        "-1.5",
        "3.14159",
        "5.0e-1",
        "1.0e+5",
        "2.5e-3",
        "1.23456e+12",
        "-7.25e-30",
        "1.0e-6",
    ];
    for text in accepted {
        let expected = text.parse::<f64>().expect("host f64 parse");
        assert_eq!(
            reparse_expr(text),
            Expression::Real(expected),
            "expected real accept: {text}"
        );
    }
}

/// A non-conformant spelling never parses as a single Real carrying its
/// host-parsed value (the lexer stops early or rejects).
#[test]
fn f10_real_literals_rejected() {
    let rejected = [
        "-0.0", "0.5", "10.0", "1.20", "1.0e+0", "1.0e-01", "1e5", "1.", "1.0e5", "01.0", "1.0E+5",
        "+1.0", "-.5", "1.0e+999", "1.0e-999",
    ];
    for text in rejected {
        let intended = Expression::Real(text.parse::<f64>().expect("host f64 parse"));
        assert_ne!(
            parse_expression(text, "roundtrip").ok(),
            Some(intended),
            "non-conformant real must not parse as its full value: {text}"
        );
    }
}

#[test]
fn f11_expression_micro_table() {
    assert_expr_parses_as("-b", &Expression::Neg(local("b")));

    assert_expr_parses_as(
        "(a ^ 2) * b",
        &bin(
            BinaryOp::Mul,
            bin(BinaryOp::Pow, lref("a"), int(2)),
            lref("b"),
        ),
    );

    assert_expr_parses_as(
        "(a or b) and c",
        &bin(
            BinaryOp::And,
            bin(BinaryOp::Or, lref("a"), lref("b")),
            lref("c"),
        ),
    );

    assert_expr_parses_as(
        "a + b + c",
        &bin(
            BinaryOp::Add,
            bin(BinaryOp::Add, lref("a"), lref("b")),
            lref("c"),
        ),
    );
    assert_expr_parses_as(
        "a + (b + c)",
        &bin(
            BinaryOp::Add,
            lref("a"),
            bin(BinaryOp::Add, lref("b"), lref("c")),
        ),
    );

    assert_expr_parses_as(
        "a ^ b ^ c",
        &bin(
            BinaryOp::Pow,
            lref("a"),
            bin(BinaryOp::Pow, lref("b"), lref("c")),
        ),
    );
    assert_expr_parses_as(
        "(a ^ b) ^ c",
        &bin(
            BinaryOp::Pow,
            bin(BinaryOp::Pow, lref("a"), lref("b")),
            lref("c"),
        ),
    );

    assert_expr_parses_as(
        "not (b1 or b2)",
        &Expression::Not(Box::new(bin(BinaryOp::Or, lref("b1"), lref("b2")))),
    );

    assert_expr_parses_as(
        "size(block.table, 1)",
        &Expression::Size {
            array: state("table"),
            dimension: Box::new(int(1)),
        },
    );
}

/// Smallest interesting valid block: one input, one output, empty methods.
fn canonical_minimal() -> Block {
    let mut block = Block::new(n("Minimal"));
    block.interface = vec![
        interface(InterfaceKind::Input, real_decl(n("u")), None),
        interface(InterfaceKind::Output, real_decl(n("y")), None),
    ];
    block.initialize_inputs.statements = vec![assign(state("u"), r(0.0))];
    block.initialize_states_and_outputs.statements = vec![assign(state("y"), r(0.0))];
    block
}

/// A stateless classifier reachable from `DoStep`, declaring + raising a signal.
fn canonical_classify() -> UserFunction {
    UserFunction {
        kind: FunctionKind::Stateless,
        name: n("classify"),
        signals: vec![id("probeFault"), id("NAN")],
        parameters: vec![in_real("v"), out_real("w")],
        locals: vec![],
        statements: vec![Spanned::dummy(Statement::If(IfStatement::new(
            vec![IfBranch {
                condition: Condition::Expression(bin(BinaryOp::Gt, lref("v"), r(100.0))),
                body: vec![
                    Spanned::dummy(Statement::Signal(vec![id("probeFault")])),
                    assign(local("w"), r(0.0)),
                ],
                span: Span::DUMMY,
            }],
            Some(vec![assign(local("w"), lref("v"))]),
        )))],
        span: Span::DUMMY,
    }
}

/// Full-featured canonical block: interface ordering, dependent parameter,
/// state, user signal, stateless + stateful user functions, and a catching
/// signal check.
fn canonical_estimator() -> Block {
    let mut block = Block::new(n("Estimator"));
    block.interface = vec![
        interface(InterfaceKind::Input, real_decl(n("u")), None),
        interface(InterfaceKind::Output, real_decl(n("y")), None),
        interface(InterfaceKind::TunableParameter, real_decl(n("gain")), None),
    ];
    block.protected = vec![
        entity(
            ProtectedKind::DependentParameter,
            real_decl(n("invGain")),
            None,
        ),
        entity(ProtectedKind::State, real_decl(n("total")), None),
    ];
    block.error_signals = vec![id("probeFault")];
    block.protected_functions = vec![canonical_classify()];
    block.initialize_inputs.statements = vec![assign(state("u"), r(0.0))];
    block.initialize_tunable_parameters.statements = vec![assign(state("gain"), r(2.0))];
    block.initialize_states_and_outputs.statements =
        vec![assign(state("total"), r(0.0)), assign(state("y"), r(0.0))];
    block.initialize_dependent_parameters.statements = vec![assign(
        state("invGain"),
        bin(BinaryOp::Div, r(1.0), sref("gain")),
    )];
    block.do_step.locals = vec![real_decl(n("w"))];
    block.do_step.statements = vec![
        assign(local("w"), ecall("classify", vec![sref("u")])),
        Spanned::dummy(Statement::If(IfStatement::new(
            vec![IfBranch {
                condition: Condition::SignalCheck(SignalCheck {
                    closure: None,
                    test: Some(SignalTest {
                        negated: false,
                        signals: vec![id("probeFault"), id("NAN")],
                    }),
                    fallback: None,
                }),
                body: vec![assign(local("w"), r(0.0))],
                span: Span::DUMMY,
            }],
            None,
        ))),
        assign(state("total"), bin(BinaryOp::Add, sref("total"), lref("w"))),
        assign(
            state("y"),
            bin(BinaryOp::Mul, sref("total"), sref("invGain")),
        ),
    ];
    block
}

#[test]
fn canonical_generator_minimal() {
    assert_block_round_trips(&canonical_minimal());
}

#[test]
fn canonical_generator_estimator() {
    assert_block_round_trips(&canonical_estimator());
}

/// A well-formed minimal block whose text the negative cases perturb.
const OK: &str = "block M
protected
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
end InitializeInputs;
function InitializeStatesAndOutputs
protected
algorithm
end InitializeStatesAndOutputs;
function DoStep
protected
algorithm
end DoStep;
end M;
";

fn err(source: &str) -> GalecSyntaxError {
    parse(source, "roundtrip").expect_err("input must be rejected")
}

/// The unperturbed reference block parses, and its diagnostics baseline is
/// green (guards against a stale `OK` template silently masking a case).
#[test]
fn negative_reference_block_parses() {
    parse(OK, "roundtrip").expect("reference block must parse");
}

/// EG050 — a `//` line comment is never legal GALEC (trap T7); it surfaces as a
/// normalized `Syntax` error, never a panic.
#[test]
fn eg050_line_comment_is_syntax_error() {
    let bad = OK.replace("algorithm\nend DoStep;", "algorithm\n// nope\nend DoStep;");
    let e = err(&bad);
    assert!(matches!(e, GalecSyntaxError::Syntax { .. }), "got {e:?}");
    assert!(e.to_string().contains("[EG050]"), "{e}");
}

/// EG050 — a non-T7 real spelling in a statement position is a syntax error.
#[test]
fn eg050_non_t7_real_is_syntax_error() {
    // `1e5` (no decimal point) is not a conformant real; as a bare expression
    // it fails to parse into a Real value.
    for bad in ["1e5", "1.", "1.0E+5", "+1.0"] {
        let e = parse_expression(bad, "roundtrip").expect_err("non-T7 real must be rejected");
        assert!(matches!(e, GalecSyntaxError::Syntax { .. }), "{bad}: {e:?}");
    }
}

/// EG051 — a `block`/`method` terminator name that does not match its header.
#[test]
fn eg051_terminator_mismatch() {
    let block_bad = OK.replace("end M;", "end Other;");
    let e = err(&block_bad);
    assert!(
        matches!(e, GalecSyntaxError::TerminatorMismatch { .. }),
        "block: {e:?}"
    );
    assert!(e.to_string().contains("[EG051]"), "{e}");

    let method_bad = OK.replace("end DoStep;", "end Wrong;");
    assert!(matches!(
        err(&method_bad),
        GalecSyntaxError::TerminatorMismatch { .. }
    ));
}

/// EG052 — a fixed block method that declares parameters (trap T1).
#[test]
fn eg052_method_has_parameters() {
    let bad = OK.replace(
        "function DoStep\nprotected\nalgorithm",
        "function DoStep\ninput Real x;\nprotected\nalgorithm",
    );
    let e = err(&bad);
    assert!(
        matches!(&e, GalecSyntaxError::MethodHasParameters { name } if name == "DoStep"),
        "got {e:?}"
    );
    assert!(e.to_string().contains("[EG052]"), "{e}");
}

/// EG053 — a block missing a mandatory method.
#[test]
fn eg053_missing_method() {
    let bad = OK.replace("function DoStep\nprotected\nalgorithm\nend DoStep;\n", "");
    let e = err(&bad);
    assert!(
        matches!(&e, GalecSyntaxError::MissingMethod { name } if name == "DoStep"),
        "got {e:?}"
    );
    assert!(e.to_string().contains("[EG053]"), "{e}");
}

/// EG054 — a duplicated block method.
#[test]
fn eg054_duplicate_method() {
    let bad = OK.replace(
        "function InitializeTunableParameters",
        "function InitializeConstants\nprotected\nalgorithm\nend InitializeConstants;\nfunction InitializeTunableParameters",
    );
    let e = err(&bad);
    assert!(
        matches!(&e, GalecSyntaxError::DuplicateMethod { name } if name == "InitializeConstants"),
        "got {e:?}"
    );
    assert!(e.to_string().contains("[EG054]"), "{e}");
}

/// EG055 — an unknown predefined signal in a method `signals` clause; a known
/// one (`NAN`) parses.
#[test]
fn eg055_unknown_predefined_signal() {
    let bad = OK.replace(
        "function DoStep\nprotected\nalgorithm",
        "function DoStep\nsignals BOGUS;\nprotected\nalgorithm",
    );
    let e = err(&bad);
    assert!(
        matches!(&e, GalecSyntaxError::UnknownPredefinedSignal { name } if name == "BOGUS"),
        "got {e:?}"
    );
    assert!(e.to_string().contains("[EG055]"), "{e}");

    let good = OK.replace(
        "function DoStep\nprotected\nalgorithm",
        "function DoStep\nsignals NAN;\nprotected\nalgorithm",
    );
    parse(&good, "roundtrip").expect("NAN is a predefined signal");
}

#[test]
fn beta_two_rejects_legacy_or_ambiguous_syntax() {
    for source in [
        OK.replace("function DoStep", "method DoStep"),
        OK.replace("InitializeConstants", "Startup"),
        OK.replace("function DoStep\nprotected", "function DoStep"),
        OK.replace("end DoStep;", "self.y := 1.0;\nend DoStep;"),
        OK.replace("end DoStep;", "x := a + b * c;\nend DoStep;"),
        OK.replace("end DoStep;", "x := -2 ^ 2;\nend DoStep;"),
        OK.replace("end DoStep;", "(x) := f();\nend DoStep;"),
    ] {
        assert!(parse(&source, "legacy").is_err(), "{source}");
    }
}

#[test]
fn arithmetic_dots_follow_operand_dimensions() {
    let source = |expr: &str| {
        OK.replace("function DoStep\nprotected\nalgorithm\n", &format!(
            "function DoStep\nprotected\nReal v[2];\nalgorithm\nv := {{1.0, 2.0}};\nv := {expr};\n"
        ))
    };
    for op in ["+", "-", "*", "/", "^"] {
        for expression in [
            format!("v .{op}. v"),
            format!("v .{op} 1.0"),
            format!("v[1] {op}. v"),
        ] {
            crate::parse(&source(&expression), "dots").expect("array dimensions agree");
        }
        for expression in [
            format!("v {op} v"),
            format!("v[1] .{op}. v"),
            format!("v .{op}. 1.0"),
        ] {
            assert!(parse(&source(&expression), "dots").is_err(), "{expression}");
        }
    }
    crate::parse(&source("-.v"), "dots").unwrap();
    assert!(parse(&source("-v"), "dots").is_err());
    crate::parse(&source("1.0 ^. v .^ 2.0"), "dots").unwrap();
    assert!(parse(&source("1.0 ^ v .^ 2.0"), "dots").is_err());
}

#[test]
fn forward_function_calls_and_block_arrays_require_dots() {
    let source = OK
        .replace("block M\n", "block M\noutput Real y[2];\n")
        .replace(
            "public\n",
            "function scaled
output Real result[2];
protected
algorithm
result := pair() .* 2.0;
end scaled;
function pair
output Real result[2];
protected
algorithm
result := {1.0, 2.0};
end pair;
public
",
        )
        .replace(
            "end InitializeStatesAndOutputs;",
            "block.y := scaled();
end InitializeStatesAndOutputs;",
        )
        .replace(
            "end DoStep;",
            "block.y := block.y .+. scaled();
end DoStep;",
        );
    crate::parse(&source, "forward").expect("forward array result and block reference");
    for invalid in [
        source.replace("pair() .*", "pair() *"),
        source.replace("block.y .+.", "block.y +."),
        source.replace(".+. scaled()", ".+ scaled()"),
    ] {
        assert!(parse(&invalid, "dots").is_err(), "{invalid}");
    }
}

#[test]
fn negative_power_bases_need_explicit_parentheses() {
    let source = |expression: &str| {
        OK.replace("block M\n", "block M\noutput Real x;\n")
            .replace(
                "end InitializeStatesAndOutputs;",
                "block.x := 2.0;\nend InitializeStatesAndOutputs;",
            )
            .replace(
                "end DoStep;",
                &format!("block.x := {expression};\nend DoStep;"),
            )
    };
    for base in ["-block.x", "-2", "-2.0"] {
        for prefix in ["", "2 ^ "] {
            let bad = source(&format!("{prefix}{base} ^ 2"));
            let good = source(&format!("{prefix}({base}) ^ 2"));
            let error = crate::parse(&bad, "negative power").unwrap_err();
            assert!(
                error
                    .to_string()
                    .contains("parenthesize a negative power base"),
                "{error}"
            );
            crate::parse(&good, "grouped power").expect("explicit power base");
        }
    }
}
