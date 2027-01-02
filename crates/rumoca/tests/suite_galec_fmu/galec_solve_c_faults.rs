//! #483: on the fault path the Solve-printed C does what the Solve
//! evaluator does. A failed Recalibrate/DoStep keeps every store and raised
//! signal before the fault, a failed Startup restores the state but keeps its
//! raised signals, and the C status word adds bit 31 (`RUMOCA_GALEC_FAULT`).
//! Each case runs the same lifecycle through C and through the evaluator at
//! the embedded profile and compares every declaration's bits and the status.

use std::fs;
use std::path::Path;

use rumoca_core::{SourceId, SourceMap, Span};
use rumoca_eval_solve::{TypedValue, eval_algorithm_method};
use rumoca_ir_galec::ast::{
    BinaryOp, Block, Condition, Expression, FunctionCall, IfBranch, IfExpression, IfStatement,
    InterfaceKind, InterfaceVariable, Name, ProtectedEntity, ProtectedKind, Reference, ScalarType,
    Spanned, Statement, VariableDeclaration,
};
use rumoca_ir_galec::package::AlgorithmCodePackage;
use rumoca_ir_solve::{
    SolveAlgorithmBlock, SolveArithmeticProfile, SolveBlockMethodKind, SolveIntegerDomain,
    SolveRealFormat, SolveStorageClass, SolveValue, SolveValueKind,
};
use rumoca_phase_codegen::SolveBlockTemplateRenderer;
use rumoca_phase_solve::lower_algorithm_block;

use super::cc_support;

pub(super) fn profile() -> SolveArithmeticProfile {
    SolveArithmeticProfile::construct(
        SolveRealFormat::Binary32,
        SolveIntegerDomain::construct(i32::MIN.into(), i32::MAX.into()).unwrap(),
    )
}

/// Spans numbered in order: Solve provenance must be exact.
pub(super) struct Spans(pub(super) usize);

impl Spans {
    pub(super) fn next(&mut self) -> Span {
        self.0 += 1;
        Span::from_offsets(SourceId::from_source_name("faults.alg"), self.0, self.0 + 1)
    }
}

fn name(text: &str, spans: &mut Spans) -> Name {
    Name::Ident(rumoca_ir_galec::ast::Identifier::new(text), spans.next())
}

pub(super) fn decl(ty: ScalarType, text: &str, spans: &mut Spans) -> VariableDeclaration {
    let mut decl = VariableDeclaration::scalar(ty, name(text, spans));
    decl.span = spans.next();
    decl
}

pub(super) fn sref(text: &str) -> Expression {
    Expression::Ref(Reference::state(Name::ident(text)))
}

pub(super) fn assign(target: &str, value: Expression, spans: &mut Spans) -> Spanned<Statement> {
    Spanned {
        node: Statement::Assignment {
            target: Reference::state(Name::ident(target)),
            value,
        },
        span: spans.next(),
    }
}

pub(super) fn bin(op: BinaryOp, lhs: Expression, rhs: Expression) -> Expression {
    Expression::Binary {
        op,
        lhs: Box::new(lhs),
        rhs: Box::new(rhs),
    }
}

/// A literal start of the type's zero: the Algorithm Code view needs start
/// semantics on every declaration, which a DAE projection always supplies.
pub(super) fn zero(ty: ScalarType) -> Expression {
    match ty {
        ScalarType::Real => Expression::Real(0.0),
        ScalarType::Integer => Expression::Integer(0),
        _ => Expression::Bool(false),
    }
}

fn interface(
    kind: InterfaceKind,
    ty: ScalarType,
    text: &str,
    spans: &mut Spans,
) -> InterfaceVariable {
    InterfaceVariable {
        kind,
        decl: decl(ty, text, spans),
        start: Some(zero(ty)),
    }
}

/// Inputs `flag`, `x`, `k`, `j`; output `y`; constant `period`; state `count`.
fn block(
    startup: impl FnOnce(&mut Spans) -> Vec<Spanned<Statement>>,
    do_step: impl FnOnce(&mut Spans) -> Vec<Spanned<Statement>>,
) -> Block {
    let mut spans = Spans(0);
    let mut block = Block::new(Name::ident("Faults"));
    block.span = spans.next();
    block.interface = vec![
        interface(
            InterfaceKind::Input,
            ScalarType::Boolean,
            "flag",
            &mut spans,
        ),
        interface(InterfaceKind::Input, ScalarType::Real, "x", &mut spans),
        interface(InterfaceKind::Input, ScalarType::Integer, "k", &mut spans),
        interface(InterfaceKind::Input, ScalarType::Integer, "j", &mut spans),
        interface(InterfaceKind::Output, ScalarType::Real, "y", &mut spans),
    ];
    block.protected = vec![
        ProtectedEntity {
            kind: ProtectedKind::Constant,
            decl: decl(ScalarType::Real, "period", &mut spans),
            start: Some(Expression::Real(0.01)),
        },
        ProtectedEntity {
            kind: ProtectedKind::State,
            decl: decl(ScalarType::Integer, "count", &mut spans),
            start: Some(Expression::Integer(0)),
        },
    ];
    block.initialize_from_starts();
    block.initialize_states_and_outputs.statements = startup(&mut spans);
    block.do_step.statements = do_step(&mut spans);
    block
}

/// `y := if flag then 1 elseif x > 0 then 2 elseif k > 0 then 3 else 4;
/// count := k + 1`: one conditional with two `elseif` arms.
fn signal_chain(spans: &mut Spans) -> Vec<Spanned<Statement>> {
    vec![
        assign(
            "y",
            Expression::If(IfExpression::new(
                vec![
                    (sref("flag"), Expression::Real(1.0)),
                    (
                        bin(BinaryOp::Gt, sref("x"), Expression::Real(0.0)),
                        Expression::Real(2.0),
                    ),
                    (
                        bin(BinaryOp::Gt, sref("k"), Expression::Integer(0)),
                        Expression::Real(3.0),
                    ),
                ],
                Expression::Real(4.0),
            )),
            spans,
        ),
        assign(
            "count",
            bin(BinaryOp::Add, sref("k"), Expression::Integer(1)),
            spans,
        ),
    ]
}

fn plain_startup(spans: &mut Spans) -> Vec<Spanned<Statement>> {
    vec![
        assign("y", Expression::Real(0.0), spans),
        assign("count", Expression::Integer(0), spans),
    ]
}

/// The external values both sides start from.
#[derive(Clone, Copy)]
struct Inputs {
    flag: bool,
    x: f32,
    k: i32,
    j: i32,
}

struct Case {
    name: &'static str,
    block: Block,
    inputs: Inputs,
}

fn cases() -> Vec<Case> {
    let overflow = Inputs {
        flag: true,
        x: 1.0,
        k: i32::MAX,
        j: 1,
    };
    vec![
        Case {
            // A split `if`: y is stored before count overflows.
            name: "store_then_overflow",
            block: block(plain_startup, |spans| {
                let body = vec![
                    assign("y", Expression::Real(1.0), spans),
                    assign(
                        "count",
                        bin(BinaryOp::Add, sref("k"), Expression::Integer(1)),
                        spans,
                    ),
                ];
                vec![Spanned {
                    node: Statement::If(IfStatement::new(
                        vec![IfBranch {
                            condition: Condition::Expression(sref("flag")),
                            body,
                            span: spans.next(),
                        }],
                        None,
                    )),
                    span: spans.next(),
                }]
            }),
            inputs: overflow,
        },
        Case {
            // Startup raises NAN on a NaN input, then overflows.
            name: "startup_signal_then_overflow",
            block: block(
                |spans| {
                    vec![
                        assign(
                            "y",
                            Expression::If(IfExpression::new(
                                vec![(
                                    bin(BinaryOp::Gt, sref("x"), Expression::Real(0.0)),
                                    Expression::Real(1.0),
                                )],
                                Expression::Real(2.0),
                            )),
                            spans,
                        ),
                        assign(
                            "count",
                            bin(BinaryOp::Add, sref("k"), Expression::Integer(1)),
                            spans,
                        ),
                    ]
                },
                |spans| vec![assign("y", Expression::Real(3.0), spans)],
            ),
            inputs: Inputs {
                x: f32::NAN,
                ..overflow
            },
        },
        Case {
            // An `elseif` chain whose first guard compares NaN: it raises NAN
            // and decides false, the second guard only decides and selects
            // its arm, which publishes the NAN the false guard rebound. Then
            // count overflows.
            name: "false_guard_signal_reaches_the_selected_arm",
            block: block(plain_startup, signal_chain),
            inputs: Inputs {
                flag: false,
                x: f32::NAN,
                ..overflow
            },
        },
        Case {
            // DoStep writes y and count, then divides by zero.
            name: "store_then_division_by_zero",
            block: block(plain_startup, |spans| {
                vec![
                    assign("y", Expression::Real(5.0), spans),
                    assign("count", Expression::Integer(7), spans),
                    assign(
                        "count",
                        Expression::Call(FunctionCall {
                            function: Name::ident("divisionTowardZero"),
                            arguments: vec![sref("k"), sref("j")],
                        }),
                        spans,
                    ),
                ]
            }),
            inputs: Inputs {
                k: 3,
                j: 0,
                ..overflow
            },
        },
    ]
}

pub(super) fn element(value: &TypedValue) -> String {
    value
        .elements()
        .iter()
        .map(|element| match element {
            SolveValueKind::Real32(bits) => format!("{bits:08x}"),
            SolveValueKind::Integer(value) => format!("{:08x}", *value as i32 as u32),
            SolveValueKind::Boolean(value) => format!("{}", u8::from(*value)),
            SolveValueKind::Real64(bits) => panic!("binary64 element {bits:#x}"),
        })
        .collect::<Vec<_>>()
        .join(",")
}

pub(super) fn scalar(value: SolveValue) -> TypedValue {
    TypedValue::construct(value.value_type().clone(), vec![value.kind()]).unwrap()
}

/// The evaluator's trace: after each method, every declaration then the
/// status word (signal bits, plus bit 31 when the method failed).
fn evaluator_trace(block: &SolveAlgorithmBlock, inputs: Inputs) -> String {
    let mut state = vec![None; block.slots().len()];
    let profile = profile();
    state[0] = Some(scalar(SolveValue::boolean(inputs.flag)));
    state[1] = Some(scalar(SolveValue::real(profile, f64::from(inputs.x))));
    state[2] = Some(scalar(
        SolveValue::integer(profile, inputs.k.into()).unwrap(),
    ));
    state[3] = Some(scalar(
        SolveValue::integer(profile, inputs.j.into()).unwrap(),
    ));
    state[5] = Some(scalar(SolveValue::real(profile, 0.01)));
    let mut trace = String::new();
    for (method, at) in [
        (SolveBlockMethodKind::InitializeStatesAndOutputs, "startup"),
        (SolveBlockMethodKind::DoStep, "dostep"),
    ] {
        let failed = eval_algorithm_method(block, method, &mut state).is_err();
        trace.push_str(&format!("{at} {}\n", snapshot(block, &state, failed)));
        if failed && method == SolveBlockMethodKind::InitializeStatesAndOutputs {
            break;
        }
    }
    trace
}

/// Every declaration's bits, then the status word (signal bits, plus bit 31
/// when the method failed). A never-written slot prints the zero the C
/// driver started from (and a failed Startup restores).
pub(super) fn snapshot(
    block: &SolveAlgorithmBlock,
    state: &[Option<TypedValue>],
    failed: bool,
) -> String {
    let status = block
        .slots()
        .iter()
        .zip(state)
        .filter(|(slot, _)| slot.storage() == SolveStorageClass::SignalStatus)
        .enumerate()
        .filter(|(_, (_, value))| value.as_ref().map(element).as_deref() == Some("1"))
        .fold(
            if failed { 0x8000_0000u32 } else { 0 },
            |status, (bit, _)| status | 1 << bit,
        );
    let fields = block
        .slots()
        .iter()
        .zip(state)
        .filter(|(slot, _)| slot.storage() != SolveStorageClass::SignalStatus)
        .map(|(slot, value)| {
            value.as_ref().map(element).unwrap_or_else(|| {
                let boolean =
                    slot.value_type().element_type() == rumoca_ir_solve::SolveScalarType::Boolean;
                (if boolean { "0" } else { "00000000" }).to_owned()
            })
        })
        .collect::<Vec<_>>()
        .join(" ");
    format!("{fields} {status:08x}")
}

const DRIVER: &str = r#"#include <stdio.h>
#include <string.h>
#include "Faults.h"

static void bits(const void *value, size_t size) {
    unsigned int word = 0;
    memcpy(&word, value, size);
    printf(" %0*x", size == 1 ? 1 : 8, word);
}

static void dump(const FaultsState *s, const char *at) {
    printf("%s", at);
    bits(&s->flag, sizeof s->flag);
    bits(&s->x, sizeof s->x);
    bits(&s->k, sizeof s->k);
    bits(&s->j, sizeof s->j);
    bits(&s->y, sizeof s->y);
    bits(&s->period, sizeof s->period);
    bits(&s->count, sizeof s->count);
    printf(" %08x\n", (unsigned int)s->rumoca_galec_error_signal_status);
}

int main(void) {
    FaultsState s;
    memset(&s, 0, sizeof s);
    s.flag = FLAG; s.x = X; s.k = K; s.j = J; s.period = 0.01f;
    Faults_startup(&s);
    dump(&s, "startup");
    if (s.rumoca_galec_error_signal_status & RUMOCA_GALEC_FAULT) { return 0; }
    Faults_dostep(&s);
    dump(&s, "dostep");
    return 0;
}
"#;

fn c_trace(
    case: &Case,
    block: &rumoca_phase_solve::RefinedAlgorithmBlock,
    package: &AlgorithmCodePackage,
    dir: &Path,
) -> String {
    let inputs = case.inputs;
    let x = if inputs.x.is_nan() {
        "NAN".to_owned()
    } else {
        format!("{:?}f", inputs.x)
    };
    let driver = DRIVER
        .replace("FLAG", if inputs.flag { "true" } else { "false" })
        .replace("= X;", &format!("= {x};"))
        .replace("= K;", &format!("= (int32_t){};", inputs.k))
        .replace("= J;", &format!("= (int32_t){};", inputs.j));
    let driver = driver.replace(
        "#include <string.h>",
        "#include <math.h>\n#include <string.h>",
    );
    run_driver(block, package, dir, &driver)
}

fn run_driver(
    block: &rumoca_phase_solve::RefinedAlgorithmBlock,
    package: &AlgorithmCodePackage,
    dir: &Path,
    driver: &str,
) -> String {
    let sources = SourceMap::default();
    let renderer = SolveBlockTemplateRenderer::new(package, block, &sources).expect("renderer");
    for (template, file) in [("model.h.jinja", "Faults.h"), ("model.c.jinja", "Faults.c")] {
        let source =
            rumoca_phase_codegen::templates::builtin_template_source("embedded-c-galec", template)
                .expect("bundled");
        let rendered = renderer.render_with_name(source, "Faults").expect("render");
        fs::write(dir.join(file), rendered).expect("write");
    }
    fs::write(dir.join("driver.c"), driver).expect("write driver");
    let exe = dir.join("run");
    let output = cc_support::cc()
        .args([
            "-O2",
            "-std=c99",
            "-ffp-contract=off",
            "-Wall",
            "-Wextra",
            "-Werror",
        ])
        .arg("-o")
        .arg(&exe)
        .arg(dir.join("Faults.c"))
        .arg(dir.join("driver.c"))
        .arg("-lm")
        .output()
        .expect("cc");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let run = std::process::Command::new(&exe).output().expect("run");
    String::from_utf8_lossy(&run.stdout).replace("\r\n", "\n")
}

#[test]
fn solve_c_fault_paths_match_the_solve_evaluator() {
    let root = tempfile::tempdir().expect("work directory");
    for case in cases() {
        let dir = root.path().join(case.name);
        fs::create_dir_all(&dir).expect("case directory");
        let package = AlgorithmCodePackage::construct(case.block.clone(), vec![None; 7], "period")
            .unwrap_or_else(|error| panic!("{}: {error:?}", case.name));
        let block = lower_algorithm_block(&package, profile())
            .unwrap_or_else(|error| panic!("{}: {error}", case.name));
        let expected = evaluator_trace(&block, case.inputs);
        let actual = c_trace(&case, &block, &package, &dir);
        assert_eq!(actual, expected, "{}", case.name);
        let final_step = actual.lines().last().expect("a lifecycle trace");
        let word = final_step.split_whitespace().next_back().unwrap();
        let status = u32::from_str_radix(word, 16).unwrap();
        if case.name == "store_then_division_by_zero" {
            // Beta 2 returns quotient zero and signals OVERFLOW for 3/0.
            // The method still completes with the earlier output store.
            assert!(
                final_step.ends_with("40a00000 3c23d70a 00000000 00000002"),
                "{actual}"
            );
        } else {
            assert_ne!(status & 0x8000_0000, 0, "{}: fault bit", case.name);
        }
    }
}

/// `if k > depth then false elseif <the same, depth - 1> then true else
/// false`, bottoming out at `x > 0`: an `elseif` guard whose condition holds
/// another chain, `depth` deep.
fn nested_test(depth: i64) -> Expression {
    if depth == 0 {
        return bin(BinaryOp::Gt, sref("x"), Expression::Real(0.0));
    }
    Expression::If(IfExpression::new(
        vec![
            (
                bin(BinaryOp::Gt, sref("k"), Expression::Integer(depth)),
                Expression::Bool(false),
            ),
            (nested_test(depth - 1), Expression::Bool(true)),
        ],
        Expression::Bool(false),
    ))
}

/// `if k > depth then false else <the same, depth - 1>`, bottoming out at
/// `x > 0`: each level nests in the `else` of the one before.
fn nested_else(depth: i64) -> Expression {
    if depth == 0 {
        return bin(BinaryOp::Gt, sref("x"), Expression::Real(0.0));
    }
    Expression::If(IfExpression::new(
        vec![(
            bin(BinaryOp::Gt, sref("k"), Expression::Integer(depth)),
            Expression::Bool(false),
        )],
        nested_else(depth - 1),
    ))
}

/// Nesting that moves each level: in an `elseif` guard, then an `elseif`
/// arm's value, then an `else` tail, bottoming out at `x > 0`.
fn nested_mixed(depth: i64) -> Expression {
    if depth == 0 {
        return bin(BinaryOp::Gt, sref("x"), Expression::Real(0.0));
    }
    let first = (
        bin(BinaryOp::Gt, sref("k"), Expression::Integer(depth)),
        Expression::Bool(false),
    );
    let inner = nested_mixed(depth - 1);
    let (branches, otherwise) = match depth % 3 {
        0 => (
            vec![first, (inner, Expression::Bool(true))],
            Expression::Bool(false),
        ),
        1 => (
            vec![
                first,
                (
                    bin(BinaryOp::Gt, sref("k"), Expression::Integer(-depth)),
                    inner,
                ),
            ],
            Expression::Bool(false),
        ),
        _ => (vec![first], inner),
    };
    Expression::If(IfExpression::new(branches, otherwise))
}

/// Stack of the thread that lowers a deeply nested conditional. Solve lowers
/// each nested conditional in its own region, by recursion, at about 51 KB of
/// stack per level in a debug build: 40 levels need about 2.1 MB, more than a
/// test thread's default 2 MiB. The command line runs on 64 MiB.
const LOWERING_STACK_BYTES: usize = 8 * 1024 * 1024;

/// `package` lowered on a thread with `LOWERING_STACK_BYTES` of stack.
fn lower_deep(package: &AlgorithmCodePackage) -> rumoca_phase_solve::RefinedAlgorithmBlock {
    std::thread::scope(|scope| {
        std::thread::Builder::new()
            .name("nested-conditional-lowering".into())
            .stack_size(LOWERING_STACK_BYTES)
            .spawn_scoped(scope, || {
                lower_algorithm_block(package, profile()).expect("lower")
            })
            .expect("the lowering thread starts")
            .join()
            .expect("the nesting lowers within the bounded stack")
    })
}

/// The C template prints a chain of nested conditionals iteratively wherever
/// the nesting sits, so neither form stops at the template engine's recursion
/// limit: 40 levels nested in `elseif` guards and 40 in `else` tails print C
/// that does what the evaluator does.
#[test]
fn nested_conditionals_print_whatever_their_depth() {
    let root = tempfile::tempdir().expect("work directory");
    for (name, test) in [
        ("guards", nested_test(40)),
        ("else", nested_else(40)),
        ("mixed", nested_mixed(40)),
    ] {
        let case = Case {
            name,
            block: block(plain_startup, move |spans| {
                vec![assign(
                    "y",
                    Expression::If(IfExpression::new(
                        vec![(test, Expression::Real(2.0))],
                        Expression::Real(3.0),
                    )),
                    spans,
                )]
            }),
            inputs: Inputs {
                flag: false,
                x: 1.0,
                k: 0,
                j: 1,
            },
        };
        let package = AlgorithmCodePackage::construct(case.block.clone(), vec![None; 7], "period")
            .expect("package");
        let block = lower_deep(&package);
        let expected = evaluator_trace(&block, case.inputs);
        let dir = root.path().join(name);
        fs::create_dir_all(&dir).expect("case directory");
        assert_eq!(c_trace(&case, &block, &package, &dir), expected, "{name}");
    }
}

/// `y := if flag then 1 elseif <nested_test(depth)> then 2 else 3`.
fn nested_case(depth: i64) -> Case {
    Case {
        name: "nested_guards",
        block: block(plain_startup, |spans| {
            vec![assign(
                "y",
                Expression::If(IfExpression::new(
                    vec![
                        (sref("flag"), Expression::Real(1.0)),
                        (nested_test(depth), Expression::Real(2.0)),
                    ],
                    Expression::Real(3.0),
                )),
                spans,
            )]
        }),
        inputs: Inputs {
            flag: false,
            x: 1.0,
            k: 0,
            j: 1,
        },
    }
}

/// A guard whose condition nests `elseif` chains 24 deep lowers each guard
/// once (building it twice per level would be 2^24 guards), evaluates to the
/// arm it selects, and prints C, within the template depth the nested binary
/// form it replaces printed in, that does what the evaluator does.
#[test]
fn a_guard_nesting_elseif_chains_lowers_once_per_level() {
    let deep = nested_case(24);
    let package = AlgorithmCodePackage::construct(deep.block.clone(), vec![None; 7], "period")
        .expect("package");
    let block = lower_deep(&package);
    let trace = evaluator_trace(&block, deep.inputs);
    let y = trace
        .lines()
        .find(|line| line.starts_with("dostep"))
        .and_then(|line| line.split(' ').nth(5))
        .map(str::to_owned);
    assert_eq!(y.as_deref(), Some("40000000"), "y = 2.0f: {trace}");
    let root = tempfile::tempdir().expect("work directory");
    assert_eq!(c_trace(&deep, &block, &package, root.path()), trace);
}

/// The NAN a false guard raises reaches the end of the step through the
/// selected arm: each guard rebinds every status capture, its contract. With
/// `x = -1` the same arm is selected and nothing is raised, so each declared
/// status the guards pass through is defined and clear; with `x = NaN` the
/// step's status differs. In C as in the evaluator.
#[test]
fn a_false_guards_rebound_signal_is_published_by_the_arm_after_it() {
    let root = tempfile::tempdir().expect("work directory");
    let case = |x: f32| Case {
        name: "signal_chain",
        block: block(plain_startup, signal_chain),
        inputs: Inputs {
            flag: false,
            x,
            k: 1,
            j: 1,
        },
    };
    let mut traces = Vec::new();
    for (index, x) in [f32::NAN, -1.0].into_iter().enumerate() {
        let case = case(x);
        let package = AlgorithmCodePackage::construct(case.block.clone(), vec![None; 7], "period")
            .expect("package");
        let block = lower_algorithm_block(&package, profile()).expect("lower");
        let rebinds = block
            .do_step()
            .program()
            .operations()
            .iter()
            .find_map(|op| match op.operation() {
                rumoca_ir_solve::SolveOperation::Conditional { else_ifs, .. }
                    if else_ifs.len() == 2 =>
                {
                    Some(
                        else_ifs
                            .iter()
                            .map(|arm| arm.rebinds().len())
                            .collect::<Vec<_>>(),
                    )
                }
                _ => None,
            })
            .expect("the chain is one conditional with two elseif arms");
        assert!(rebinds[0] > 0 && rebinds[0] == rebinds[1], "{rebinds:?}");
        let dir = root.path().join(index.to_string());
        fs::create_dir_all(&dir).expect("case directory");
        let expected = evaluator_trace(&block, case.inputs);
        assert_eq!(c_trace(&case, &block, &package, &dir), expected);
        traces.push(expected);
    }
    let status = |trace: &str| {
        trace
            .lines()
            .find(|line| line.starts_with("dostep"))
            .and_then(|line| line.rsplit(' ').next())
            .map(str::to_owned)
    };
    assert_eq!(
        status(&traces[1]).as_deref(),
        Some("00000000"),
        "{traces:?}"
    );
    assert_ne!(status(&traces[0]), status(&traces[1]), "{traces:?}");
}

/// A conditional with a deep chain in two sibling regions: Solve links one of
/// them, and the other still prints, each chain iteratively, so a preferred
/// link hides no second deep path. Both branches are taken, and each prints C
/// that does what the evaluator does.
#[test]
fn deep_chains_in_sibling_regions_both_print() {
    let root = tempfile::tempdir().expect("work directory");
    let selected = |taken: Expression| {
        Expression::If(IfExpression::new(
            vec![(taken, Expression::Real(2.0))],
            Expression::Real(3.0),
        ))
    };
    for (name, x) in [("true_region", 200.0), ("otherwise", 1.0)] {
        let case = Case {
            name,
            block: block(plain_startup, |spans| {
                vec![assign(
                    "y",
                    Expression::If(IfExpression::new(
                        vec![(
                            bin(BinaryOp::Gt, sref("x"), Expression::Real(100.0)),
                            selected(nested_else(40)),
                        )],
                        selected(nested_test(40)),
                    )),
                    spans,
                )]
            }),
            inputs: Inputs {
                flag: false,
                x,
                k: 0,
                j: 1,
            },
        };
        let package = AlgorithmCodePackage::construct(case.block.clone(), vec![None; 7], "period")
            .expect("package");
        let block = lower_deep(&package);
        let expected = evaluator_trace(&block, case.inputs);
        let dir = root.path().join(name);
        fs::create_dir_all(&dir).expect("case directory");
        assert_eq!(c_trace(&case, &block, &package, &dir), expected, "{name}");
    }
}

/// A stale frame from the last call must not change a later partial failure.
#[test]
fn matrix_stores_follow_the_method_fault_contract() {
    use rumoca_ir_galec::ast::Dimension;
    let matrix =
        |value| Expression::Array(vec![Expression::Array(vec![Expression::Real(value); 2]); 2]);
    let overflow = |input: &str, spans: &mut Spans| {
        assign(
            "count",
            bin(BinaryOp::Add, sref(input), Expression::Integer(1)),
            spans,
        )
    };
    let mut raw = block(
        |spans| {
            vec![
                assign("y", Expression::Real(2.0), spans),
                assign("values", matrix(3.0), spans),
                overflow("k", spans),
            ]
        },
        |spans| {
            vec![
                overflow("k", spans),
                assign("values", matrix(4.0), spans),
                overflow("j", spans),
            ]
        },
    );
    let mut declaration = decl(ScalarType::Real, "values", &mut Spans(400));
    declaration.dimensions = vec![Dimension::Expr(Expression::Integer(2)); 2];
    raw.interface.push(InterfaceVariable {
        kind: InterfaceKind::Output,
        decl: declaration,
        start: Some(Expression::Array(vec![Expression::Real(0.0); 4])),
    });
    let package = AlgorithmCodePackage::construct(raw, vec![None; 8], "period").unwrap();
    let refined = lower_algorithm_block(&package, profile()).unwrap();
    let root = tempfile::tempdir().unwrap();
    let result = run_driver(
        &refined,
        &package,
        root.path(),
        r#"
#include "Faults.h"
#include <stdio.h>
int main(void) {
    FaultsState s = {0};
    Faults_startup(&s);
    if (s.values[1][1] != 3.0f || s.rumoca_galec_error_signal_status != 0u) return 1;
    s.y = 9.0f;
    s.values[1][1] = 7.0f;
    s.k = INT32_MAX;
    Faults_initialize_states_and_outputs(&s);
    if (s.y != 9.0f || s.values[1][1] != 7.0f ||
        !(s.rumoca_galec_error_signal_status & RUMOCA_GALEC_FAULT)) return 2;
    Faults_dostep(&s);
    if (s.values[1][1] != 7.0f ||
        !(s.rumoca_galec_error_signal_status & RUMOCA_GALEC_FAULT)) return 3;
    s.k = 0;
    s.j = INT32_MAX;
    Faults_dostep(&s);
    if (s.values[1][1] != 4.0f ||
        !(s.rumoca_galec_error_signal_status & RUMOCA_GALEC_FAULT)) return 4;
    puts("ok");
    return 0;
}
"#,
    );
    assert_eq!(result, "ok\n");
}
