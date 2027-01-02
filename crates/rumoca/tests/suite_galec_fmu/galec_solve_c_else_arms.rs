//! A plain `if` whose `else` holds an `if .. elseif .. else`, inside a loop
//! body so both lower as conditional regions rather than split per
//! statement as a method's top level does: the outer
//! conditional is binary and the inner one carries an `elseif` arm. The C
//! printer flattens chains of binary conditionals into `else if` links; the
//! inner conditional is no such link, so every one of its regions still
//! prints, the `elseif` arm included.

use std::fs;

use rumoca_core::SourceMap;
use rumoca_eval_solve::eval_algorithm_method;
use rumoca_ir_galec::ast::{
    BinaryOp, Block, Condition, Expression, ForLoop, IfBranch, IfStatement, InterfaceKind,
    InterfaceVariable, Name, ProtectedEntity, ProtectedKind, ScalarType, Spanned, Statement,
};
use rumoca_ir_galec::package::AlgorithmCodePackage;
use rumoca_ir_solve::{SolveBlockMethodKind, SolveOperation, SolveValue, TypedProgram};
use rumoca_phase_codegen::SolveBlockTemplateRenderer;
use rumoca_phase_solve::lower_algorithm_block;

use super::cc_support;
use super::galec_solve_c_faults::{Spans, assign, bin, decl, profile, scalar, sref, zero};

/// Inputs `a`, `b`; output `w` from `for i in 1:1 loop if a > 1 then w := 1;
/// else if a < -1 then w := 2; elseif b > 0 then w := 3; else w := 4;
/// end if; end if; end for;`; constant `period`.
fn block() -> Block {
    let mut spans = Spans(0);
    let mut block = Block::new(Name::ident("Arms"));
    block.span = spans.next();
    let real = |kind, text, spans: &mut Spans| InterfaceVariable {
        kind,
        decl: decl(ScalarType::Real, text, spans),
        start: Some(zero(ScalarType::Real)),
    };
    block.interface = vec![
        real(InterfaceKind::Input, "a", &mut spans),
        real(InterfaceKind::Input, "b", &mut spans),
        real(InterfaceKind::Output, "w", &mut spans),
    ];
    block.protected.push(ProtectedEntity {
        kind: ProtectedKind::Constant,
        decl: decl(ScalarType::Real, "period", &mut spans),
        start: Some(Expression::Real(0.01)),
    });
    block.initialize_from_starts();
    block.initialize_states_and_outputs.statements =
        vec![assign("w", Expression::Real(0.0), &mut spans)];
    let branch = |condition, value, spans: &mut Spans| IfBranch {
        condition: Condition::Expression(condition),
        body: vec![assign("w", Expression::Real(value), spans)],
        span: spans.next(),
    };
    let inner_first = branch(
        bin(BinaryOp::Lt, sref("a"), Expression::Real(-1.0)),
        2.0,
        &mut spans,
    );
    let inner_elseif = branch(
        bin(BinaryOp::Gt, sref("b"), Expression::Real(0.0)),
        3.0,
        &mut spans,
    );
    let inner = Spanned {
        node: Statement::If(IfStatement::new(
            vec![inner_first, inner_elseif],
            Some(vec![assign("w", Expression::Real(4.0), &mut spans)]),
        )),
        span: spans.next(),
    };
    let outer_first = branch(
        bin(BinaryOp::Gt, sref("a"), Expression::Real(1.0)),
        1.0,
        &mut spans,
    );
    let outer = Spanned {
        node: Statement::If(IfStatement::new(vec![outer_first], Some(vec![inner]))),
        span: spans.next(),
    };
    let once = Spanned {
        node: Statement::For(Box::new(ForLoop::new(
            Some(Name::ident("i")),
            Expression::Integer(1),
            None,
            Expression::Integer(1),
            vec![outer],
        ))),
        span: spans.next(),
    };
    block.do_step.statements = vec![once];
    block
}

/// `(a, b)` and the `w` each selects: the outer `if`, the inner `if`, the
/// inner `elseif` and the inner `else`.
const CASES: [(f32, f32, f32); 4] = [
    (5.0, 0.0, 1.0),
    (-5.0, 0.0, 2.0),
    (0.0, 1.0, 3.0),
    (0.0, -1.0, 4.0),
];

const DRIVER: &str = r#"#include <stdio.h>
#include <string.h>
#include "Arms.h"

int main(void) {
    ArmsState s;
    memset(&s, 0, sizeof s);
    s.a = (A); s.b = (B); s.period = 0.01f;
    Arms_startup(&s);
    Arms_dostep(&s);
    printf("%.9g\n", (double)s.w);
    return 0;
}
"#;

/// Each conditional `program` issues at any depth: its `elseif` arm count,
/// with those of the conditionals its `otherwise` body issues.
fn conditional_shapes(program: &TypedProgram, shapes: &mut Vec<(usize, Vec<usize>)>) {
    for op in program.operations() {
        match op.operation() {
            SolveOperation::Conditional {
                if_true,
                else_ifs,
                otherwise,
                ..
            } => {
                shapes.push((
                    else_ifs.len(),
                    otherwise
                        .body()
                        .operations()
                        .iter()
                        .filter_map(|inner| match inner.operation() {
                            SolveOperation::Conditional { else_ifs, .. } => Some(else_ifs.len()),
                            _ => None,
                        })
                        .collect(),
                ));
                for region in rumoca_ir_solve::conditional_regions(if_true, else_ifs, otherwise) {
                    conditional_shapes(region.body(), shapes);
                }
            }
            SolveOperation::Fold {
                transition,
                continuation,
                ..
            } => {
                conditional_shapes(transition.body(), shapes);
                if let Some(continuation) = continuation {
                    conditional_shapes(continuation.body(), shapes);
                }
            }
            SolveOperation::Map { body, .. } => conditional_shapes(body.body(), shapes),
            _ => {}
        }
    }
}

#[test]
fn an_elseif_inside_a_plain_else_keeps_every_arm_in_c() {
    let dir = tempfile::tempdir().expect("work directory");
    let package = AlgorithmCodePackage::construct(block(), vec![None; 4], "period").unwrap();
    let solve = lower_algorithm_block(&package, profile()).unwrap();
    let mut shapes = Vec::new();
    conditional_shapes(solve.do_step().program(), &mut shapes);
    assert!(
        shapes.contains(&(0, vec![1])),
        "a binary conditional whose `otherwise` issues one conditional with one `elseif` arm: \
         {shapes:?}"
    );
    let sources = SourceMap::default();
    let renderer = SolveBlockTemplateRenderer::new(&package, &solve, &sources).expect("renderer");
    let mut c = String::new();
    for (template, file) in [("model.h.jinja", "Arms.h"), ("model.c.jinja", "Arms.c")] {
        let source =
            rumoca_phase_codegen::templates::builtin_template_source("embedded-c-galec", template)
                .expect("bundled");
        let rendered = renderer.render_with_name(source, "Arms").expect("render");
        fs::write(dir.path().join(file), &rendered).expect("write");
        c = rendered;
    }
    for (index, (a, b, w)) in CASES.into_iter().enumerate() {
        let mut state = vec![None; solve.slots().len()];
        state[0] = Some(scalar(SolveValue::real(profile(), f64::from(a))));
        state[1] = Some(scalar(SolveValue::real(profile(), f64::from(b))));
        state[3] = Some(scalar(SolveValue::real(profile(), 0.01)));
        for method in [
            SolveBlockMethodKind::InitializeStatesAndOutputs,
            SolveBlockMethodKind::DoStep,
        ] {
            eval_algorithm_method(&solve, method, &mut state).expect("evaluate");
        }
        assert_eq!(
            state[2],
            Some(scalar(SolveValue::real(profile(), f64::from(w)))),
            "the evaluator selects w = {w} for a = {a}, b = {b}"
        );
        let driver = DRIVER
            .replace("(A)", &format!("({a:?}f)"))
            .replace("(B)", &format!("({b:?}f)"));
        fs::write(dir.path().join("driver.c"), driver).expect("write driver");
        let exe = dir.path().join(format!("arms{index}"));
        let output = cc_support::cc()
            .args(["-O2", "-std=c99", "-Wall", "-Wextra", "-Werror"])
            .arg("-o")
            .arg(&exe)
            .arg(dir.path().join("Arms.c"))
            .arg(dir.path().join("driver.c"))
            .arg("-lm")
            .output()
            .expect("cc");
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let run = std::process::Command::new(&exe).output().expect("run");
        assert_eq!(
            String::from_utf8_lossy(&run.stdout).trim(),
            format!("{w}"),
            "the C selects w = {w} for a = {a}, b = {b}:\n{c}"
        );
    }
}
