//! Small immutable-result owners retain the public call and signal ABI.

use super::*;
use rumoca_eval_solve::eval_pure_call;
use rumoca_ir_solve::{SolveOperation, SolveValueKind};

fn at_index(name: &str, index: Expression) -> Reference {
    Reference::Local(RefPart {
        name: n(name),
        subscripts: vec![index],
        span: span(700),
    })
}

fn cell(name: &str, index: i64) -> Reference {
    at_index(name, Expression::Integer(index))
}

fn fill(name: &str) -> Spanned<Statement> {
    Spanned::dummy(Statement::for_loop(ForLoop::new(
        Some(n("i")),
        Expression::Integer(1),
        None,
        Expression::Integer(2),
        vec![plain(at_index(name, lref("i")), r(0.0))],
    )))
}

fn assignments() -> Vec<Spanned<Statement>> {
    let x = |index| Expression::Ref(cell("x", index));
    vec![
        fill("y"),
        fill("temp"),
        // Out of coordinate order. Multiplication by zero must survive NaN
        // and infinity, even though the separate primal local is unread.
        plain(cell("y", 2), bin(BinaryOp::Mul, x(1), r(0.0))),
        plain(cell("temp", 1), bin(BinaryOp::Sub, x(1), x(2))),
        plain(cell("y", 1), bin(BinaryOp::Mul, x(1), x(2))),
    ]
}

fn lower(statements: Vec<Spanned<Statement>>) -> RefinedAlgorithmBlock {
    let vector = |name| dims(real_decl(n(name)), &[2]);
    let mut block = Block::new(n("DirectResult"));
    let mut leaf = user_function("leaf", &["x"], &["y"], statements);
    leaf.parameters[0].decl = vector("x");
    leaf.parameters[1].decl = vector("y");
    leaf.locals = vec![vector("temp")];
    block.protected_functions = vec![leaf];
    block.interface = vec![
        InterfaceVariable {
            kind: InterfaceKind::Input,
            decl: vector("u"),
            start: None,
        },
        InterfaceVariable {
            kind: InterfaceKind::Output,
            decl: vector("v"),
            start: None,
        },
    ];
    block.initialize_states_and_outputs.statements =
        vec![plain(state("v"), Expression::Array(vec![r(0.0), r(0.0)]))];
    block.do_step.statements = vec![plain(state("v"), builtin_call("leaf", vec![sref("u")]))];
    respan(&mut block);
    lower_algorithm_block(&package(block), binary64()).expect("checked direct-result fixture")
}

#[test]
fn checked_leaf_keeps_ordered_outputs_exceptional_arithmetic_and_status() {
    let solve = lower(assignments());
    let owner = &solve.functions().owners()[0];
    let body = owner.body();
    assert_eq!(
        body.slots().len(),
        owner.inputs().len() + owner.outputs().len() + SIGNALS.len()
    );
    assert!(
        !body
            .operations()
            .iter()
            .any(|op| matches!(op.operation(), SolveOperation::Fold { .. }))
    );
    for x in [3.0, -0.0, f64::INFINITY, f64::NEG_INFINITY, f64::NAN] {
        let values = eval_pure_call(
            solve.functions(),
            owner.id(),
            &[real_tensor(&[x, 2.0], vec![2])],
        )
        .unwrap();
        assert_eq!(values.len(), 1 + SIGNALS.len());
        assert!(
            values[1..]
                .iter()
                .all(|bit| bit.elements() == [SolveValueKind::Boolean(false)])
        );
        for (actual, expected) in values[0].elements().iter().zip([x * 2.0, x * 0.0]) {
            let SolveValueKind::Real64(bits) = *actual else {
                panic!("binary64 output")
            };
            if expected.is_nan() {
                assert!(f64::from_bits(bits).is_nan());
            } else {
                assert_eq!(bits, expected.to_bits());
            }
        }
    }
}

#[test]
fn reads_of_results_nonliteral_updates_and_unsafe_dead_rhs_keep_ordinary_path() {
    let mut reads_result = assignments();
    reads_result[3] = plain(cell("temp", 1), Expression::Ref(cell("y", 2)));
    let mut divides = assignments();
    divides[3] = plain(
        cell("temp", 1),
        bin(BinaryOp::Div, r(1.0), Expression::Ref(cell("x", 1))),
    );
    let mut later_loop = assignments();
    later_loop.push(fill("y"));
    let mut duplicate = assignments();
    duplicate.push(plain(cell("y", 1), r(1.0)));
    let mut incomplete = assignments();
    incomplete.pop();
    for statements in [reads_result, divides, later_loop, duplicate, incomplete] {
        let solve = lower(statements);
        let body = solve.functions().owners()[0].body();
        assert!(
            body.operations()
                .iter()
                .any(|op| matches!(op.operation(), SolveOperation::Fold { .. }))
        );
    }
}
