//! GALEC bounded element stores (GAL-033) against the checked GALEC evaluator.

use super::*;
use rumoca_ir_galec::ast::ForLoop;

/// A row-major nested array literal of `grid`'s start values, element `e`
/// (zero-based ordinal) holding `10 * (e + 1)` of `element_type`.
fn grid_literal(element_type: ScalarType, dimensions: &[i64], offset: &mut i64) -> Expression {
    match dimensions.split_first() {
        None => {
            *offset += 1;
            match element_type {
                ScalarType::Integer => Expression::Integer(10 * *offset),
                _ => r(10.0 * *offset as f64),
            }
        }
        Some((extent, rest)) => Expression::Array(
            (0..*extent)
                .map(|_| grid_literal(element_type, rest, offset))
                .collect(),
        ),
    }
}

/// `grid[subscripts] := grid[1, …, 1] + 1` for runtime inputs `k` and `j`,
/// spelled as GALEC's bounded store over `extents`, optionally inside
/// `for i in 1:2 loop … end for`. The stored value reads the target before
/// the store.
fn grid_store(
    declared: &[i64],
    extents: Vec<Option<u32>>,
    subscripts: Vec<Expression>,
    looped: bool,
) -> Block {
    let first = Expression::Ref(element(
        "grid",
        vec![Expression::Integer(1); declared.len()],
    ));
    grid_store_of(
        ScalarType::Real,
        declared,
        extents,
        subscripts,
        bin(BinaryOp::Add, first, r(1.0)),
        looped.then_some((1, 2)),
    )
}

/// `grid[subscripts] := value` over an `element_type` grid, inside
/// `for i in first:last loop … end for` when `range` is `(first, last)`;
/// otherwise as [`grid_store`].
fn grid_store_of(
    element_type: ScalarType,
    declared: &[i64],
    extents: Vec<Option<u32>>,
    subscripts: Vec<Expression>,
    value: Expression,
    range: Option<(i64, i64)>,
) -> Block {
    let integer_input = |name: &str| InterfaceVariable {
        kind: InterfaceKind::Input,
        decl: VariableDeclaration::scalar(ScalarType::Integer, n(name)),
        start: None,
    };
    let mut block = Block::new(n("GridStore"));
    block.interface = vec![
        integer_input("k"),
        integer_input("j"),
        InterfaceVariable {
            kind: InterfaceKind::TunableParameter,
            decl: real_decl(n("period")),
            start: Some(r(0.01)),
        },
    ];
    block.protected = vec![ProtectedEntity {
        kind: ProtectedKind::State,
        decl: dims(
            VariableDeclaration::scalar(element_type, n("grid")),
            declared,
        ),
        start: None,
    }];
    block.startup.statements = vec![plain(
        state("grid"),
        grid_literal(element_type, declared, &mut 0),
    )];
    respan(&mut block);
    let store = IfStatement::bounded_store(
        element("grid", subscripts),
        extents,
        value,
        span(9000),
        4096,
    )
    .expect("a runtime element store");
    let store = Spanned::new(Statement::If(store), span(9000));
    block.do_step.statements = vec![match range {
        Some((first, last)) => Spanned::new(
            Statement::for_loop(ForLoop::new(
                Some(n("i")),
                Expression::Integer(first),
                None,
                Expression::Integer(last),
                vec![store],
            )),
            span(9100),
        ),
        None => store,
    }];
    block
}

fn integer(k: i64) -> rumoca_eval_solve::TypedValue {
    let value = SolveValue::integer(binary64(), k).unwrap();
    rumoca_eval_solve::TypedValue::construct(value.value_type().clone(), vec![value.kind()])
        .unwrap()
}

/// Lower `block`, then step it for every `(k, j)` beside the checked GALEC
/// evaluator, comparing every element of every slot bit for bit; returns the
/// lowered DoStep.
fn lower_matching_the_checked_chain(block: Block, inputs: &[(i64, i64)]) -> String {
    use rumoca_eval_galec::{Evaluator, IntegerDomain, Value};
    use rumoca_ir_solve::SolveBlockMethodKind;

    let package = AlgorithmCodePackage::construct(block, vec![None; 4], "period")
        .expect("the store validates");
    let solve = lower_algorithm_block(&package, binary64()).expect("refined");
    let checked =
        rumoca_ir_galec::package::CheckedAlgorithmBlock::construct(package.block().clone())
            .unwrap();
    let mut oracle = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
    // The Integer inputs are only set; the compared slots are the parameter
    // and the stored grid.
    let names = [(2, "period"), (3, "grid")];
    let mut state = vec![None; solve.slots().len()];
    for (slot, name) in [(0, "k"), (1, "j")] {
        oracle.set_state(name, Value::Integer(1)).unwrap();
        state[slot] = Some(integer(1));
    }
    oracle.set_state("period", Value::Real(0.01)).unwrap();
    state[2] = Some(real64(0.01));
    oracle.startup().unwrap();
    rumoca_eval_solve::eval_algorithm_method(&solve, SolveBlockMethodKind::Startup, &mut state)
        .unwrap();
    for &(k, j) in inputs {
        oracle.set_state("k", Value::Integer(k)).unwrap();
        oracle.set_state("j", Value::Integer(j)).unwrap();
        state[0] = Some(integer(k));
        state[1] = Some(integer(j));
        oracle.do_step().unwrap();
        rumoca_eval_solve::eval_algorithm_method(&solve, SolveBlockMethodKind::DoStep, &mut state)
            .unwrap();
        for &(slot, name) in &names {
            let mut expected = Vec::new();
            oracle_elements(oracle.state(name).unwrap(), &mut expected);
            assert_eq!(
                solve_elements(state[slot].as_ref()),
                expected,
                "(k, j) = ({k}, {j}): {name}"
            );
        }
    }
    format!("{:?}", solve.do_step().program())
}

fn assert_one_update(program: &str) {
    assert!(!program.contains("Conditional"), "{program}");
    assert_eq!(program.matches("UpdateElement").count(), 1, "{program}");
}

#[test]
fn a_bounded_store_lowers_to_one_element_update() {
    let block = grid_store(&[4], vec![Some(4)], vec![sref("k")], false);
    let program = lower_matching_the_checked_chain(
        block,
        &[(1, 0), (2, 0), (4, 0), (0, 0), (5, 0), (-3, 0), (3, 0)],
    );
    assert_one_update(&program);
}

/// Any enumerated coordinate out of range sends every enumerated axis to its
/// extent: `(1, 99)` stores into `grid[2, 3]`, not `grid[1, 3]`.
#[test]
fn a_partly_out_of_range_store_writes_the_residual_element() {
    let block = grid_store(
        &[2, 3],
        vec![Some(2), Some(3)],
        vec![sref("k"), sref("j")],
        false,
    );
    let program = lower_matching_the_checked_chain(
        block,
        &[(1, 1), (2, 3), (1, 99), (99, 1), (0, 0), (2, 1), (-1, 2)],
    );
    assert_one_update(&program);
}

/// A loop-iterator axis before the enumerated one keeps its subscript, in
/// range or not on the enumerated axis.
#[test]
fn a_loop_coordinate_survives_an_out_of_range_enumerated_axis() {
    let block = grid_store(
        &[2, 3],
        vec![None, Some(3)],
        vec![lref("i"), sref("k")],
        true,
    );
    let program = lower_matching_the_checked_chain(block, &[(1, 0), (3, 0), (0, 0), (4, 0)]);
    assert!(!program.contains("Conditional"), "{program}");
}

/// Extents smaller than the declared dimensions: `k = 5` is a real element
/// of `grid[5]` but outside the store, so the checked chain stores into
/// `grid[4]`. Only the chain says that.
#[test]
fn a_bounded_store_over_part_of_an_axis_keeps_the_checked_chain() {
    let block = grid_store(&[5], vec![Some(4)], vec![sref("k")], false);
    let program = lower_matching_the_checked_chain(block, &[(1, 0), (4, 0), (5, 0), (0, 0)]);
    assert!(program.contains("Conditional"), "{program}");
}

/// The checked chain's selected branch evaluates its stored value before the
/// untouched subscripts of its target, so Solve must too. In
/// `grid[2 * 2147483647 - 2147483647 - 2147483646, k] := divisionTowardsZero(1, j)` at `k = 1, j = 0`
/// the value divides by zero and the untouched subscript overflows; the
/// checked chain raises the division. Solve reports both as the same
/// Integer-arithmetic fault, so the order is checked in the program: the
/// value's quotient precedes the untouched subscript's product. (Inside a
/// loop such a store faults after the loop's earlier stores, which Solve
/// refuses before this order matters.)
#[test]
fn a_bounded_store_evaluates_its_value_before_its_untouched_subscripts() {
    use rumoca_eval_galec::{EvaluationError, Evaluator, IntegerDomain, Value};
    use rumoca_ir_solve::SolveBlockMethodKind;

    let fixture = |subscript| {
        grid_store_of(
            ScalarType::Integer,
            &[2, 2],
            vec![None, Some(2)],
            vec![subscript, sref("k")],
            builtin_call(
                "divisionTowardsZero",
                vec![Expression::Integer(1), sref("j")],
            ),
            None,
        )
    };
    let product = bin(
        BinaryOp::Mul,
        Expression::Integer(2),
        Expression::Integer(2147483647),
    );
    let invalid = fixture(product.clone());
    assert!(
        AlgorithmCodePackage::construct(invalid, vec![None; 4], "period")
            .unwrap_err()
            .to_string()
            .contains("EG040")
    );
    // The exact constant expression denotes index 1, but computing the
    // intermediate product in the declared i32 domain still overflows.
    let block = fixture(bin(
        BinaryOp::Sub,
        bin(BinaryOp::Sub, product, Expression::Integer(2147483647)),
        Expression::Integer(2147483646),
    ));
    let package = AlgorithmCodePackage::construct(block, vec![None; 4], "period")
        .expect("the store validates");
    let solve = lower_algorithm_block(&package, binary64()).expect("refined");
    let program = format!("{:?}", solve.do_step().program());
    assert_one_update(&program);
    let quotient = program
        .find("IntegerQuotient")
        .expect("the value's division");
    let product = program
        .find("Mul")
        .expect("the untouched subscript's product");
    assert!(quotient < product, "{program}");

    let checked =
        rumoca_ir_galec::package::CheckedAlgorithmBlock::construct(package.block().clone())
            .unwrap();
    let mut oracle = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
    let mut state = vec![None; solve.slots().len()];
    for (slot, name, value) in [(0, "k", 1), (1, "j", 0)] {
        oracle.set_state(name, Value::Integer(value)).unwrap();
        state[slot] = Some(integer(value));
    }
    oracle.set_state("period", Value::Real(0.01)).unwrap();
    state[2] = Some(real64(0.01));
    oracle.startup().unwrap();
    rumoca_eval_solve::eval_algorithm_method(&solve, SolveBlockMethodKind::Startup, &mut state)
        .unwrap();
    assert_eq!(
        oracle.do_step(),
        Err(EvaluationError::IntegerDivisionByZero)
    );
    assert!(
        rumoca_eval_solve::eval_algorithm_method(&solve, SolveBlockMethodKind::DoStep, &mut state)
            .is_err()
    );
}
