//! GALEC bounded selections (GAL-033) against the checked GALEC evaluator.

use super::*;

/// `y := table[index]` for an unguarded runtime `index` of the input `k`,
/// spelled as GALEC's bounded selection over `extent` elements of a `table`
/// declared with `declared`: an index outside `1..=extent` selects the
/// fallback `table[extent]`.
fn table_lookup(declared: i64, extent: u32, index: Expression) -> Block {
    let mut block = Block::new(n("TableLookup"));
    let k = VariableDeclaration::scalar(ScalarType::Integer, n("k"));
    block.interface = vec![
        InterfaceVariable {
            kind: InterfaceKind::Input,
            decl: k,
            start: None,
        },
        InterfaceVariable {
            kind: InterfaceKind::Output,
            decl: real_decl(n("y")),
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
        decl: dims(real_decl(n("table")), &[declared]),
        start: None,
    }];
    block.startup.statements = vec![
        plain(
            state("table"),
            Expression::Array((1..=declared).map(|i| r(10.0 * i as f64)).collect()),
        ),
        plain(state("y"), r(0.0)),
    ];
    let selection = IfExpression::bounded_selection(element("table", vec![index]), vec![extent])
        .expect("a one-axis runtime selection");
    block.do_step.statements = vec![plain(state("y"), Expression::If(selection))];
    respan(&mut block);
    block
}

/// Lower `block`, then step it for every `k` beside the checked GALEC
/// evaluator, comparing every slot bit for bit; returns the lowered DoStep.
fn lower_matching_the_checked_chain(block: Block, ks: &[i64]) -> String {
    use rumoca_eval_galec::{Evaluator, IntegerDomain, Value};
    use rumoca_ir_solve::SolveBlockMethodKind;

    let package = AlgorithmCodePackage::construct(block, vec![None; 4], "period")
        .expect("the lookup validates");
    let solve = lower_algorithm_block(&package, binary64()).expect("refined");
    let checked =
        rumoca_ir_galec::package::CheckedAlgorithmBlock::construct(package.block().clone())
            .unwrap();
    let mut oracle = Evaluator::new(&checked, IntegerDomain::signed_32()).unwrap();
    let names = ["k", "y", "period"];
    let mut state = vec![None; solve.slots().len()];
    let set_k = |state: &mut Vec<Option<rumoca_eval_solve::TypedValue>>,
                 oracle: &mut Evaluator<'_>,
                 k: i64| {
        let value = SolveValue::integer(binary64(), k).unwrap();
        oracle.set_state("k", Value::Integer(k)).unwrap();
        state[0] = Some(
            rumoca_eval_solve::TypedValue::construct(
                value.value_type().clone(),
                vec![value.kind()],
            )
            .unwrap(),
        );
    };
    set_k(&mut state, &mut oracle, 1);
    oracle.set_state("period", Value::Real(0.01)).unwrap();
    state[2] = Some(real64(0.01));
    oracle.startup().unwrap();
    rumoca_eval_solve::eval_algorithm_method(&solve, SolveBlockMethodKind::Startup, &mut state)
        .unwrap();
    for &k in ks {
        set_k(&mut state, &mut oracle, k);
        oracle.do_step().unwrap();
        rumoca_eval_solve::eval_algorithm_method(&solve, SolveBlockMethodKind::DoStep, &mut state)
            .unwrap();
        for (slot, name) in names.iter().enumerate() {
            assert_eq!(
                solve_bits(state[slot].as_ref()),
                oracle_bits(oracle.state(name).unwrap()),
                "k = {k}: {name}"
            );
        }
    }
    format!("{:?}", solve.do_step().program())
}

#[test]
fn a_bounded_selection_lowers_to_one_element_selection() {
    let program =
        lower_matching_the_checked_chain(table_lookup(3, 3, sref("k")), &[1, 2, 3, 0, 4, -7]);
    // One selection; the only other element read is the fallback `table[3]`.
    assert_eq!(program.matches("SelectElement").count(), 1, "{program}");
    assert_eq!(
        program.matches("ProjectElementDynamic").count(),
        1,
        "{program}"
    );
    assert!(!program.contains("Conditional"), "{program}");
    assert!(!program.contains("Compare"), "{program}");
}

/// Extents smaller than the declared dimensions: `k = 4` is a real element
/// of `table[4]` but outside the selection, so the checked chain answers
/// `table[3]`. Only the chain says that; an element selection over the whole
/// table would read `table[4]`.
#[test]
fn a_bounded_selection_over_part_of_an_aggregate_keeps_the_checked_chain() {
    let program =
        lower_matching_the_checked_chain(table_lookup(4, 3, sref("k")), &[1, 2, 3, 4, 0, 5, -7]);
    assert!(!program.contains("SelectElement"), "{program}");
}

/// A one-candidate selection is its fallback alone: the chain has no branch
/// and never evaluates the index (`10 div k` would fault at `k = 0`). Such a
/// block is refused before Solve, so Solve never has to keep that laziness.
#[test]
fn a_one_candidate_selection_is_refused_before_solve() {
    let index = bin(BinaryOp::Div, Expression::Integer(10), sref("k"));
    let Err(error) =
        AlgorithmCodePackage::construct(table_lookup(1, 1, index), vec![None; 4], "period")
    else {
        panic!("a branchless if-expression must be refused");
    };
    assert!(error.to_string().contains("EG009"), "{error}");
}
