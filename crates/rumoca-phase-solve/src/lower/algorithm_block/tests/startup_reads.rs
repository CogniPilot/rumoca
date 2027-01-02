//! Startup has a narrower read set than a running method.
use super::*;

fn refusal(block: Block, at: usize) {
    let err = lower_algorithm_block(&package(block), binary32()).unwrap_err();
    assert_eq!(err.code(), EL007_UNSUPPORTED_ALGORITHM_CODE);
    assert!(
        err.to_string().contains("before assignment in Startup"),
        "{err}"
    );
    assert_eq!(err.source_span(), Some(span(at)));
}

#[test]
fn startup_requires_assignment_before_read_even_when_every_slot_is_written_by_exit() {
    for (write, read) in [("x", "x"), ("y", "x"), ("x", "y")] {
        let mut block = controller();
        block
            .startup
            .statements
            .insert(0, assign(state(write), sref(read), 100));
        refusal(block, 100);
    }
    let mut block = controller();
    block.startup.statements.insert(
        0,
        assign(state("x"), bin(BinaryOp::Mul, sref("gain"), sref("u")), 100),
    );
    block
        .startup
        .statements
        .insert(1, assign(state("y"), sref("x"), 101));
    lower_algorithm_block(&package(block), binary32()).unwrap();
}

#[test]
fn startup_requires_both_paths_and_checks_conditions_before_their_arms() {
    let branch = |condition, otherwise| {
        at(
            Statement::If(IfStatement::new(
                vec![IfBranch {
                    condition: Condition::Expression(condition),
                    body: vec![assign(state("x"), r(1.0), 102)],
                    span: span(101),
                }],
                otherwise,
            )),
            101,
        )
    };
    let mut check = controller();
    check
        .startup
        .statements
        .insert(0, branch(sref("first"), None));
    refusal(check, 101);
    let mut block = controller();
    block.interface.insert(
        0,
        InterfaceVariable {
            kind: InterfaceKind::Input,
            decl: decl(ScalarType::Boolean, "flag", 104),
            start: None,
        },
    );
    block
        .startup
        .statements
        .insert(0, branch(sref("flag"), None));
    block
        .startup
        .statements
        .insert(1, assign(state("y"), sref("x"), 103));
    refusal(block.clone(), 103);
    block.startup.statements[0] = branch(sref("flag"), Some(vec![assign(state("x"), r(2.0), 105)]));
    lower_algorithm_block(&package(block), binary32()).unwrap();
}

#[test]
fn startup_element_facts_do_not_leak_to_other_elements() {
    let mut block = controller();
    block.protected.push(ProtectedEntity {
        kind: ProtectedKind::State,
        decl: dims(decl(ScalarType::Real, "a", 75), &[2]),
        start: None,
    });
    let cell = |i| element("a", vec![Expression::Integer(i)]);
    block.startup.statements.extend([
        assign(cell(1), r(1.0), 80),
        assign(state("y"), Expression::Ref(cell(2)), 81),
        assign(cell(2), r(2.0), 82),
    ]);
    refusal(block.clone(), 81);
    let j = block.startup.statements.len() - 2;
    block.startup.statements[j] = assign(state("y"), Expression::Ref(cell(1)), 81);
    lower_algorithm_block(&package(block), binary32()).unwrap();
}

#[test]
fn startup_carries_a_first_output_write_out_of_a_loop_and_saturates_it() {
    use rumoca_ir_solve::SolveBlockMethodKind;
    let mut block = controller();
    block.startup.statements[4] = at(
        Statement::for_loop(ForLoop::new(
            Some(Name::ident("i")),
            Expression::Integer(1),
            None,
            Expression::Integer(2),
            vec![assign(state("y"), sref("u"), 16)],
        )),
        15,
    );
    let root = lower_algorithm_block(&package(block), binary64()).unwrap();
    for (u, expected) in [(2.0, 2.0_f64), (70.0, 50.0), (-60.0, -50.0)] {
        let mut state = vec![None; root.slots().len()];
        state[0] = Some(real64(u));
        state[2] = Some(real64(1.0));
        state[3] = Some(real64(0.01));
        rumoca_eval_solve::eval_algorithm_method(&root, SolveBlockMethodKind::Startup, &mut state)
            .unwrap();
        assert_eq!(
            solve_bits(state[1].as_ref()),
            Bits::Real(expected.to_bits())
        );
    }
}
