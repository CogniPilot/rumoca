// SPDX-License-Identifier: Apache-2.0
//! Static call sharing retains logical identities and exact argument versions.

use super::*;
use rumoca_eval_solve::{TypedValue, eval_algorithm_method};
use rumoca_ir_galec::package::{InlinePolicy, StaticCallSource};

fn repeated() -> Block {
    let mut block = Block::new(n("Repeated"));
    let pair = |name| dims(real_decl(n(name)), &[2]);
    let mut helper = user_function(
        "pair",
        &["x", "k"],
        &["y"],
        vec![plain(
            local("y"),
            Expression::Array(vec![lref("x"), bin(BinaryOp::Mul, lref("x"), lref("k"))]),
        )],
    );
    helper.parameters[2].decl = pair("y");
    block.protected_functions.push(helper);
    block.interface.push(InterfaceVariable {
        kind: InterfaceKind::Input,
        decl: real_decl(n("scale")),
        start: None,
    });
    for (name, seed) in [("a", 0.0), ("b", -0.0), ("c", 0.0), ("d", 3.0)] {
        block.interface.push(InterfaceVariable {
            kind: InterfaceKind::Output,
            decl: pair(name),
            start: None,
        });
        block
            .initialize_states_and_outputs
            .statements
            .push(plain(state(name), Expression::Array(vec![r(0.0), r(0.0)])));
        let value = if name == "a" {
            // The projection materializes a one-result call as a tuple
            // assignment, even though Algorithm Code prints it as ordinary :=.
            block.do_step.locals.push(pair("stage"));
            block
                .do_step
                .statements
                .push(Spanned::dummy(Statement::MultiAssignment {
                    targets: vec![local("stage")],
                    call: FunctionCall {
                        function: n("pair"),
                        arguments: vec![r(seed), sref("scale")],
                    },
                }));
            lref("stage")
        } else {
            builtin_call("pair", vec![r(seed), sref("scale")])
        };
        block.do_step.statements.push(plain(state(name), value));
    }
    block
}

fn projection(mut block: Block) -> AlgorithmCodePackage {
    respan(&mut block);
    let source = package(block);
    let helpers = &source.block().protected_functions;
    AlgorithmCodePackage::construct_projection(
        source.block().clone(),
        source.variable_nominals().to_vec(),
        "clockSamplePeriod1",
        EmissionPolicy {
            inline: InlinePolicy::All,
            ..EmissionPolicy::reviewable()
        },
        helpers
            .iter()
            .enumerate()
            .map(|(ordinal, helper)| StaticCallSource {
                ordinal,
                specialization: u32::try_from(ordinal).unwrap(),
                name: helper.name.clone(),
                span: helper.span,
                inline: rumoca_core::InlineAnnotation::Unstated,
            })
            .collect(),
    )
    .unwrap()
}

fn run(block: &SolveAlgorithmBlock) -> Vec<Option<TypedValue>> {
    let mut slots = vec![None; block.slots().len()];
    for method in SolveBlockMethodKind::ALL {
        if method == SolveBlockMethodKind::DoStep {
            slots[0] = Some(real64(2.0));
        }
        eval_algorithm_method(block, method, &mut slots).unwrap();
    }
    slots
}

#[test]
fn static_calls_share_only_identical_seeds_and_preserve_slot_order_and_identity() {
    let source = projection(repeated());
    let solve = lower_algorithm_block(&source, binary64()).unwrap();
    let calls = solve.shared_calls();
    assert_eq!(calls.len(), 4);
    for (i, first) in [0, 1, 0, 3].into_iter().enumerate() {
        assert_eq!(calls[i].0, "pair");
        let statement = [0, 2, 3, 4][i];
        assert_eq!(
            calls[i].1,
            source.block().do_step.statements[statement].span
        );
        assert_eq!(calls[i].2, first);
    }
    let portable = source
        .clone()
        .with_emission_policy(source.emission_policy());
    assert!(!solve.refines_package(&portable));
    let original = lower_algorithm_block(&portable, binary64()).unwrap();
    assert!(original.shared_calls().is_empty());
    assert_eq!(
        solve.logical_program().digest().unwrap(),
        original.digest().unwrap()
    );
    assert_eq!(solve.logical_program().functions().owners().len(), 1);
    assert!(solve.functions().owners().is_empty());
    let outputs = run(&solve);
    assert_eq!(outputs, run(&original));
    for (slot, x) in outputs[1..5].iter().zip([0.0, -0.0, 0.0, 3.0]) {
        assert_eq!(slot.as_ref().unwrap(), &real_tensor(&[x, x * 2.0], vec![2]));
    }
}

#[test]
fn effects_and_boundary_ranges_retain_the_checked_call_path() {
    let mut effect = repeated();
    effect.protected_functions[0]
        .statements
        .push(Spanned::dummy(Statement::Signal(vec![
            rumoca_ir_galec::ast::Identifier::new("INVALID_ARGUMENT"),
        ])));
    let mut limited = repeated();
    limited.interface[0].decl = ranged(real_decl(n("scale")), -1.0, 1.0);
    for block in [effect, limited] {
        let source = projection(block);
        assert!(source.permits_static_call_fusion());
        let solve = lower_algorithm_block(&source, binary64()).unwrap();
        assert!(solve.shared_calls().is_empty());
        assert_eq!(solve.functions().owners().len(), 1);
    }
}

#[test]
fn replay_includes_nested_occurrences_even_when_the_outer_call_is_shared() {
    let mut block = repeated();
    let mut inner = block.protected_functions[0].clone();
    inner.name = n("innerPair");
    block.protected_functions[0].statements = vec![plain(
        local("y"),
        builtin_call("innerPair", vec![lref("x"), lref("k")]),
    )];
    block.protected_functions.push(inner);
    let source = projection(block);
    let solve = lower_algorithm_block(&source, binary64()).unwrap();
    let reps: Vec<_> = solve.shared_calls().iter().map(|c| c.2).collect();
    assert_eq!(reps, [0, 1, 2, 3, 0, 1, 6, 7]);
    assert_eq!(run(&solve), run(solve.logical_program()));
}

#[test]
fn a_live_reduction_is_not_coordinate_scaffolding() {
    let mut block = repeated();
    let y = || {
        Reference::Local(RefPart {
            name: n("y"),
            subscripts: vec![Expression::Integer(1)],
            span: span(700),
        })
    };
    block.protected_functions[0]
        .statements
        .push(Spanned::dummy(Statement::for_loop(ForLoop::new(
            Some(n("i")),
            Expression::Integer(1),
            None,
            Expression::Integer(2),
            vec![plain(
                y(),
                bin(BinaryOp::Add, Expression::Ref(y()), lref("x")),
            )],
        ))));
    let source = projection(block);
    let solve = lower_algorithm_block(&source, binary64()).unwrap();
    assert!(solve.shared_calls().is_empty());
}

#[test]
fn conditional_finiteness_replays_only_on_the_matching_checked_step() {
    let source = projection(repeated());
    let narrow = lower_algorithm_block(&source, binary32()).unwrap();
    let wide = lower_algorithm_block(&source, binary64()).unwrap();
    let report = narrow.finite_step_certificate(Some(125)).unwrap();
    assert!(report.contains(" mul "));
    assert!(narrow.finite_step_certificate(None).is_none());
    assert!(narrow.finite_step_certificate(Some(126)).is_none());
    assert!(wide.finite_step_certificate(Some(126)).is_some());
    assert_eq!(
        narrow
            .replay_finite_step_certificate(Some(125), &report)
            .as_ref(),
        Some(&report)
    );
    assert!(
        narrow
            .replay_finite_step_certificate(None, &report)
            .is_none()
    );
    assert!(
        narrow
            .replay_finite_step_certificate(Some(124), &report)
            .is_none()
    );
    assert!(
        wide.replay_finite_step_certificate(Some(125), &report)
            .is_none()
    );
    for bad in [
        report.replace(" mul ", " div "),
        report.replace(" 127\n", " 126\n"),
        report.replace(" 127\n", " 65535\n"),
        report.trim_end().to_owned(),
    ] {
        assert!(
            narrow
                .replay_finite_step_certificate(Some(125), &bad)
                .is_none()
        );
    }
    let portable = source
        .clone()
        .with_emission_policy(source.emission_policy());
    let fallback = lower_algorithm_block(&portable, binary32()).unwrap();
    assert!(fallback.finite_step_certificate(Some(0)).is_none());
    assert!(
        fallback
            .replay_finite_step_certificate(Some(125), &report)
            .is_none()
    );
}

#[test]
fn deployed_resources_cover_all_methods_and_only_the_deployed_slice() {
    let source = projection(repeated());
    let block = lower_algorithm_block(&source, binary64()).unwrap();
    let report = block.deployed_resource_certificate().unwrap();
    let methods: Vec<_> = report
        .lines()
        .filter(|l| l.starts_with("method "))
        .collect();
    assert_eq!(methods.len(), 6);
    // 1 clock, 1 input, 4 paired outputs, 6 status slots. No deployed step locals.
    assert_eq!(methods[5].split_whitespace().nth(3), Some("16"));
    assert_eq!(
        report.lines().filter(|l| l.starts_with("axis ")).count(),
        16
    );
    assert!(
        block
            .replay_deployed_resource_certificate(&report)
            .is_some()
    );
    for bad in [
        report.replace("axis ", "unknown "),
        report.replace(" 16 ", " 1 "),
        report.trim_end().to_owned(),
    ] {
        assert!(block.replay_deployed_resource_certificate(&bad).is_none());
    }
    let portable = source
        .clone()
        .with_emission_policy(source.emission_policy());
    let original = lower_algorithm_block(&portable, binary64()).unwrap();
    assert!(
        original
            .replay_deployed_resource_certificate(&report)
            .is_none()
    );
    let mut nested = repeated();
    nested
        .initialize_states_and_outputs
        .statements
        .push(Spanned::dummy(Statement::for_loop(ForLoop::new(
            Some(n("i")),
            Expression::Integer(1),
            None,
            Expression::Integer(2),
            vec![plain(element("a", vec![lref("i")]), r(0.0))],
        ))));
    let nested = lower_algorithm_block(&projection(nested), binary64()).unwrap();
    assert!(!nested.shared_calls().is_empty());
    assert!(nested.deployed_resource_certificate().is_none());
}

#[test]
fn quoted_status_names_bind_the_output_and_never_the_implicit_bit() {
    let mut block = Block::new(n("StatusNames"));
    for (index, (_, name)) in SIGNALS.iter().enumerate() {
        let label = format!("ErrorSignalStatus.{name}");
        let mut variable = decl(ScalarType::Boolean, "outputValue", 100 + index);
        variable.name = Name::quoted(&label);
        block.interface.push(InterfaceVariable {
            kind: InterfaceKind::Output,
            decl: variable,
            start: None,
        });
        block.initialize_states_and_outputs.statements.push(assign(
            stateq(&label),
            Expression::Bool(false),
            200 + index,
        ));
        block
            .do_step
            .statements
            .push(assign(stateq(&label), Expression::Bool(true), 300 + index));
    }
    respan(&mut block);
    let solve = lower_algorithm_block(&package(block), binary32()).unwrap();
    let mut slots = vec![None; solve.slots().len()];
    for method in SolveBlockMethodKind::ALL {
        eval_algorithm_method(&solve, method, &mut slots).unwrap();
    }
    for (d, x) in solve.slots().iter().zip(slots) {
        match d.storage() {
            SolveStorageClass::Output => assert_eq!(x, Some(boolean(true))),
            SolveStorageClass::SignalStatus => assert_eq!(x, Some(boolean(false))),
            _ => {}
        }
    }
}

#[test]
fn terminal_publication_preserves_live_signed_seeds_and_requires_permission() {
    use rumoca_ir_solve::SolveOperation;
    let source = projection(repeated());
    let deployed = lower_algorithm_block(&source, binary32()).unwrap();
    let plan = deployed.terminal_plan().unwrap();
    let init = deployed.terminal_initialization_plan().unwrap();
    assert!(init.scratch_free && plan.scratch_free);
    assert_eq!(init.direct, plan.direct);
    assert_eq!(plan.direct, [1, 2, 3, 4]);
    assert_eq!(plan.normal_status, 0);
    let ops = deployed.do_step().program().operations();
    assert_eq!(plan.operations.len(), ops.len());
    assert!(plan.elided.windows(2).all(|w| w[0] < w[1]));
    let mut cells = Vec::new();
    for (op, action) in ops.iter().zip(&plan.operations) {
        match op.operation() {
            SolveOperation::UpdateElement {
                destination, value, ..
            } => {
                assert!(plan.elided.contains(&destination.index()));
                assert!(!plan.elided.contains(&value.index()));
                let Some(Action::Cell { slot, indices }) = action else {
                    panic!("missing direct cell")
                };
                assert_eq!(*slot, 1 + cells.len() / 2);
                assert_eq!(indices.as_slice(), &[cells.len() % 2]);
                cells.push(*value);
            }
            SolveOperation::Binary { lhs, rhs, .. } => {
                assert!(action.is_none());
                assert!(!plan.elided.contains(&lhs.index()));
                assert!(!plan.elided.contains(&rhs.index()));
            }
            SolveOperation::Store { .. } => assert_eq!(action.as_ref(), Some(&Action::Skip)),
            _ => {}
        }
    }
    assert_eq!(cells.len(), 8);
    assert_eq!(cells[..2], cells[4..6]);
    assert_ne!(cells[0], cells[2]);
    let portable = source
        .clone()
        .with_emission_policy(source.emission_policy());
    let fallback = lower_algorithm_block(&portable, binary32()).unwrap();
    assert!(fallback.terminal_plan().is_none());
    assert!(fallback.terminal_initialization_plan().is_none());
}
