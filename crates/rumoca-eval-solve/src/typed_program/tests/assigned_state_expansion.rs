//! Scalar expansion of a function body that holds assigned states gives the
//! values the typed evaluator gives, whether each presence is known at
//! expansion time or only at run time.
use super::*;
use rumoca_ir_solve::{LinearOp, ScalarProgramBlock};

/// What the top owner returns, in order.
const OUTPUTS: [&str; 8] = [
    "the selected arm's value",
    "the fold over a captured state",
    "a present state is present",
    "a present and an absent state are not all present",
    "the callee saw the absent state it was handed",
    "the state the callee returned is present",
    "the selected arm published a present state",
    "the captured state and the published one are both present",
];

/// Where the assigned conditional reads its condition from.
#[derive(Clone, Copy)]
enum Branch {
    /// A presence that is true at expansion time.
    KnownTrue,
    /// A presence that is false at expansion time.
    KnownFalse,
    /// A comparison of the input, known only at run time.
    RunTime,
}

fn counted(upper: i64) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper,
            step: 1,
        }],
    }
}

/// An owner that reports whether the state it is handed is present, and
/// returns a present state of its own.
fn add_callee(
    table: &mut rumoca_ir_solve::SolvePureCallTableBuilder,
    arithmetic: SolveArithmeticProfile,
) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    table.add_owner_with_states(
        identity(1501),
        vec![],
        vec![SolvePureCallOutput::result(boolean)],
        (vec![real.clone()], vec![real]),
        span(1501),
        |builder, _, outputs, states| {
            let seen = builder.assigned_state_is_present(states[0], span(1502))?;
            builder.store(outputs[0], seen, span(1503))?;
            let one = builder.constant(SolveValue::real(arithmetic, 1.0), span(1504))?;
            let fresh = builder.present_assigned_state(one, span(1505))?;
            builder.store_assigned_state(0, fresh, span(1506))
        },
    )
}

fn states_table(branch: Branch) -> SolvePureCallTable {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
    let constant = move |value: f64| SolveValue::real(arithmetic, value);
    SolvePureCallTable::construct(arithmetic, |table| {
        let callee = add_callee(table, arithmetic)?;
        let mut results = vec![SolvePureCallOutput::result(real.clone()); 2];
        results.extend(vec![SolvePureCallOutput::result(boolean.clone()); 6]);
        table.add_owner(
            identity(1502),
            vec![real.clone()],
            results,
            span(1510),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1511))?;
                let present = builder.present_assigned_state(x, span(1512))?;
                let absent = builder.absent_assigned_state(real.clone(), span(1513))?;
                let is_present = builder.assigned_state_is_present(present, span(1514))?;
                let all = builder.assigned_states_all_present(&[present, absent], span(1515))?;
                let call =
                    builder.emit_call_with_arguments(callee, &[], (&[absent], &[]), span(1516))?;
                let returned = builder.assigned_state_is_present(call.states()[0], span(1517))?;
                let condition = match branch {
                    Branch::KnownTrue => is_present,
                    Branch::KnownFalse => all,
                    Branch::RunTime => {
                        let zero = builder.constant(constant(0.0), span(1518))?;
                        builder.compare(SolveCompareOperator::Greater, x, zero, span(1519))?
                    }
                };
                let (values, states) = builder.conditional_assigned(
                    condition,
                    (&[x], &[present]),
                    (vec![real.clone()], vec![real.clone()]),
                    span(1520),
                    |arm, inputs, states, outputs| {
                        let value = arm.load(inputs[0], span(1521))?;
                        let two = arm.constant(constant(2.0), span(1522))?;
                        let doubled =
                            arm.binary(SolveBinaryOperator::Multiply, value, two, span(1523))?;
                        arm.store(outputs[0], doubled, span(1524))?;
                        arm.store_assigned_state(0, states[0], span(1525))
                    },
                    |arm, inputs, _, outputs| {
                        let value = arm.load(inputs[0], span(1526))?;
                        let three = arm.constant(constant(3.0), span(1527))?;
                        let tripled =
                            arm.binary(SolveBinaryOperator::Multiply, value, three, span(1528))?;
                        arm.store(outputs[0], tripled, span(1529))?;
                        let none = arm.absent_assigned_state(real.clone(), span(1530))?;
                        arm.store_assigned_state(0, none, span(1531))
                    },
                )?;
                let published = builder.assigned_state_is_present(states[0], span(1532))?;
                let both =
                    builder.assigned_states_all_present(&[present, states[0]], span(1542))?;
                // Adds one per pass while the captured state is present.
                let folded = builder.fold_with_assigned(
                    counted(3),
                    &[x],
                    &[],
                    &[present],
                    span(1533),
                    |pass, states, carried, _, _, outputs| {
                        let value = pass.load(carried[0], span(1534))?;
                        let present = pass.assigned_state_is_present(states[0], span(1535))?;
                        let one = pass.constant(constant(1.0), span(1536))?;
                        let zero = pass.constant(constant(0.0), span(1537))?;
                        let step = pass.select(present, one, zero, span(1538))?;
                        let next =
                            pass.binary(SolveBinaryOperator::Add, value, step, span(1539))?;
                        pass.store(outputs[0], next, span(1540))
                    },
                )?;
                let stored = [
                    values[0],
                    folded[0],
                    is_present,
                    all,
                    call.registers()[0],
                    returned,
                    published,
                    both,
                ];
                for (output, value) in outputs.iter().zip(stored) {
                    builder.store(*output, value, span(1541))?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// One row per output of the top owner: the call on `y[0]`, then that output.
fn rows(table: &SolvePureCallTable) -> Vec<Vec<LinearOp>> {
    (0..OUTPUTS.len() as u32)
        .map(|output| {
            vec![
                LinearOp::LoadY { dst: 0, index: 0 },
                LinearOp::PureCall {
                    dst_start: 1,
                    input_starts: vec![0].into_boxed_slice(),
                    site: table.owners()[1].call_site(),
                },
                LinearOp::StoreOutput { src: 1 + output },
            ]
        })
        .collect()
}

fn evaluate(table: &SolvePureCallTable, rows: Vec<Vec<LinearOp>>, x: f64) -> Vec<f64> {
    let count = rows.len();
    let block = ScalarProgramBlock::with_output_indices(
        rows,
        vec![span(1550); count],
        (0..count).collect(),
    )
    .unwrap();
    let mut output = vec![f64::NAN; count];
    crate::eval_scalar_program_block_with_context(
        &block,
        &[x],
        &[],
        0.0,
        crate::RowEvalContext {
            pure_calls: Some(table),
            ..Default::default()
        },
        &mut output,
    )
    .unwrap();
    output
}

#[test]
fn states_with_known_presence_expand_to_the_evaluator_s_values() {
    // The true arm doubles the input and publishes the present state; the
    // false arm triples it and publishes an absent one.
    for (branch, factor, published) in [
        (Branch::KnownTrue, 2.0, 1.0),
        (Branch::KnownFalse, 3.0, 0.0),
    ] {
        let table = states_table(branch);
        let original = rows(&table);
        let expanded = original
            .iter()
            .map(|row| {
                crate::lower_scalar_ops(row, Some(&table), crate::AssertionLowering::TypedCall)
                    .expect("the states expand")
            })
            .collect::<Vec<_>>();
        assert!(
            expanded
                .iter()
                .flatten()
                .all(|op| !matches!(op, LinearOp::PureCall { .. })),
            "the expansion holds no call"
        );
        for x in [-1.5, 0.0, 4.0] {
            let expected = [
                factor * x,
                x + 3.0,
                1.0,
                0.0,
                0.0,
                1.0,
                published,
                published,
            ];
            assert_eq!(
                evaluate(&table, original.clone(), x),
                expected,
                "typed evaluator, x = {x}: {OUTPUTS:?}"
            );
            assert_eq!(
                evaluate(&table, expanded.clone(), x),
                expected,
                "scalar expansion, x = {x}: {OUTPUTS:?}"
            );
        }
    }
}

/// On a run-time condition both arms become regions of one selected
/// operation, and the state they publish has a presence known only at run
/// time: present where the true arm ran, absent where the false arm ran.
#[test]
fn a_run_time_assigned_conditional_expands_to_one_selected_operation() {
    let table = states_table(Branch::RunTime);
    let original = rows(&table);
    let expanded = original
        .iter()
        .map(|row| {
            crate::lower_scalar_ops(row, Some(&table), crate::AssertionLowering::TypedCall)
                .expect("the branch expands")
        })
        .collect::<Vec<_>>();
    let selected = |row: &Vec<LinearOp>| {
        row.iter()
            .filter(|op| matches!(op, LinearOp::FunctionConditional { .. }))
            .count()
    };
    assert!(expanded.iter().all(|row| {
        !row.iter().any(|op| matches!(op, LinearOp::PureCall { .. })) && selected(row) <= 1
    }));
    // The rows of the branch's value and of both presences keep the branch.
    for output in [0, 6, 7] {
        assert_eq!(selected(&expanded[output]), 1, "{}", OUTPUTS[output]);
    }
    for (x, factor, published) in [
        (4.0, 2.0, 1.0),
        (0.5, 2.0, 1.0),
        (0.0, 3.0, 0.0),
        (-4.0, 3.0, 0.0),
    ] {
        let expected = [
            factor * x,
            x + 3.0,
            1.0,
            0.0,
            0.0,
            1.0,
            published,
            published,
        ];
        assert_eq!(
            evaluate(&table, original.clone(), x),
            expected,
            "typed evaluator, x = {x}: {OUTPUTS:?}"
        );
        assert_eq!(
            evaluate(&table, expanded.clone(), x),
            expected,
            "scalar expansion, x = {x}: {OUTPUTS:?}"
        );
    }
}
