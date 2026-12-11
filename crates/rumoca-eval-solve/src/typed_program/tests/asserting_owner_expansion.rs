//! Scalar expansion of a function that asserts: with its predicates
//! published, the call's registers hold the typed evaluator's values and its
//! predicate, also in a row that reads only the value.
use super::*;
use crate::AssertionLowering;
use rumoca_ir_solve::{LinearOp, ScalarProgramBlock, SolveAssertionLevel};

/// The register the call writes its value to; its predicate follows.
const VALUE: u32 = 1;
const PREDICATE: u32 = 2;

/// Where the branch that assigns the state reads its condition from.
#[derive(Clone, Copy)]
enum Branch {
    /// A presence that is false at expansion time: the state is never assigned.
    KnownFalse,
    /// `x > 0`, known only at run time.
    RunTime,
}

/// One owner: `s := 2 * x` only where the branch is taken, then an asserted
/// read of `s`. Its outputs are the value read and the assertion's predicate.
fn asserting_table(branch: Branch) -> SolvePureCallTable {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let constant = move |value: f64| SolveValue::real(arithmetic, value);
    SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(1601),
            vec![real.clone()],
            vec![
                SolvePureCallOutput::result(real.clone()),
                SolvePureCallOutput::assertion_predicate_at_level(SolveAssertionLevel::Error),
            ],
            span(1601),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1602))?;
                let condition = match branch {
                    Branch::KnownFalse => {
                        let never = builder.absent_assigned_state(real.clone(), span(1603))?;
                        builder.assigned_state_is_present(never, span(1604))?
                    }
                    Branch::RunTime => {
                        let zero = builder.constant(constant(0.0), span(1605))?;
                        builder.compare(SolveCompareOperator::Greater, x, zero, span(1606))?
                    }
                };
                let (_, states) = builder.conditional_assigned(
                    condition,
                    (&[x], &[]),
                    (vec![], vec![real.clone()]),
                    span(1607),
                    |arm, inputs, _, _| {
                        let value = arm.load(inputs[0], span(1608))?;
                        let two = arm.constant(constant(2.0), span(1609))?;
                        let doubled =
                            arm.binary(SolveBinaryOperator::Multiply, value, two, span(1610))?;
                        let assigned = arm.present_assigned_state(doubled, span(1611))?;
                        arm.store_assigned_state(0, assigned, span(1612))
                    },
                    |arm, _, _, _| {
                        let none = arm.absent_assigned_state(real.clone(), span(1613))?;
                        arm.store_assigned_state(0, none, span(1614))
                    },
                )?;
                let assertion = builder.assertion_output(1, span(1615))?;
                let (assigned, read) =
                    builder.require_assigned_states(assertion, &[states[0]], span(1616))?;
                builder.store(outputs[0], read[0], span(1617))?;
                builder.store(outputs[1], assigned, span(1618))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// The call on `y[0]`, then one of its registers as the row's output.
fn row(table: &SolvePureCallTable, output: u32) -> Vec<LinearOp> {
    vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::PureCall {
            dst_start: VALUE,
            input_starts: vec![0].into_boxed_slice(),
            site: table.owners()[0].call_site(),
        },
        LinearOp::StoreOutput { src: output },
    ]
}

fn evaluate(table: &SolvePureCallTable, row: Vec<LinearOp>, x: f64) -> f64 {
    let block =
        ScalarProgramBlock::with_output_indices(vec![row], vec![span(1650)], vec![0]).unwrap();
    let mut output = [f64::NAN];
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
    output[0]
}

/// The absent read: where the branch did not assign the state, the expansion
/// gives the evaluator's neutral value and a false predicate, and the row
/// that reads only the value still writes that predicate.
#[test]
fn a_value_row_publishes_the_predicate_of_its_asserted_read() {
    let table = asserting_table(Branch::RunTime);
    let lowered = |output| {
        crate::lower_scalar_ops(
            &row(&table, output),
            Some(&table),
            AssertionLowering::InlinePredicates,
        )
        .expect("the asserting call expands")
    };
    let value_row = lowered(VALUE);
    assert!(
        !value_row
            .iter()
            .any(|op| matches!(op, LinearOp::PureCall { .. })),
        "the expansion holds no call"
    );
    // The value row with its output redirected to the predicate register:
    // evaluating it reads what the value row itself wrote there.
    let mut predicate_of_value_row = value_row.clone();
    let Some(LinearOp::StoreOutput { src }) = predicate_of_value_row.last_mut() else {
        panic!("the row ends in its store");
    };
    *src = PREDICATE;
    for (x, value, predicate) in [(4.0, 8.0, 1.0), (0.0, 0.0, 0.0), (-1.5, 0.0, 0.0)] {
        assert_eq!(
            evaluate(&table, row(&table, VALUE), x),
            value,
            "evaluator's value, x = {x}"
        );
        assert_eq!(
            evaluate(&table, row(&table, PREDICATE), x),
            predicate,
            "evaluator's predicate, x = {x}"
        );
        assert_eq!(
            evaluate(&table, value_row.clone(), x),
            value,
            "expanded value, x = {x}"
        );
        assert_eq!(
            evaluate(&table, lowered(PREDICATE), x),
            predicate,
            "expanded predicate, x = {x}"
        );
        assert_eq!(
            evaluate(&table, predicate_of_value_row.clone(), x),
            predicate,
            "the value row's own predicate register, x = {x}"
        );
    }
}

/// Without published predicates nothing would report the assertion, so the
/// call stays typed and the row is not lowered.
#[test]
fn an_asserting_call_is_not_inlined_unless_its_predicates_are_published() {
    let table = asserting_table(Branch::RunTime);
    for output in [VALUE, PREDICATE] {
        assert!(
            crate::lower_scalar_ops(
                &row(&table, output),
                Some(&table),
                AssertionLowering::TypedCall
            )
            .is_none()
        );
    }
}

/// A read of a state that is absent at expansion time fails on every
/// evaluation: it is refused, not expanded to a predicate that is always false.
#[test]
fn a_read_of_a_state_known_absent_is_refused() {
    let table = asserting_table(Branch::KnownFalse);
    assert!(
        crate::lower_scalar_ops(
            &row(&table, VALUE),
            Some(&table),
            AssertionLowering::InlinePredicates
        )
        .is_none()
    );
}

/// A message value has no scalar form: an owner that publishes one stays a
/// typed call whatever the caller asked for.
#[test]
fn an_assertion_with_a_message_value_is_not_inlined() {
    let arithmetic = profile(SolveRealFormat::Binary64);
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let table = SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            identity(1602),
            vec![real.clone()],
            vec![
                SolvePureCallOutput::result(real.clone()),
                SolvePureCallOutput::assertion_predicate_at_level(SolveAssertionLevel::Error),
                SolvePureCallOutput::assertion_message_value(real.clone(), 1),
            ],
            span(1620),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(1621))?;
                let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span(1622))?;
                let positive =
                    builder.compare(SolveCompareOperator::Greater, x, zero, span(1623))?;
                let assertion = builder.assertion_output(1, span(1624))?;
                let message = builder.check_assertion(
                    assertion,
                    positive,
                    &[x],
                    span(1625),
                    |region, inputs, outputs| {
                        let value = region.load(inputs[0], span(1626))?;
                        region.store(outputs[0], value, span(1627))
                    },
                )?;
                builder.store(outputs[0], x, span(1628))?;
                builder.store(outputs[1], positive, span(1629))?;
                builder.store(outputs[2], message[0], span(1630))
            },
        )?;
        Ok(())
    })
    .unwrap();
    assert!(
        crate::lower_scalar_ops(
            &row(&table, VALUE),
            Some(&table),
            AssertionLowering::InlinePredicates
        )
        .is_none()
    );
}
