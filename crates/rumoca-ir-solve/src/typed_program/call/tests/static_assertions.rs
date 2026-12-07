use super::*;
use crate::SolveCompareOperator;

#[test]
fn a_literal_index_must_pass_both_the_guard_and_the_checked_read() {
    for (index, expected) in [(1, true), (0, false), (3, false)] {
        let profile = profile();
        let mut table = SolvePureCallTable::builder(profile);
        let index_type =
            SolveValueType::tensor(SolveScalarType::integer(profile), vec![1]).unwrap();
        let data_type = SolveValueType::tensor(SolveScalarType::real(profile), vec![2]).unwrap();
        let output =
            SolvePureCallOutput::result(SolveValueType::scalar(SolveScalarType::real(profile)));
        let child = table
            .add_owner(
                identity(50_001),
                vec![index_type, data_type.clone()],
                vec![output.clone(), SolvePureCallOutput::assertion_predicate()],
                span(0),
                |body, inputs, outputs| {
                    let indices = body.load(inputs[0], span(1))?;
                    let index = body.project_element(indices, vec![0], span(2))?;
                    let zero = body.constant(SolveValue::integer(profile, 0).unwrap(), span(3))?;
                    let guard =
                        body.compare(SolveCompareOperator::Greater, index, zero, span(4))?;
                    let assertion = body.assertion_output(1, span(5))?;
                    body.check_assertion(assertion, guard, &[], span(6), |_, _, _| Ok(()))?;
                    let values = body.load(inputs[1], span(7))?;
                    let result = body.project_element_dynamic(values, &[index], span(8))?;
                    body.store(outputs[0], result, span(9))?;
                    body.store(outputs[1], guard, span(10))
                },
            )
            .unwrap();
        let outer = table
            .add_owner(
                identity(50_002),
                vec![data_type],
                vec![output, SolvePureCallOutput::assertion_predicate()],
                span(0),
                |body, inputs, outputs| {
                    let index =
                        body.constant(SolveValue::integer(profile, index).unwrap(), span(11))?;
                    let indices = body.construct_aggregate(&[index], vec![1], span(12))?;
                    let values = body.load(inputs[0], span(13))?;
                    let call = body.emit_call(child, &[indices, values], span(14))?;
                    let assertion = body.assertion_output(1, span(15))?;
                    body.forward_assertion(&call, 1, assertion, span(16))?;
                    body.store(outputs[0], call.registers()[0], span(17))?;
                    body.store(outputs[1], call.registers()[1], span(18))
                },
            )
            .unwrap();
        let child = table.call_site(child).unwrap();
        let outer = table.call_site(outer).unwrap();
        assert!(!table.assertions_always_pass(&child));
        assert_eq!(table.assertions_always_pass(&outer), expected);
    }
}

#[test]
fn an_unknown_branch_passes_only_when_both_arms_prove_the_predicate() {
    for (false_arm, expected) in [(true, true), (false, false)] {
        let profile = profile();
        let mut table = SolvePureCallTable::builder(profile);
        let boolean = SolveValueType::scalar(SolveScalarType::Boolean);
        let owner = table
            .add_owner(
                identity(50_003),
                vec![boolean.clone()],
                vec![SolvePureCallOutput::assertion_predicate()],
                span(0),
                |body, inputs, outputs| {
                    let condition = body.load(inputs[0], span(1))?;
                    let predicate = body.conditional(
                        condition,
                        &[],
                        vec![boolean.clone()],
                        span(2),
                        |arm, _, outputs| {
                            let value = arm.constant(SolveValue::boolean(true), span(3))?;
                            arm.store(outputs[0], value, span(4))
                        },
                        |arm, _, outputs| {
                            let value = arm.constant(SolveValue::boolean(false_arm), span(5))?;
                            arm.store(outputs[0], value, span(6))
                        },
                    )?[0];
                    let assertion = body.assertion_output(0, span(7))?;
                    body.check_assertion(assertion, predicate, &[], span(8), |_, _, _| Ok(()))?;
                    body.store(outputs[0], predicate, span(9))
                },
            )
            .unwrap();
        let site = table.call_site(owner).unwrap();
        assert_eq!(
            table.assertions_always_pass(&site),
            expected,
            "false arm {false_arm}"
        );
    }
}
