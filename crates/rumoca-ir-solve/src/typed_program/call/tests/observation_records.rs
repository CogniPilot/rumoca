use super::*;
use crate::SolveCompareOperator;

/// An owner returning its input, checking nothing.
fn plain(table: &mut SolvePureCallTableBuilder, id: u64) -> SolvePureCallOwnerId {
    let profile = profile();
    let real = SolveValueType::scalar(SolveScalarType::real(profile));
    table
        .add_owner(
            identity(id),
            vec![real.clone()],
            vec![SolvePureCallOutput::result(real)],
            span(0),
            |body, inputs, outputs| {
                let value = body.load(inputs[0], span(1))?;
                body.store(outputs[0], value, span(2))
            },
        )
        .unwrap()
}

/// An owner checking `input > 0`.
fn checking(table: &mut SolvePureCallTableBuilder, id: u64) -> SolvePureCallOwnerId {
    let profile = profile();
    let real = SolveValueType::scalar(SolveScalarType::real(profile));
    table
        .add_owner(
            identity(id),
            vec![real.clone()],
            vec![
                SolvePureCallOutput::result(real),
                SolvePureCallOutput::assertion_predicate(),
            ],
            span(0),
            |body, inputs, outputs| {
                let value = body.load(inputs[0], span(3))?;
                let zero = body.constant(SolveValue::real(profile, 0.0), span(4))?;
                let guard = body.compare(SolveCompareOperator::Greater, value, zero, span(5))?;
                let assertion = body.assertion_output(1, span(6))?;
                body.check_assertion(assertion, guard, &[], span(7), |_, _, _| Ok(()))?;
                body.store(outputs[0], value, span(8))?;
                body.store(outputs[1], guard, span(9))
            },
        )
        .unwrap()
}

/// An owner that checks nothing itself and calls `child`, forwarding the
/// child's predicate when it has one.
fn calling(
    table: &mut SolvePureCallTableBuilder,
    id: u64,
    child: SolvePureCallOwnerId,
    forwards: bool,
) -> SolvePureCallOwnerId {
    let profile = profile();
    let real = SolveValueType::scalar(SolveScalarType::real(profile));
    let mut outputs = vec![SolvePureCallOutput::result(real.clone())];
    if forwards {
        outputs.push(SolvePureCallOutput::assertion_predicate());
    }
    table
        .add_owner(
            identity(id),
            vec![real],
            outputs,
            span(0),
            |body, inputs, outputs| {
                let value = body.load(inputs[0], span(10))?;
                let call = body.emit_call(child, &[value], span(11))?;
                body.store(outputs[0], call.registers()[0], span(12))?;
                if forwards {
                    let assertion = body.assertion_output(1, span(13))?;
                    body.forward_assertion(&call, 1, assertion, span(14))?;
                    body.store(outputs[1], call.registers()[1], span(15))?;
                }
                Ok(())
            },
        )
        .unwrap()
}

/// Solve IR's observation records: an owner records when it checks an
/// assertion or calls one that does, through any chain of calls (an outer
/// owner without a check, calling an inner owner with one, still records);
/// a body that reaches no check does not.
#[test]
fn an_owner_records_only_when_some_call_chain_reaches_a_check() {
    let mut table = SolvePureCallTable::builder(profile());
    let leaf = plain(&mut table, 60_001);
    let checks = checking(&mut table, 60_002);
    let inner = calling(&mut table, 60_003, checks, true);
    let outer = calling(&mut table, 60_004, inner, true);
    let wraps_plain = calling(&mut table, 60_005, leaf, false);
    let table = table.finish();
    let records = table.observation_may_record();
    let record = |owner: SolvePureCallOwnerId| records[owner.index() as usize];
    assert!(!record(leaf), "a body with no check");
    assert!(record(checks), "a body with a check");
    assert!(record(inner), "one call away from a check");
    assert!(record(outer), "two calls away from a check");
    assert!(!record(wraps_plain), "a call to a body with no check");
}
