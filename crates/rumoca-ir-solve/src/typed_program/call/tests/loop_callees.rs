use super::super::sites::LOOP_CALLEE_OPERATIONS;
use super::*;
use crate::SolveBinaryOperator;

fn real() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(profile()))
}

fn index_domain() -> rumoca_core::StructuredIndexDomain {
    rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: 3,
            step: 1,
        }],
    }
}

/// An owner `y = x + x` with `extra` more additions, and a loop of its own
/// when `with_map`.
fn add_callee(
    table: &mut SolvePureCallTableBuilder,
    id: u64,
    extra: usize,
    with_map: bool,
) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
    table.add_owner(
        identity(id),
        vec![real()],
        vec![SolvePureCallOutput::result(real())],
        span(0),
        |builder, inputs, outputs| {
            let x = builder.load(inputs[0], span(1))?;
            let mut y = builder.binary(SolveBinaryOperator::Add, x, x, span(2))?;
            for _ in 0..extra {
                y = builder.binary(SolveBinaryOperator::Add, y, x, span(3))?;
            }
            if with_map {
                let mapped = builder.map(
                    index_domain(),
                    &[y],
                    real(),
                    span(4),
                    |region, captures, _binders, output| {
                        let y = region.load(captures[0], span(5))?;
                        region.store(output, y, span(6))
                    },
                )?;
                let _ = mapped;
            }
            builder.store(outputs[0], y, span(7))
        },
    )
}

/// A caller of `callee`: at the top level, or inside a map body.
fn add_caller(
    table: &mut SolvePureCallTableBuilder,
    id: u64,
    callee: SolvePureCallOwnerId,
    in_loop: bool,
) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
    table.add_owner(
        identity(id),
        vec![real()],
        vec![SolvePureCallOutput::result(real())],
        span(10),
        |builder, inputs, outputs| {
            let x = builder.load(inputs[0], span(11))?;
            if in_loop {
                let mapped = builder.map(
                    index_domain(),
                    &[x],
                    real(),
                    span(12),
                    |region, captures, _binders, output| {
                        let x = region.load(captures[0], span(13))?;
                        let called = region.call(callee, &[x], span(14))?;
                        region.store(output, called[0], span(15))
                    },
                )?;
                let _ = mapped;
                builder.store(outputs[0], x, span(16))
            } else {
                let called = builder.call(callee, &[x], span(17))?;
                builder.store(outputs[0], called[0], span(18))
            }
        },
    )
}

fn placed(extra: usize, with_map: bool, in_loop: bool) -> Vec<bool> {
    SolvePureCallTable::construct(profile(), |table| {
        let callee = add_callee(table, 1, extra, with_map)?;
        add_caller(table, 2, callee, in_loop)?;
        Ok(())
    })
    .unwrap()
    .loop_callees()
    .into_iter()
    .map(SolveLoopCallee::placed_at_calls)
    .collect()
}

/// A short owner called inside a loop is placed at its call sites; its
/// caller, which holds the loop, is not.
#[test]
fn a_short_owner_called_in_a_loop_is_placed_at_its_calls() {
    assert_eq!(placed(0, false, true), vec![true, false]);
}

/// Only a loop makes a call repeat: a call at the top level places nothing.
#[test]
fn an_owner_called_only_outside_loops_keeps_its_call() {
    assert_eq!(placed(0, false, false), vec![false, false]);
}

/// Only size bounds placement: a short owner with a loop of its own is
/// placed, its loop nested in the caller's.
#[test]
fn a_short_owner_with_a_loop_of_its_own_is_placed() {
    assert_eq!(placed(0, true, true), vec![true, false]);
}

/// The operation bound: load, `LOOP_CALLEE_OPERATIONS - 3` additions and
/// the store is placed; one more addition is not.
#[test]
fn an_owner_over_the_operation_bound_keeps_its_call() {
    let at_bound = LOOP_CALLEE_OPERATIONS - 3;
    assert_eq!(placed(at_bound, false, true), vec![true, false]);
    assert_eq!(placed(at_bound + 1, false, true), vec![false, false]);
}

/// A call in the body of an owner placed in a loop repeats with that loop:
/// the callee of a placed owner is called in a loop too, even from that
/// owner's top level.
#[test]
fn a_callee_of_a_placed_owner_is_called_in_its_loop() {
    let callees = SolvePureCallTable::construct(profile(), |table| {
        let inner = add_callee(table, 1, LOOP_CALLEE_OPERATIONS, false)?;
        let placed = add_caller(table, 2, inner, false)?;
        add_caller(table, 3, placed, true)?;
        Ok(())
    })
    .unwrap()
    .loop_callees();
    let called: Vec<bool> = callees.iter().map(|callee| callee.called_in_loop).collect();
    assert_eq!(called, vec![true, true, false]);
    let placed: Vec<bool> = callees
        .into_iter()
        .map(SolveLoopCallee::placed_at_calls)
        .collect();
    assert_eq!(
        placed,
        vec![false, true, false],
        "the inner owner is over the operation bound"
    );
}

/// A recursive owner is never placed, however short and wherever it is
/// called: a C printer cannot force a call to itself inline.
#[test]
fn a_recursive_owner_called_in_a_loop_keeps_its_call() {
    let callees = SolvePureCallTable::construct(profile(), |table| {
        let member = SolveRecursiveMember::new(
            identity(1),
            vec![real()],
            vec![SolvePureCallOutput::result(real())],
            span(20),
        );
        let ids = table.add_recursive_group(vec![member], |_, ids, b, inputs, outputs| {
            let x = b.load(inputs[0], span(21))?;
            let called = b.call(ids[0], &[x], span(22))?;
            b.store(outputs[0], called[0], span(23))
        })?;
        add_caller(table, 2, ids[0], true)?;
        Ok(())
    })
    .unwrap()
    .loop_callees();
    assert_eq!(
        callees[0],
        SolveLoopCallee {
            called_in_loop: false,
            short_body: false,
        },
        "the recursive owner"
    );
    assert!(!callees.into_iter().any(SolveLoopCallee::placed_at_calls));
}
