//! A fold carry whose transition keeps the carried value in the carry's own
//! storage is written in place: its frame has no staged copy, and the
//! issued storage layout marks the carry for the printer. Every other carry
//! keeps its staged copy.

use super::*;
use crate::{SolveFrameMemberKind, SolveUnaryOperator};

fn vector() -> SolveValueType {
    SolveValueType::tensor(SolveScalarType::real(profile()), vec![3]).unwrap()
}

fn real() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(profile()))
}

fn one_to_four() -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: 4,
            step: 1,
        }],
    }
}

/// Per fold operation: which carried outputs the issued layout writes in
/// place, as a printer reads them.
fn in_place(program: &TypedProgram) -> Vec<(usize, Vec<bool>)> {
    let layout = serde_json::to_value(program).unwrap()["storage_layout"].clone();
    layout["fold_in_place"]
        .as_array()
        .unwrap()
        .iter()
        .enumerate()
        .filter_map(|(operation, placed)| {
            let placed = placed.as_array()?;
            Some((
                operation,
                placed.iter().map(|one| one.as_bool().unwrap()).collect(),
            ))
        })
        .collect()
}

/// Per fold operation: for each carried output, the transition store the
/// issued layout names as writing the carry back unchanged.
fn unchanged(program: &TypedProgram) -> Vec<(usize, Vec<Option<u64>>)> {
    let layout = serde_json::to_value(program).unwrap()["storage_layout"].clone();
    layout["fold_unchanged"]
        .as_array()
        .unwrap()
        .iter()
        .enumerate()
        .filter_map(|(operation, stores)| {
            let stores = stores.as_array()?;
            Some((
                operation,
                stores.iter().map(serde_json::Value::as_u64).collect(),
            ))
        })
        .collect()
}

/// The staged positions the frame keeps for the fold at `operation` of the
/// top-level program (a nested program numbers its own operations).
fn staged(program: &TypedProgram, operation: usize) -> Vec<usize> {
    program
        .frame_layout()
        .unwrap()
        .members()
        .iter()
        .filter(|member| member.path().is_empty())
        .filter_map(|member| match member.kind() {
            SolveFrameMemberKind::FoldStaged {
                operation: fold,
                position,
            } if fold == operation => Some(position),
            _ => None,
        })
        .collect()
}

/// `v` from an input; `for i in 1:4 loop for j in 1:4 loop v[2] := 1.0;
/// end for; end for`; store `v`. The outer transition's result is the inner
/// fold's carry, which consumes the last read of the outer carried `v`, so
/// the outer carry is written in place and keeps no staged copy. (A single
/// sparse update of a carry is planned as sparse updates instead.)
#[test]
fn a_consumed_array_carry_is_written_in_place() {
    let program = TypedProgram::construct(profile(), |builder| {
        let input = builder.declare_slot(
            vector(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let output = builder.declare_slot(
            vector(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let initial = builder.load(input, span(2))?;
        let carried = builder.fold(
            one_to_four(),
            &[initial],
            &[],
            span(3),
            |region, carried, _, _, outputs| {
                let old = region.load(carried[0], span(4))?;
                let inner = region.fold(
                    one_to_four(),
                    &[old],
                    &[],
                    span(5),
                    |region, carried, _, _, outputs| {
                        let old = region.load(carried[0], span(6))?;
                        let index =
                            region.constant(SolveValue::integer(profile(), 2).unwrap(), span(7))?;
                        let value = region.constant(SolveValue::real(profile(), 1.0), span(8))?;
                        let updated = region.update_element(old, value, &[index], span(9))?;
                        region.store(outputs[0], updated, span(10))
                    },
                )?;
                region.store(outputs[0], inner[0], span(11))
            },
        )?;
        builder.store(output, carried[0], span(12))
    })
    .unwrap();
    assert_eq!(staged(&program, 1), Vec::<usize>::new());
    assert_eq!(in_place(&program), vec![(1, vec![true])]);
}

/// `(a, b) := (b with [2] = 1, a with [2] = 1)` each pass: each output
/// updates the other carry, so neither result may take its own carry's
/// storage. Both keep their staged copies.
#[test]
fn a_swap_keeps_both_staged_copies() {
    let program = TypedProgram::construct(profile(), |builder| {
        let input = builder.declare_slot(
            vector(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let first = builder.declare_slot(
            vector(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let second = builder.declare_slot(
            vector(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(2),
        )?;
        let a = builder.load(input, span(3))?;
        let b = builder.unary(SolveUnaryOperator::Negate, a, span(4))?;
        let carried = builder.fold(
            one_to_four(),
            &[a, b],
            &[],
            span(5),
            |region, carried, _, _, outputs| {
                let a = region.load(carried[0], span(6))?;
                let b = region.load(carried[1], span(7))?;
                let index = region.constant(SolveValue::integer(profile(), 2).unwrap(), span(8))?;
                let value = region.constant(SolveValue::real(profile(), 1.0), span(9))?;
                let next_a = region.update_element(b, value, &[index], span(10))?;
                let next_b = region.update_element(a, value, &[index], span(11))?;
                region.store(outputs[0], next_a, span(12))?;
                region.store(outputs[1], next_b, span(13))
            },
        )?;
        builder.store(first, carried[0], span(14))?;
        builder.store(second, carried[1], span(15))
    })
    .unwrap();
    assert_eq!(in_place(&program), vec![(2, vec![false, false])]);
    assert_eq!(staged(&program, 2), vec![0, 1]);
}

/// `v` is updated, then the old `v` is read again for a second output: the
/// update does not consume the last read of the carried value, so `v`
/// keeps its staged copy.
#[test]
fn an_old_value_read_after_the_update_keeps_the_staged_copy() {
    let program = TypedProgram::construct(profile(), |builder| {
        let input = builder.declare_slot(
            vector(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let first = builder.declare_slot(
            vector(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let second = builder.declare_slot(
            vector(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(2),
        )?;
        let v = builder.load(input, span(3))?;
        let w = builder.unary(SolveUnaryOperator::Negate, v, span(4))?;
        let carried = builder.fold(
            one_to_four(),
            &[v, w],
            &[],
            span(5),
            |region, carried, _, _, outputs| {
                let old = region.load(carried[0], span(6))?;
                let index = region.constant(SolveValue::integer(profile(), 2).unwrap(), span(7))?;
                let value = region.constant(SolveValue::real(profile(), 1.0), span(8))?;
                let updated = region.update_element(old, value, &[index], span(9))?;
                let negated = region.unary(SolveUnaryOperator::Negate, old, span(10))?;
                region.store(outputs[0], updated, span(11))?;
                region.store(outputs[1], negated, span(12))
            },
        )?;
        builder.store(first, carried[0], span(13))?;
        builder.store(second, carried[1], span(14))
    })
    .unwrap();
    assert_eq!(in_place(&program), vec![(2, vec![false, false])]);
    assert_eq!(staged(&program, 2), vec![0, 1]);
}

/// `s := s + 1` each pass: the only read of the old `s` is the addition
/// that computes the new one, before the write, so `s` is written in place.
#[test]
fn a_scalar_accumulator_is_written_in_place() {
    let program = TypedProgram::construct(profile(), |builder| {
        let input = builder.declare_slot(
            real(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let output = builder.declare_slot(
            real(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let initial = builder.load(input, span(2))?;
        let carried = builder.fold(
            one_to_four(),
            &[initial],
            &[],
            span(3),
            |region, carried, _, _, outputs| {
                let old = region.load(carried[0], span(4))?;
                let one = region.constant(SolveValue::real(profile(), 1.0), span(5))?;
                let next = region.binary(SolveBinaryOperator::Add, old, one, span(6))?;
                region.store(outputs[0], next, span(7))
            },
        )?;
        builder.store(output, carried[0], span(8))
    })
    .unwrap();
    assert_eq!(staged(&program, 1), Vec::<usize>::new());
    assert_eq!(in_place(&program), vec![(1, vec![true])]);
    // The carry changes each pass, so its store stays printed.
    assert_eq!(unchanged(&program), vec![(1, vec![None])]);
}

/// A fold over two scalar carries `(a, b)` from two inputs, whose transition
/// `pass` builds from the loaded old values; both results are stored.
fn two_scalar_carries(
    pass: impl for<'r> FnOnce(
        &mut TypedProgramBuilder<'r>,
        [ProgramRegister<'r>; 2],
        &[ProgramSlot<'r>],
    ) -> Result<(), SolveProgramConstructionError>,
) -> TypedProgram {
    TypedProgram::construct(profile(), |builder| {
        let mut slots = Vec::new();
        for (at, storage, access) in [
            (0, SolveStorageClass::Input, SolveSlotAccess::ReadOnly),
            (1, SolveStorageClass::Input, SolveSlotAccess::ReadOnly),
            (2, SolveStorageClass::Output, SolveSlotAccess::ReadWrite),
            (3, SolveStorageClass::Output, SolveSlotAccess::ReadWrite),
        ] {
            slots.push(builder.declare_slot(real(), storage, access, span(at))?);
        }
        let a = builder.load(slots[0], span(4))?;
        let b = builder.load(slots[1], span(5))?;
        let carried = builder.fold(
            one_to_four(),
            &[a, b],
            &[],
            span(6),
            |region, carried, _, _, outputs| {
                let a = region.load(carried[0], span(7))?;
                let b = region.load(carried[1], span(8))?;
                pass(region, [a, b], outputs)
            },
        )?;
        builder.store(slots[2], carried[0], span(40))?;
        builder.store(slots[3], carried[1], span(41))
    })
    .unwrap()
}

/// `(a, b) := (b, a)`: `a` is written first, and the second store still
/// reads the old `a`, so `a` keeps its staged copy. Nothing reads the old
/// `b` after `b` is written, so `b` is written in place.
#[test]
fn a_scalar_swap_stages_the_carry_read_after_its_write() {
    let program = two_scalar_carries(|region, [a, b], outputs| {
        region.store(outputs[0], b, span(20))?;
        region.store(outputs[1], a, span(21))
    });
    assert_eq!(staged(&program, 2), vec![0]);
    assert_eq!(in_place(&program), vec![(2, vec![false, true])]);
    // `b`'s store writes the old `a`, not `b` itself: it stays printed.
    assert_eq!(unchanged(&program), vec![(2, vec![None, None])]);
}

/// `(a, b) := (a, a + b)`: `a` is stored as loaded, so written in place its
/// one store would assign the carry to itself; the layout names that store
/// so the C need not print it. `b` is changed, so its store stays.
#[test]
fn a_carry_passed_through_unchanged_names_its_store() {
    let program = two_scalar_carries(|region, [a, b], outputs| {
        let next_b = region.binary(SolveBinaryOperator::Add, a, b, span(20))?;
        region.store(outputs[1], next_b, span(21))?;
        region.store(outputs[0], a, span(22))
    });
    assert_eq!(staged(&program, 2), Vec::<usize>::new());
    assert_eq!(in_place(&program), vec![(2, vec![true, true])]);
    let wire = serde_json::to_value(&program).unwrap();
    let operations = wire["operations"][2]["operation"]["transition"]["body"]["operations"]
        .as_array()
        .unwrap();
    let last = operations.len() - 1;
    assert_eq!(operations[last]["operation"]["operation"], "store");
    assert_eq!(
        unchanged(&program),
        vec![(2, vec![Some(last as u64), None])]
    );
}

/// `y = a + 1` is computed straight into output `a`, then `z = a * 2` reads
/// the old `a`: the C writes `a` at `y`, before that read, so `a` keeps its
/// staged copy. Only the new `b` reads `a`, so `b` is written in place.
#[test]
fn a_forwarded_producer_ahead_of_an_old_read_keeps_the_staged_copy() {
    let program = two_scalar_carries(|region, [a, _], outputs| {
        let one = region.constant(SolveValue::real(profile(), 1.0), span(20))?;
        let two = region.constant(SolveValue::real(profile(), 2.0), span(21))?;
        let y = region.binary(SolveBinaryOperator::Add, a, one, span(22))?;
        let z = region.binary(SolveBinaryOperator::Multiply, a, two, span(23))?;
        region.store(outputs[0], y, span(24))?;
        region.store(outputs[1], z, span(25))
    });
    let wire = serde_json::to_value(&program).unwrap();
    let transition = &wire["operations"][2]["operation"]["transition"]["body"];
    let forward_to = &transition["storage_layout"]["forward_to"];
    assert!(
        forward_to
            .as_array()
            .unwrap()
            .iter()
            .any(|slot| !slot.is_null()),
        "the control needs `y` computed straight into its output: {forward_to}"
    );
    assert_eq!(staged(&program, 2), vec![0]);
    assert_eq!(in_place(&program), vec![(2, vec![false, true])]);
}

#[test]
fn an_old_read_printed_after_a_forwarded_write_keeps_the_staged_copy() {
    let program = two_scalar_carries(|region, [a, b], outputs| {
        let one = region.constant(SolveValue::real(profile(), 1.0), span(20))?;
        let two = region.constant(SolveValue::real(profile(), 2.0), span(21))?;
        let old_twice = region.binary(SolveBinaryOperator::Multiply, a, two, span(22))?;
        let next_a = region.binary(SolveBinaryOperator::Add, a, one, span(23))?;
        let next_b = region.binary(SolveBinaryOperator::Add, old_twice, b, span(22))?;
        region.store(outputs[0], next_a, span(24))?;
        region.store(outputs[1], next_b, span(25))
    });
    let wire = serde_json::to_value(&program).unwrap();
    let transition = &wire["operations"][2]["operation"]["transition"]["body"];
    let operations = transition["operations"].as_array().unwrap();
    let operations: Vec<_> = operations.iter().map(|entry| &entry["operation"]).collect();
    let old_at = operations
        .iter()
        .position(|op| op["operator"] == "multiply")
        .unwrap();
    let write_at = old_at + 1;
    let use_at = write_at + 1;
    let register =
        |operation: usize| operations[operation]["destination"].as_u64().unwrap() as usize;
    let inline_of = &transition["storage_layout"]["inline_of"];
    let forward_to = &transition["storage_layout"]["forward_to"];
    assert_eq!(inline_of[register(old_at)], old_at);
    assert!(!forward_to[register(write_at)].is_null());
    assert_eq!(operations[use_at]["lhs"], register(old_at));
    assert!(!forward_to[register(use_at)].is_null());
    assert_eq!(in_place(&program), vec![(2, vec![false, true])]);
}

#[test]
fn two_inlined_readers_delay_the_old_carry_read_to_the_final_statement() {
    let program = two_scalar_carries(|region, [a, b], outputs| {
        let one = region.constant(SolveValue::real(profile(), 1.0), span(20))?;
        let two = region.constant(SolveValue::real(profile(), 2.0), span(21))?;
        let old_twice = region.binary(SolveBinaryOperator::Multiply, a, two, span(22))?;
        let old_sum = region.binary(SolveBinaryOperator::Add, old_twice, b, span(22))?;
        let next_a = region.binary(SolveBinaryOperator::Add, a, one, span(23))?;
        let next_b = region.unary(SolveUnaryOperator::Negate, old_sum, span(22))?;
        region.store(outputs[0], next_a, span(24))?;
        region.store(outputs[1], next_b, span(25))
    });
    let wire = serde_json::to_value(&program).unwrap();
    let transition = &wire["operations"][2]["operation"]["transition"]["body"];
    let operations = transition["operations"].as_array().unwrap();
    let operations: Vec<_> = operations.iter().map(|entry| &entry["operation"]).collect();
    let first = operations
        .iter()
        .position(|op| op["operator"] == "multiply")
        .unwrap();
    let second = first + 1;
    let write = second + 1;
    let reader = write + 1;
    let reg = |value: &serde_json::Value| value.as_u64().unwrap() as usize;
    let result = |index: usize| reg(&operations[index]["destination"]);
    let layout = &transition["storage_layout"];
    assert!(!transition["alias_of"][reg(&operations[first]["lhs"])].is_null());
    assert_eq!(operations[second]["lhs"], result(first));
    assert_eq!(operations[reader]["operand"], result(second));
    assert_eq!(layout["inline_of"][result(first)], first);
    assert_eq!(layout["inline_of"][result(second)], second);
    assert!(!layout["forward_to"][result(write)].is_null());
    assert!(!layout["forward_to"][result(reader)].is_null());
    assert_eq!(in_place(&program), vec![(2, vec![false, true])]);
}

/// `r = if c then a else a` may print as the old `a` itself, so its store
/// after `a`'s write reads the old value: `a` keeps its staged copy.
#[test]
fn a_conditional_that_may_pass_the_old_carry_through_keeps_the_staged_copy() {
    let program = two_scalar_carries(|region, [a, _], outputs| {
        let one = region.constant(SolveValue::real(profile(), 1.0), span(20))?;
        let condition = region.constant(SolveValue::boolean(true), span(21))?;
        let next = region.binary(SolveBinaryOperator::Add, a, one, span(22))?;
        let passed = region.conditional(
            condition,
            &[a],
            vec![real()],
            span(23),
            |arm, captures, outputs| {
                let value = arm.load(captures[0], span(24))?;
                arm.store(outputs[0], value, span(25))
            },
            |arm, captures, outputs| {
                let value = arm.load(captures[0], span(26))?;
                arm.store(outputs[0], value, span(27))
            },
        )?;
        region.store(outputs[0], next, span(28))?;
        region.store(outputs[1], passed[0], span(29))
    });
    assert_eq!(staged(&program, 2), vec![0]);
    assert_eq!(in_place(&program), vec![(2, vec![false, true])]);
}
