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

/// `s := s + 1` each pass: a scalar carry is not written in place by this
/// rule, so it keeps its staged copy.
#[test]
fn a_scalar_carry_keeps_its_staged_copy() {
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
    assert_eq!(in_place(&program), vec![(1, vec![false])]);
    assert_eq!(staged(&program, 1), vec![0]);
}
