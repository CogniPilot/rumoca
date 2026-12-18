//! A fold carry whose transition keeps the carried value in the carry's own
//! storage is written in place: its frame has no staged copy, and the
//! issued storage layout marks the carry for the printer. Every other carry
//! keeps its staged copy.

use super::*;
use crate::{SolveFoldHome, SolveFrameMemberKind, SolveUnaryOperator};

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
/// the outer carry is written in place and keeps no staged copy. The inner
/// carry's single update is planned as sparse updates, and it also traces to
/// the inner carried input, so the inner carry is written in place as well
/// and the update names its storage.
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
                region.retain_fold_homes(issued_chain);
                region.store(outputs[0], inner[0], span(11))
            },
        )?;
        builder.store(output, carried[0], span(12))
    })
    .unwrap();
    assert_eq!(staged(&program, 1), Vec::<usize>::new());
    assert_eq!(in_place(&program), vec![(1, vec![true])]);
    // The outer result is the inner fold's carry, not an element update, so
    // the outer transition has no update chain to place.
    let wire = serde_json::to_value(&program).unwrap();
    assert!(homes(&wire).iter().all(|(_, carries)| carries[0].is_none()));
    // The inner fold's issued sparse update of `v` names the inner carry's
    // own storage, and that carry is written in place too.
    let outer = &wire["operations"][1]["operation"]["transition"]["body"];
    let inner = outer["operations"]
        .as_array()
        .unwrap()
        .iter()
        .position(|op| op["operation"]["operation"] == "fold")
        .unwrap();
    assert_eq!(
        outer["storage_layout"]["fold_in_place"][inner],
        serde_json::json!([true])
    );
    let placed = homes(outer);
    assert_eq!(placed.len(), 1);
    assert_eq!(placed[0].0, inner);
    assert!(
        placed[0].1[0]
            .as_ref()
            .is_some_and(|(registers, _)| registers.len() == 1)
    );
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

fn vector8() -> SolveValueType {
    SolveValueType::tensor(SolveScalarType::real(profile()), vec![8]).unwrap()
}

/// A carry's home as issued: its chain registers and its redundant store.
type Home = (Vec<u64>, u64);

/// Per fold operation of the serialized `program`: for each carried output,
/// the registers its issued layout keeps in the carry's own storage and the
/// output store it names redundant (`fold_homes`).
fn homes(program: &serde_json::Value) -> Vec<(usize, Vec<Option<Home>>)> {
    program["storage_layout"]["fold_homes"]
        .as_array()
        .unwrap()
        .iter()
        .enumerate()
        .filter_map(|(operation, homes)| {
            let homes = homes.as_array()?;
            Some((
                operation,
                homes
                    .iter()
                    .map(|home| {
                        home.is_object().then(|| {
                            (
                                home["registers"]
                                    .as_array()
                                    .unwrap()
                                    .iter()
                                    .map(|r| r.as_u64().unwrap())
                                    .collect(),
                                home["store"].as_u64().unwrap(),
                            )
                        })
                    })
                    .collect(),
            ))
        })
        .collect()
}

/// What Solve lowering would issue for a transition's first output, without
/// its admission checks: the chain of element updates from the output's one
/// store back to a load. The fold keeps it if its shape checks.
fn issued_chain(transition: &TypedProgram) -> Vec<Option<SolveFoldHome>> {
    let outputs = transition
        .slots()
        .iter()
        .filter(|slot| slot.storage() == SolveStorageClass::Output)
        .count();
    let operations = transition.operations();
    let stored = operations.iter().find_map(|op| match op.operation() {
        SolveOperation::Store { slot, source }
            if transition.slots()[slot.index()].storage() == SolveStorageClass::Output =>
        {
            Some(*source)
        }
        _ => None,
    });
    let mut links = Vec::new();
    let mut at = stored;
    let root = loop {
        let Some(register) = at else { break None };
        match operations.iter().map(SolveSpannedOperation::operation).find(|op| {
            matches!(op, SolveOperation::UpdateElement { destination, .. } | SolveOperation::Load { destination, .. } if *destination == register)
        }) {
            Some(SolveOperation::UpdateElement { aggregate, .. }) => {
                links.push(register);
                at = Some(*aggregate);
            }
            Some(SolveOperation::Load { .. }) => break Some(register),
            _ => break None,
        }
    };
    links.reverse();
    let mut homes = vec![None; outputs];
    if let (Some(root), false, Some(first)) = (root, links.is_empty(), homes.first_mut()) {
        *first = Some(SolveFoldHome::new(root, links));
    }
    homes
}

/// `v` from an input; `for i in 1:4 loop pass(v, i) end for`; store `v`,
/// issuing [`issued_chain`]. The transition `pass` builds from the loaded
/// carry and the loaded binder and stores the first output; any further
/// outputs are scalars it also stores.
fn vector_fold(
    scalar_outputs: usize,
    pass: impl for<'r> FnOnce(
        &mut TypedProgramBuilder<'r>,
        ProgramSlot<'r>,
        ProgramRegister<'r>,
        ProgramRegister<'r>,
        &[ProgramSlot<'r>],
    ) -> Result<(), SolveProgramConstructionError>,
) -> TypedProgram {
    vector_fold_issuing(scalar_outputs, issued_chain, pass)
}

/// [`vector_fold`], issuing what `issue` finds.
fn vector_fold_issuing(
    scalar_outputs: usize,
    issue: fn(&TypedProgram) -> Vec<Option<SolveFoldHome>>,
    pass: impl for<'r> FnOnce(
        &mut TypedProgramBuilder<'r>,
        ProgramSlot<'r>,
        ProgramRegister<'r>,
        ProgramRegister<'r>,
        &[ProgramSlot<'r>],
    ) -> Result<(), SolveProgramConstructionError>,
) -> TypedProgram {
    TypedProgram::construct(profile(), |builder| {
        let input = builder.declare_slot(
            vector8(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let output = builder.declare_slot(
            vector8(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let mut scalars = Vec::new();
        for at in 0..scalar_outputs {
            scalars.push(builder.declare_slot(
                real(),
                SolveStorageClass::Output,
                SolveSlotAccess::ReadWrite,
                span(2 + at),
            )?);
        }
        let mut initial = vec![builder.load(input, span(10))?];
        for _ in 0..scalar_outputs {
            initial.push(builder.constant(SolveValue::real(profile(), 0.0), span(11))?);
        }
        let carried = builder.fold(
            one_to_four(),
            &initial,
            &[],
            span(12),
            |region, carried, _, binders, outputs| {
                let old = region.load(carried[0], span(13))?;
                let index = region.load(binders[0], span(14))?;
                pass(region, carried[0], old, index, outputs)
            },
        )?;
        builder.retain_fold_homes(issue);
        builder.store(output, carried[0], span(50))?;
        for (slot, value) in scalars.into_iter().zip(&carried[1..]) {
            builder.store(slot, *value, span(51))?;
        }
        Ok(())
    })
    .unwrap()
}

/// The fold of [`vector_fold`]: its operation in the top-level program.
fn fold_operation(program: &TypedProgram) -> usize {
    program
        .operations()
        .iter()
        .position(|op| matches!(op.operation(), SolveOperation::Fold { .. }))
        .unwrap()
}

/// `v[i] := 1.0` each pass: one checked update of an eight-element carry is
/// planned as sparse updates, which FMI keeps. The same chain consumes the
/// carry's last read before it writes, so the carry is also written in place
/// and the update names the carry's own storage: no staged copy, no
/// aggregate copy, and the output store only writes the carry back.
#[test]
fn a_single_checked_update_writes_the_carry_in_its_own_storage() {
    let program = vector_fold(0, |region, _, old, index, outputs| {
        let value = region.constant(SolveValue::real(profile(), 1.0), span(20))?;
        let updated = region.update_element(old, value, &[index], span(21))?;
        region.store(outputs[0], updated, span(22))
    });
    let fold = fold_operation(&program);
    assert_eq!(in_place(&program), vec![(fold, vec![true])]);
    assert_eq!(staged(&program, fold), Vec::<usize>::new());
    let wire = serde_json::to_value(&program).unwrap();
    let edits = &wire["print"]["fold_edits"][fold.to_string()];
    assert_eq!(edits[0]["change"]["kind"], "updates");
    assert!(edits[0].get("home").is_none());
    let transition = &wire["operations"][fold]["operation"]["transition"]["body"];
    let ops = transition["operations"].as_array().unwrap();
    let update = ops
        .iter()
        .position(|op| op["operation"]["operation"] == "update_element")
        .unwrap();
    let store = ops
        .iter()
        .position(|op| op["operation"]["operation"] == "store")
        .unwrap();
    let updated = ops[update]["operation"]["destination"].as_u64().unwrap();
    assert_eq!(
        homes(&wire),
        vec![(fold, vec![Some((vec![updated], store as u64))])]
    );
    // Solve prepares what the printer reads: the store is named as writing
    // the carry back, and the transition's final `same_as` places the update
    // in the carried load's storage.
    let layout = &wire["storage_layout"];
    assert_eq!(layout["fold_unchanged"][fold], serde_json::json!([store]));
    let carried = &ops[update]["operation"]["aggregate"];
    let prepared = &layout["fold_transition_same_as"][fold];
    assert_eq!(&prepared[updated as usize], carried);
    assert!(transition["storage_layout"]["same_as"][updated as usize].is_null());
}

/// `v[i] := v[i] + v[i + 1]; v[i + 1] := 0.5 * v[i + 1]`: a chain of two
/// checked updates, the second of the first's result; both name the carry.
#[test]
fn a_chain_of_two_updates_names_the_carry_at_each_link() {
    let program = vector_fold(0, |region, _, old, index, outputs| {
        let one = region.constant(SolveValue::integer(profile(), 1).unwrap(), span(20))?;
        let next = region.binary(SolveBinaryOperator::Add, index, one, span(21))?;
        let here = region.project_element_dynamic(old, &[index], span(22))?;
        let there = region.project_element_dynamic(old, &[next], span(23))?;
        let sum = region.binary(SolveBinaryOperator::Add, here, there, span(24))?;
        let first = region.update_element(old, sum, &[index], span(25))?;
        let half = region.constant(SolveValue::real(profile(), 0.5), span(26))?;
        let later = region.project_element_dynamic(first, &[next], span(27))?;
        let scaled = region.binary(SolveBinaryOperator::Multiply, half, later, span(28))?;
        let second = region.update_element(first, scaled, &[next], span(29))?;
        region.store(outputs[0], second, span(30))
    });
    let fold = fold_operation(&program);
    assert_eq!(in_place(&program), vec![(fold, vec![true])]);
    let wire = serde_json::to_value(&program).unwrap();
    let placed = homes(&wire);
    let [(operation, carries)] = placed.as_slice() else {
        panic!("one fold with homes: {placed:?}");
    };
    assert_eq!(*operation, fold);
    let Some((registers, _)) = &carries[0] else {
        panic!("the carry has a home: {carries:?}");
    };
    assert_eq!(registers.len(), 2);
}

/// A home whose root is not a load of the carried input does not check
/// against the fold: it is dropped, and the carry keeps its staged copy as
/// it did before any home was issued.
#[test]
fn an_issued_home_that_does_not_root_at_the_carried_load_is_dropped() {
    fn rootless(transition: &TypedProgram) -> Vec<Option<SolveFoldHome>> {
        issued_chain(transition)
            .into_iter()
            .map(|home| {
                home.map(|home| {
                    let last = *home.registers().last().unwrap();
                    SolveFoldHome::new(last, home.registers().to_vec())
                })
            })
            .collect()
    }
    let program = vector_fold_issuing(0, rootless, |region, _, old, index, outputs| {
        let value = region.constant(SolveValue::real(profile(), 1.0), span(20))?;
        let updated = region.update_element(old, value, &[index], span(21))?;
        region.store(outputs[0], updated, span(22))
    });
    let fold = fold_operation(&program);
    assert!(program.operations()[fold].fold_homes().is_none());
    assert_eq!(in_place(&program), vec![(fold, vec![false])]);
    let wire = serde_json::to_value(&program).unwrap();
    assert!(homes(&wire).is_empty(), "{:?}", homes(&wire));
}

/// A well-shaped chain whose sibling read of the carried input prints after
/// the update that would overwrite it: the fold refuses it itself, whoever
/// issued it, so the C never reads the overwritten cell. The carry keeps its
/// staged copy.
#[test]
fn an_issued_home_with_a_read_after_its_update_is_dropped() {
    let program = vector_fold(1, |region, carried, old, index, outputs| {
        let value = region.constant(SolveValue::real(profile(), 1.0), span(20))?;
        let again = region.load(carried, span(21))?;
        let updated = region.update_element(old, value, &[index], span(23))?;
        let seen = region.project_element_dynamic(again, &[index], span(22))?;
        let one = region.constant(SolveValue::real(profile(), 1.0), span(24))?;
        let reported = region.binary(SolveBinaryOperator::Add, seen, one, span(25))?;
        region.store(outputs[1], reported, span(26))?;
        region.store(outputs[0], updated, span(27))
    });
    let fold = fold_operation(&program);
    assert!(program.operations()[fold].fold_homes().is_none());
    assert_eq!(in_place(&program)[0], (fold, vec![false, true]));
    let wire = serde_json::to_value(&program).unwrap();
    assert!(homes(&wire).is_empty(), "{:?}", homes(&wire));
}
