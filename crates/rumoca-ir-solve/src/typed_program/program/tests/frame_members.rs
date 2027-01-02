//! The frame members issued for an owner (`TypedProgram::frame_layout`).

use super::*;
use crate::{SolveFrameMember, SolveFrameMemberKind, SolveRegionField};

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

/// `s := s + i`, the pass of the folds below.
fn sum_pass<'r>(
    region: &mut TypedProgramBuilder<'r>,
    carried: &[ProgramSlot<'r>],
    binders: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
) -> Result<(), SolveProgramConstructionError> {
    let old = region.load(carried[0], span(5))?;
    let index = region.load(binders[0], span(5))?;
    let next = region.binary(SolveBinaryOperator::Add, old, index, span(5))?;
    region.store(outputs[0], next, span(5))
}

/// What the row reads of a member: the steps to its program, what it holds,
/// its element and its extent.
type Row = (
    Vec<(usize, SolveRegionField)>,
    SolveFrameMemberKind,
    SolveElementToken,
    Option<u32>,
);

fn rows(members: &[SolveFrameMember]) -> Vec<Row> {
    members
        .iter()
        .map(|member| {
            let path = member
                .path()
                .iter()
                .map(|step| (step.operation(), step.region()))
                .collect();
            (path, member.kind(), member.element(), member.extent())
        })
        .collect()
}

/// A fold keeps its working storage in the frame: the staged next value of
/// each carried register not written in place, its early-exit flag, any
/// binder not local to its scope and, when it has a continuation, the
/// continuation's answer. They are issued in that order. The sum below is
/// written in place (its pass reads the old value only to compute the new
/// one), so it stages nothing, and its binder is a local of its scope.
#[test]
fn a_fold_issues_its_working_storage_in_declaration_order() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let initial = builder.constant(SolveValue::integer(arithmetic, 0).unwrap(), span(0))?;
        let enabled = builder.constant(SolveValue::boolean(true), span(0))?;
        builder.fold_while(
            one_to_four(),
            &[initial],
            &[enabled],
            span(1),
            |region, _, captures, _, outputs| {
                let flag = region.load(captures[0], span(2))?;
                region.store(outputs[0], flag, span(4))
            },
            |region, carried, _, binders, outputs| sum_pass(region, carried, binders, outputs),
        )?;
        Ok(())
    })
    .unwrap();
    let issued = program.frame_layout().unwrap();
    assert_eq!(
        rows(issued.members()),
        vec![
            (
                vec![],
                SolveFrameMemberKind::FoldDone { operation: 2 },
                SolveElementToken::Boolean,
                None
            ),
            (
                vec![],
                SolveFrameMemberKind::FoldMore { operation: 2 },
                SolveElementToken::Boolean,
                Some(1)
            ),
        ]
    );
}

/// A member of a nested program carries the steps that lead to its program,
/// and a fold without a continuation has no answer member. The serialized
/// form is what a printer's template reads.
#[test]
fn a_member_of_a_region_carries_the_steps_to_its_program() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let condition = builder.constant(SolveValue::boolean(true), span(0))?;
        builder.conditional(
            condition,
            &[],
            Vec::new(),
            span(1),
            |region, _, _| {
                region.declare_slot(
                    SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![3]).unwrap(),
                    SolveStorageClass::MethodLocal,
                    SolveSlotAccess::ReadWrite,
                    span(2),
                )?;
                let initial =
                    region.constant(SolveValue::integer(arithmetic, 0).unwrap(), span(2))?;
                region.fold(
                    one_to_four(),
                    &[initial],
                    &[],
                    span(3),
                    |region, carried, _, binders, outputs| {
                        sum_pass(region, carried, binders, outputs)
                    },
                )?;
                Ok(())
            },
            |region, _, _| {
                region.constant(SolveValue::boolean(false), span(4))?;
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap();
    let issued = program.frame_layout().unwrap();
    let in_true = vec![(1, SolveRegionField::IfTrue)];
    assert_eq!(
        rows(issued.members()),
        vec![(
            in_true,
            SolveFrameMemberKind::Slot { slot: 0 },
            SolveElementToken::Real32,
            Some(3)
        ),]
    );
    assert_eq!(
        serde_json::to_value(&issued.members()[0]).unwrap(),
        serde_json::json!({
            "path": [{"operation": 1, "region": "if_true"}],
            "kind": "slot",
            "slot": 0,
            "element": "real32",
            "extent": 3,
        })
    );
}

/// A method-local array slot is a frame member; a method-local scalar is a C
/// local of its program and is not.
#[test]
fn a_method_local_array_slot_is_a_member_and_a_scalar_is_not() {
    let arithmetic = profile();
    let vector = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![3]).unwrap();
    let scalar = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let program = TypedProgram::construct(arithmetic, |builder| {
        for value_type in [scalar.clone(), vector.clone()] {
            builder.declare_slot(
                value_type,
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                span(0),
            )?;
        }
        Ok(())
    })
    .unwrap();
    let issued = program.frame_layout().unwrap();
    assert_eq!(
        rows(issued.members()),
        vec![(
            vec![],
            SolveFrameMemberKind::Slot { slot: 1 },
            SolveElementToken::Real32,
            Some(3)
        )]
    );
}

/// Two axes, the second descending: `i in 1:2`, `j in 3:-1:1`.
fn two_axes_second_descending() -> StructuredIndexDomain {
    let binder = |id: usize, name: &str, lower: i64, upper: i64, step: i64| StructuredIndexBinder {
        provenance: rumoca_core::IndexBinderProvenance::Generated,
        id,
        display_name: name.to_string(),
        lower,
        upper,
        step,
    };
    StructuredIndexDomain {
        binders: vec![binder(0, "i", 1, 2, 1), binder(1, "j", 3, 1, -1)],
    }
}

/// Every binder axis of every fold is a local of its fold's scope: the
/// fold's loop header writes it and only the fold's own regions read it,
/// inside that scope. A multi-axis fold with a descending axis, nested in
/// another fold's pass, places each axis of both folds there, and the frame
/// issues no binder member for any of them.
#[test]
fn every_binder_axis_of_nested_and_multi_axis_folds_is_local_to_its_fold() {
    let arithmetic = profile();
    let program = TypedProgram::construct(arithmetic, |builder| {
        let initial = builder.constant(SolveValue::integer(arithmetic, 0).unwrap(), span(0))?;
        builder.fold(
            one_to_four(),
            &[initial],
            &[],
            span(1),
            |region, carried, _, binders, outputs| {
                let start = region.load(carried[0], span(2))?;
                let outer = region.load(binders[0], span(2))?;
                let seeded = region.binary(SolveBinaryOperator::Add, start, outer, span(2))?;
                let inner = region.fold(
                    two_axes_second_descending(),
                    &[seeded],
                    &[],
                    span(3),
                    |region, carried, _, binders, outputs| {
                        let old = region.load(carried[0], span(4))?;
                        let i = region.load(binders[0], span(4))?;
                        let j = region.load(binders[1], span(4))?;
                        let ij = region.binary(SolveBinaryOperator::Multiply, i, j, span(4))?;
                        let next = region.binary(SolveBinaryOperator::Add, old, ij, span(4))?;
                        region.store(outputs[0], next, span(4))
                    },
                )?;
                region.store(outputs[0], inner[0], span(5))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let issued = program.frame_layout().unwrap();
    assert!(
        issued
            .members()
            .iter()
            .all(|member| !matches!(member.kind(), SolveFrameMemberKind::FoldBinder { .. })),
        "{:?}",
        rows(issued.members())
    );
    // Every fold's placement, outer program first, as a printer reads it.
    fn placements(value: &serde_json::Value, found: &mut Vec<serde_json::Value>) {
        match value {
            serde_json::Value::Object(map) => {
                if let Some(serde_json::Value::Array(folds)) = map
                    .get("storage_layout")
                    .and_then(|layout| layout.get("fold_binder_local"))
                {
                    found.extend(folds.iter().filter(|fold| !fold.is_null()).cloned());
                }
                map.values().for_each(|inner| placements(inner, found));
            }
            serde_json::Value::Array(items) => {
                items.iter().for_each(|inner| placements(inner, found))
            }
            _ => {}
        }
    }
    let mut found = Vec::new();
    placements(&serde_json::to_value(&program).unwrap(), &mut found);
    assert_eq!(
        found,
        vec![serde_json::json!([true]), serde_json::json!([true, true])]
    );
}

#[test]
fn compact_frame_elides_only_unobserved_local_arrays() {
    for read in [false, true] {
        let arithmetic = profile();
        let program = TypedProgram::construct(arithmetic, |builder| {
            let ty = SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![3]).unwrap();
            let local = builder.declare_slot(
                ty.clone(),
                SolveStorageClass::MethodLocal,
                SolveSlotAccess::ReadWrite,
                span(0),
            )?;
            let out = builder.declare_slot(
                ty,
                SolveStorageClass::Output,
                SolveSlotAccess::ReadWrite,
                span(1),
            )?;
            let zero = builder.constant(SolveValue::real(arithmetic, -0.0), span(2))?;
            let seed = builder.fill(zero, vec![3], span(3))?;
            builder.store(local, seed, span(4))?;
            let result = if read {
                builder.load(local, span(5))?
            } else {
                seed
            };
            builder.store(out, result, span(6))
        })
        .unwrap();
        let frame = program.compact_frame_layout().unwrap();
        let plan = serde_json::to_value(frame.workspace()).unwrap();
        assert_eq!(plan["discard"], serde_json::json!([!read, false]));
        assert!(
            plan["uniform"][1].is_null(),
            "observable value must be materialized"
        );
        assert_eq!(
            frame
                .members()
                .iter()
                .any(|m| matches!(m.kind(), SolveFrameMemberKind::Slot { slot: 0 })),
            read
        );
        assert!(
            program
                .frame_layout()
                .unwrap()
                .members()
                .iter()
                .any(|m| matches!(m.kind(), SolveFrameMemberKind::Slot { slot: 0 }))
        );
    }
}

#[test]
fn only_a_last_use_fold_seed_can_transfer_its_pool() {
    for capture in [false, true] {
        let program = two_folds(capture);
        let frame = program.compact_frame_layout().unwrap();
        let plan = serde_json::to_value(frame.workspace()).unwrap();
        assert_eq!(plan["uniform"][1], 0);
        assert_eq!(plan["handoff"][3].is_null(), capture);
        let root = frame.programs().last().unwrap().pool_of();
        assert!(root[2].is_some() && root[3].is_some());
        assert_eq!(root[2] == root[3], !capture);
    }
}

fn two_folds(capture: bool) -> TypedProgram {
    let arithmetic = profile();
    TypedProgram::construct(arithmetic, |builder| {
        let out = builder.declare_slot(
            SolveValueType::tensor(SolveScalarType::real(arithmetic), vec![3]).unwrap(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(0),
        )?;
        let zero = builder.constant(SolveValue::real(arithmetic, -0.0), span(1))?;
        let seed = builder.fill(zero, vec![3], span(2))?;
        let mut value = seed;
        for pass in 0..2 {
            let captures = if pass == 1 && capture {
                vec![value]
            } else {
                vec![]
            };
            value = builder.fold(
                one_to_four(),
                &[value],
                &captures,
                span(3 + pass),
                |inner, carried, captured, _, outputs| {
                    let register =
                        inner.load(captured.first().copied().unwrap_or(carried[0]), span(5))?;
                    inner.store(outputs[0], register, span(6))
                },
            )?[0];
        }
        builder.store(out, value, span(7))
    })
    .unwrap()
}
