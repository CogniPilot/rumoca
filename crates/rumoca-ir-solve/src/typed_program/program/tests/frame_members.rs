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
/// each carried register, its early-exit flag, its binders and, when it has
/// a continuation, the continuation's answer. They are issued in that order.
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
                SolveFrameMemberKind::FoldStaged {
                    operation: 2,
                    position: 0
                },
                SolveElementToken::Int64,
                Some(1)
            ),
            (
                vec![],
                SolveFrameMemberKind::FoldDone { operation: 2 },
                SolveElementToken::Boolean,
                None
            ),
            (
                vec![],
                SolveFrameMemberKind::FoldBinder {
                    operation: 2,
                    position: 0
                },
                SolveElementToken::Int64,
                Some(1)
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
        vec![
            (
                in_true.clone(),
                SolveFrameMemberKind::FoldStaged {
                    operation: 1,
                    position: 0
                },
                SolveElementToken::Int64,
                Some(1)
            ),
            (
                in_true.clone(),
                SolveFrameMemberKind::FoldDone { operation: 1 },
                SolveElementToken::Boolean,
                None
            ),
            (
                in_true,
                SolveFrameMemberKind::FoldBinder {
                    operation: 1,
                    position: 0
                },
                SolveElementToken::Int64,
                Some(1)
            ),
        ]
    );
    assert_eq!(
        serde_json::to_value(&issued.members()[1]).unwrap(),
        serde_json::json!({
            "path": [{"operation": 1, "region": "if_true"}],
            "kind": "fold_done",
            "operation": 1,
            "element": "boolean",
            "extent": null,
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
