//! Which carry chains Solve lowering issues to a fold, and what the issued
//! print layout then prepares from them.

use super::*;
use rumoca_core::{
    IndexBinderProvenance, SourceId, Span, StructuredIndexBinder, StructuredIndexDomain,
};
use serde_json::{Value, json};
use solve::{
    ProgramRegister, ProgramSlot, SolveBinaryOperator, SolveProgramConstructionError,
    SolveScalarType, SolveSlotAccess, SolveValue,
};

fn span(start: usize) -> Span {
    Span::from_offsets(
        SourceId::from_source_name("fold_carry.alg"),
        start,
        start + 1,
    )
}

fn profile() -> solve::SolveArithmeticProfile {
    crate::lower::typed_functions::arithmetic_profile()
}

fn vector8() -> SolveValueType {
    SolveValueType::tensor(SolveScalarType::real(profile()), vec![8]).unwrap()
}

fn real() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(profile()))
}

fn one_to_four() -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: 4,
            step: 1,
        }],
    }
}

/// `v` from an input; `for i in 1:4 loop pass(v, i) end for`; store `v`, with
/// this pass issuing the fold's carry homes. The transition `pass` builds
/// from the loaded carry and the loaded binder and stores the first output;
/// any further outputs are scalars it also stores.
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
        retain(builder);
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

/// The issued chain of carried output `output` of the fold at `operation`.
fn issued(program: &TypedProgram, operation: usize, output: usize) -> Option<Vec<usize>> {
    let homes = program.operations()[operation].fold_homes()?;
    let home = homes.get(output)?.as_ref()?;
    Some(
        home.registers()
            .iter()
            .map(|register| register.index())
            .collect(),
    )
}

fn transition_ops(wire: &Value, fold: usize) -> &Vec<Value> {
    wire["operations"][fold]["operation"]["transition"]["body"]["operations"]
        .as_array()
        .unwrap()
}

fn position(ops: &[Value], kind: &str) -> usize {
    ops.iter()
        .position(|op| op["operation"]["operation"] == kind)
        .unwrap()
}

/// `v[i] := 1.0` each pass: the one checked update roots at the aliased
/// carried load, so lowering issues it; the print layout then writes the
/// carry in place, places the update in the carried load's storage and
/// names the output store as writing the carry back.
#[test]
fn a_single_checked_update_is_issued_and_prepared_for_printing() {
    let program = vector_fold(0, |region, _, old, index, outputs| {
        let value = region.constant(SolveValue::real(profile(), 1.0), span(20))?;
        let updated = region.update_element(old, value, &[index], span(21))?;
        region.store(outputs[0], updated, span(22))
    });
    let fold = fold_operation(&program);
    let wire = serde_json::to_value(&program).unwrap();
    let ops = transition_ops(&wire, fold);
    let (update, store) = (position(ops, "update_element"), position(ops, "store"));
    let updated = ops[update]["operation"]["destination"].as_u64().unwrap() as usize;
    assert_eq!(issued(&program, fold, 0), Some(vec![updated]));
    let layout = &wire["storage_layout"];
    assert_eq!(layout["fold_in_place"][fold], json!([true]));
    assert_eq!(layout["fold_unchanged"][fold], json!([store]));
    assert_eq!(
        layout["fold_transition_same_as"][fold][updated],
        ops[update]["operation"]["aggregate"]
    );
    let transition = &wire["operations"][fold]["operation"]["transition"]["body"];
    assert!(transition["storage_layout"]["same_as"][updated].is_null());
}

/// `v[i] := v[i] + v[i + 1]; v[i + 1] := 0.5 * v[i + 1]`: a chain of two
/// checked updates, the second of the first's result; both are issued.
#[test]
fn a_chain_of_two_updates_is_issued_link_by_link() {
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
    assert_eq!(issued(&program, fold, 0).map(|links| links.len()), Some(2));
    let wire = serde_json::to_value(&program).unwrap();
    assert_eq!(wire["storage_layout"]["fold_in_place"][fold], json!([true]));
}

/// A second load of the carried input, read by an element access whose
/// value is reported. `before` puts that read ahead of the update: the read
/// sees the old cell either way, so the chain is issued. Otherwise the read
/// follows the update and would see the overwritten cell, so nothing is
/// issued and the carry keeps its staged copy.
fn second_load(before: bool) -> TypedProgram {
    vector_fold(1, |region, carried, old, index, outputs| {
        let value = region.constant(SolveValue::real(profile(), 1.0), span(20))?;
        let again = region.load(carried, span(21))?;
        let one = region.constant(SolveValue::real(profile(), 1.0), span(24))?;
        let (seen, updated) = if before {
            let seen = region.project_element_dynamic(again, &[index], span(22))?;
            (seen, region.update_element(old, value, &[index], span(23))?)
        } else {
            let updated = region.update_element(old, value, &[index], span(23))?;
            (
                region.project_element_dynamic(again, &[index], span(22))?,
                updated,
            )
        };
        let reported = region.binary(SolveBinaryOperator::Add, seen, one, span(25))?;
        region.store(outputs[1], reported, span(26))?;
        region.store(outputs[0], updated, span(27))
    })
}

#[test]
fn a_second_load_read_before_the_update_lets_the_chain_be_issued() {
    let program = second_load(true);
    let fold = fold_operation(&program);
    assert_eq!(issued(&program, fold, 0).map(|links| links.len()), Some(1));
    assert_eq!(issued(&program, fold, 1), None);
    let wire = serde_json::to_value(&program).unwrap();
    assert_eq!(
        wire["storage_layout"]["fold_in_place"][fold][0],
        json!(true)
    );
}

#[test]
fn a_second_load_read_after_the_update_issues_nothing() {
    let program = second_load(false);
    let fold = fold_operation(&program);
    assert!(program.operations()[fold].fold_homes().is_none());
    let wire = serde_json::to_value(&program).unwrap();
    assert_eq!(
        wire["storage_layout"]["fold_in_place"][fold],
        json!([false, true])
    );
    assert!(wire["storage_layout"]["fold_homes"][fold].is_null());
}

/// `v[i] := v[i] + 1` with the old `v` also stored to a second output after
/// the update: the old value is read after the overwrite, so nothing is
/// issued.
#[test]
fn an_old_value_read_after_the_update_issues_nothing() {
    let program = TypedProgram::construct(profile(), |builder| {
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
        let initial = builder.load(input, span(2))?;
        let carried = builder.fold(
            one_to_four(),
            &[initial, initial],
            &[],
            span(3),
            |region, carried, _, binders, outputs| {
                let old = region.load(carried[0], span(4))?;
                let index = region.load(binders[0], span(5))?;
                let value = region.constant(SolveValue::real(profile(), 1.0), span(6))?;
                let updated = region.update_element(old, value, &[index], span(7))?;
                region.store(outputs[0], updated, span(8))?;
                region.store(outputs[1], old, span(9))
            },
        )?;
        retain(builder);
        builder.store(output, carried[0], span(10))
    })
    .unwrap();
    let fold = fold_operation(&program);
    assert_eq!(issued(&program, fold, 0), None);
}
