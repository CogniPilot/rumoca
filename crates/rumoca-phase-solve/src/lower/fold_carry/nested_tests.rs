//! An inner fold seeded from the carry as a link of the outer carry's chain:
//! when Solve keeps it in the carry's own storage, and every case where it
//! must keep the staged copies instead.

use super::*;
use rumoca_core::{
    IndexBinderProvenance, SourceId, Span, StructuredIndexBinder, StructuredIndexDomain,
};
use serde_json::{Value, json};
use solve::{
    ProgramRegister, SolveProgramConstructionError, SolveScalarType, SolveSlotAccess, SolveValue,
};

fn span(start: usize) -> Span {
    Span::from_offsets(
        SourceId::from_source_name("fold_carry_nested.alg"),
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

fn domain(id: usize, upper: i64) -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: IndexBinderProvenance::Generated,
            id,
            display_name: format!("i{id}"),
            lower: 1,
            upper,
            step: 1,
        }],
    }
}

/// How the inner fold reads the carry beyond its own seed.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Inner {
    /// `w[j] := 1.0`: the inner fold's own checked update chain.
    Updates,
    /// As `Updates`, and a second load of its carry read after the update,
    /// so the inner fold keeps no home of its own.
    Unhomed,
}

/// How the outer transition uses the carry around the inner fold.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Outer {
    /// `v := inner(v)`.
    Seed,
    /// `v := inner(v)`, with `v[1]` of the old carry stored after it.
    ReadAfter,
    /// `v := inner(v)`, with `v[1]` of the old carry stored before it.
    ReadBefore,
    /// The inner fold also captures the carry's own register.
    CaptureSame,
    /// The inner fold captures a second load of the carried input.
    CaptureLoad,
}

/// `for j in 1:4 loop ... end for` seeded with `seed`, capturing `captures`,
/// with its own carry homes issued.
fn inner_fold<'r>(
    region: &mut TypedProgramBuilder<'r>,
    seed: ProgramRegister<'r>,
    captures: &[ProgramRegister<'r>],
    inner: Inner,
) -> Result<ProgramRegister<'r>, SolveProgramConstructionError> {
    let zero = region.constant(SolveValue::real(profile(), 0.0), span(30))?;
    let initial = if inner == Inner::Unhomed {
        vec![seed, zero]
    } else {
        vec![seed]
    };
    let result = region.fold(
        domain(1, 4),
        &initial,
        captures,
        span(31),
        |body, carried, captured, binders, outputs| {
            let old = body.load(carried[0], span(32))?;
            let index = body.load(binders[0], span(33))?;
            let mut value = body.constant(SolveValue::real(profile(), 1.0), span(34))?;
            if let Some(&capture) = captured.first() {
                let read = body.load(capture, span(35))?;
                value = body.project_element_dynamic(read, &[index], span(36))?;
            }
            let updated = body.update_element(old, value, &[index], span(37))?;
            if inner == Inner::Unhomed {
                let again = body.load(carried[0], span(38))?;
                let seen = body.project_element_dynamic(again, &[index], span(39))?;
                body.store(outputs[1], seen, span(40))?;
            }
            body.store(outputs[0], updated, span(41))
        },
    )?;
    retain(region);
    Ok(result[0])
}

/// `v` from an input; `for i in 1:3 loop v := inner(v) end for`; store `v`,
/// with the outer fold's carry homes issued. The outer fold also carries a
/// scalar it stores, which `Outer::ReadAfter`/`ReadBefore` set from `v[1]`.
fn nested(inner: Inner, outer: Outer) -> TypedProgram {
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
        let first = builder.declare_slot(
            real(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(2),
        )?;
        let seed = builder.load(input, span(3))?;
        let zero = builder.constant(SolveValue::real(profile(), 0.0), span(4))?;
        let carried = builder.fold(
            domain(0, 3),
            &[seed, zero],
            &[],
            span(5),
            |region, carried, _, _, outputs| {
                let old = region.load(carried[0], span(10))?;
                let one = region.constant(SolveValue::integer(profile(), 1).unwrap(), span(11))?;
                let mut reported = None;
                if outer == Outer::ReadBefore {
                    reported = Some(region.project_element_dynamic(old, &[one], span(12))?);
                }
                let captures = match outer {
                    Outer::CaptureSame => vec![old],
                    Outer::CaptureLoad => vec![region.load(carried[0], span(13))?],
                    _ => Vec::new(),
                };
                let next = inner_fold(region, old, &captures, inner)?;
                if outer == Outer::ReadAfter {
                    reported = Some(region.project_element_dynamic(old, &[one], span(12))?);
                }
                let reported = match reported {
                    Some(value) => value,
                    None => region.load(carried[1], span(14))?,
                };
                region.store(outputs[1], reported, span(15))?;
                region.store(outputs[0], next, span(16))
            },
        )?;
        retain(builder);
        builder.store(output, carried[0], span(50))?;
        builder.store(first, carried[1], span(51))
    })
    .unwrap()
}

fn fold_operation(program: &TypedProgram) -> usize {
    program
        .operations()
        .iter()
        .position(|op| matches!(op.operation(), SolveOperation::Fold { .. }))
        .unwrap()
}

/// The outer fold's issued home of its vector carry, as (root, links).
fn outer_home(program: &TypedProgram) -> Option<(usize, Vec<usize>)> {
    let homes = program.operations()[fold_operation(program)].fold_homes()?;
    let home = homes.first()?.as_ref()?;
    Some((
        home.root().index(),
        home.registers().iter().map(|r| r.index()).collect(),
    ))
}

fn inner_position(wire: &Value, fold: usize) -> (usize, usize) {
    let ops = wire["operations"][fold]["operation"]["transition"]["body"]["operations"]
        .as_array()
        .unwrap();
    let at = ops
        .iter()
        .position(|op| op["operation"]["operation"] == "fold")
        .unwrap();
    let destination = ops[at]["operation"]["destinations"][0].as_u64().unwrap() as usize;
    (at, destination)
}

/// The inner fold is the one link: its result is homed in the outer carry
/// (its storage names the carried load), the outer store writes the carry
/// back to itself, and Solve issues the inner seed as elided.
#[test]
fn an_inner_fold_seeded_from_the_carry_is_issued_as_a_link() {
    let program = nested(Inner::Updates, Outer::Seed);
    let fold = fold_operation(&program);
    let wire = serde_json::to_value(&program).unwrap();
    let (inner, destination) = inner_position(&wire, fold);
    let (root, links) = outer_home(&program).expect("the nested carry is homed");
    assert_eq!(links, vec![destination]);
    let layout = &wire["storage_layout"];
    assert_eq!(layout["fold_in_place"][fold][0], json!(true));
    assert_eq!(
        layout["fold_transition_same_as"][fold][destination],
        json!(root)
    );
    assert_eq!(layout["fold_transition_seeded"][fold], json!([[inner, 0]]));
}

/// A read of the root that prints before the inner fold starts still sees
/// the old carry.
#[test]
fn a_root_read_before_the_inner_fold_keeps_the_link() {
    assert!(outer_home(&nested(Inner::Updates, Outer::ReadBefore)).is_some());
}

/// The inner fold writes the carry from its first pass, so a read of the
/// old carry printed after it would see the new value: staged.
#[test]
fn a_root_read_after_the_inner_fold_refuses_the_link() {
    let program = nested(Inner::Updates, Outer::ReadAfter);
    assert_eq!(outer_home(&program), None);
    let wire = serde_json::to_value(&program).unwrap();
    assert!(wire["storage_layout"]["fold_transition_seeded"][fold_operation(&program)].is_null());
}

/// Without its own home the inner fold stages its carry through a copy,
/// which would then write the outer carry: the outer link is refused too.
#[test]
fn an_inner_fold_without_its_own_home_refuses_the_link() {
    let program = nested(Inner::Unhomed, Outer::Seed);
    assert_eq!(outer_home(&program), None);
}

/// A capture of the carry would read it during the inner passes, after
/// they start writing it: refused for the carry's own register and for a
/// second load of the carried input under a different register.
#[test]
fn an_inner_capture_of_the_carry_refuses_the_link() {
    assert_eq!(
        outer_home(&nested(Inner::Updates, Outer::CaptureSame)),
        None
    );
    assert_eq!(
        outer_home(&nested(Inner::Updates, Outer::CaptureLoad)),
        None
    );
}

/// `for … loop if flag then <inner fold over v> end if; end for`: the
/// transition's store reads a conditional whose true arm keeps the carry
/// through an inner fold seeded from it and whose `otherwise` arm returns it
/// unchanged. `rebound_otherwise` makes `otherwise` return the other capture
/// instead, a second copy of the carry that is not the carry's storage.
fn branch(rebound_otherwise: bool) -> TypedProgram {
    TypedProgram::construct(profile(), |builder| {
        let input = builder.declare_slot(
            vector8(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let flag = builder.declare_slot(
            SolveValueType::scalar(SolveScalarType::Boolean),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(1),
        )?;
        let output = builder.declare_slot(
            vector8(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(2),
        )?;
        let seed = builder.load(input, span(3))?;
        let other = builder.load(input, span(6))?;
        let flag = builder.load(flag, span(4))?;
        let carried = builder.fold(
            domain(0, 3),
            &[seed],
            &[flag, other],
            span(5),
            |region, carried, captured, _, outputs| {
                let old = region.load(carried[0], span(10))?;
                let flag = region.load(captured[0], span(11))?;
                let other = region.load(captured[1], span(18))?;
                let chosen = region.conditional(
                    flag,
                    &[old, other],
                    vec![vector8()],
                    span(12),
                    |branch, inputs, outputs| {
                        let old = branch.load(inputs[0], span(13))?;
                        let next = inner_fold(branch, old, &[], Inner::Updates)?;
                        branch.store(outputs[0], next, span(14))
                    },
                    |branch, inputs, outputs| {
                        let kept = branch.load(inputs[usize::from(rebound_otherwise)], span(15))?;
                        branch.store(outputs[0], kept, span(16))
                    },
                )?;
                region.store(outputs[0], chosen[0], span(17))
            },
        )?;
        retain(builder);
        builder.store(output, carried[0], span(50))
    })
    .unwrap()
}

/// A conditional whose arms both keep the carry is a link: its result is
/// the one register homed in the transition, and the issued home names its
/// arms, the true arm's inner fold as a chain and `otherwise` as unchanged.
#[test]
fn a_conditional_whose_arms_keep_the_carry_is_issued_as_a_link() {
    let program = branch(false);
    let fold = fold_operation(&program);
    let homes = program.operations()[fold].fold_homes().unwrap();
    let home = homes[0].as_ref().unwrap();
    assert_eq!(home.registers().len(), 1);
    let [arms] = home.arms() else {
        panic!("one conditional link: {home:?}");
    };
    let [yes, no] = arms.arms();
    assert!(matches!(yes, SolveArmHome::Chain(chain) if chain.registers().len() == 1));
    assert!(matches!(no, SolveArmHome::Unchanged));
}

/// An arm that returns another capture than the carry's leaves the carry
/// staged: no arm may hand back storage the transition does not own.
#[test]
fn an_arm_returning_another_capture_is_not_a_link() {
    assert_eq!(outer_home(&branch(true)), None);
}
