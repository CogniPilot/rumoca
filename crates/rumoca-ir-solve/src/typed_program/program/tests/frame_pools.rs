//! The pools an owner's array registers share (`TypedProgram::frame_layout`).
//!
//! An operation references exactly the registers its visitors name; no other
//! number it holds (an element index, an extent, a provenance offset) extends
//! a register's life.

use super::*;
use crate::{SolveRegionField, SolveRegionStep};

fn vector() -> SolveValueType {
    SolveValueType::tensor(SolveScalarType::real(profile()), vec![3]).unwrap()
}

fn at(offset: usize) -> Span {
    span(100 + offset)
}

fn slots<'p>(
    builder: &mut TypedProgramBuilder<'p>,
) -> Result<(ProgramSlot<'p>, ProgramSlot<'p>), SolveProgramConstructionError> {
    let input = builder.declare_slot(
        vector(),
        SolveStorageClass::Input,
        SolveSlotAccess::ReadOnly,
        at(0),
    )?;
    let output = builder.declare_slot(
        vector(),
        SolveStorageClass::Output,
        SolveSlotAccess::ReadWrite,
        at(1),
    )?;
    Ok((input, output))
}

/// `x = -loaded; y = x + x; store y`, the body of both arms below: `x` is an
/// array with two reads, so it needs storage of its own.
fn arm<'r>(
    region: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
    offset: usize,
) -> Result<(), SolveProgramConstructionError> {
    let loaded = region.load(inputs[0], at(offset))?;
    let x = region.unary(SolveUnaryOperator::Negate, loaded, at(offset + 1))?;
    let y = region.binary(SolveBinaryOperator::Add, x, x, at(offset + 2))?;
    region.store(outputs[0], y, at(offset + 3))
}

/// Arrays whose lives are strictly disjoint share one pool; arrays alive at
/// the same operation do not; a load read in place has no storage at all.
#[test]
fn arrays_with_disjoint_lives_share_a_pool() {
    let program = TypedProgram::construct(profile(), |builder| {
        let (input, output) = slots(builder)?;
        let a = builder.load(input, at(2))?;
        let b = builder.unary(SolveUnaryOperator::Negate, a, at(3))?;
        let c = builder.binary(SolveBinaryOperator::Add, b, b, at(4))?;
        let d = builder.binary(SolveBinaryOperator::Add, c, c, at(5))?;
        let e = builder.binary(SolveBinaryOperator::Add, d, d, at(6))?;
        builder.store(output, e, at(7))
    })
    .unwrap();
    let issued = program.frame_layout().unwrap();
    let [owner] = issued.programs() else {
        panic!("one program, the owner: {issued:?}");
    };
    assert!(owner.path().is_empty());
    let pool_of = owner.pool_of();
    assert_eq!(pool_of[0], None, "the load is read in place");
    // b lives over operations 1..=2, c over 2..=3, d over 3..=4.
    assert!(pool_of[1].is_some());
    assert_eq!(pool_of[1], pool_of[3], "b and d never live together");
    assert!(pool_of[2].is_some());
    assert_ne!(pool_of[1], pool_of[2], "c is written while b is read");
    assert!(
        issued
            .pools()
            .iter()
            .all(|pool| pool.scalar_count() == 3
                && pool.scalar() == SolveScalarType::real(profile()))
    );
}

/// An element index that equals a dead register's id does not keep that
/// register alive: `b` dies at `c`, so `d`, read by a projection at index 1
/// (`b`'s id), shares `b`'s pool.
#[test]
fn an_element_index_is_not_a_register_reference() {
    let program = TypedProgram::construct(profile(), |builder| {
        let (input, output) = slots(builder)?;
        let a = builder.load(input, at(2))?;
        let b = builder.unary(SolveUnaryOperator::Negate, a, at(3))?;
        let c = builder.binary(SolveBinaryOperator::Add, b, b, at(4))?;
        let d = builder.unary(SolveUnaryOperator::Negate, c, at(5))?;
        let e = builder.project_element(d, vec![1], at(6))?;
        let f = builder.fill(e, vec![3], at(7))?;
        builder.store(output, f, at(8))
    })
    .unwrap();
    let issued = program.frame_layout().unwrap();
    let [owner] = issued.programs() else {
        panic!("one program, the owner: {issued:?}");
    };
    let pool_of = owner.pool_of();
    assert!(pool_of[1].is_some() && pool_of[3].is_some());
    assert_eq!(pool_of[1], pool_of[3], "b is dead when d is written");
}

/// A value a conditional captures stays live through both arms, so no arm
/// register shares its pool; the two arms never run together, so their
/// registers share one. Each nested program is issued with the steps that
/// lead to it.
#[test]
fn a_captured_array_stays_live_through_the_regions_that_read_it() {
    let program = TypedProgram::construct(profile(), |builder| {
        let (input, output) = slots(builder)?;
        let a = builder.load(input, at(2))?;
        let b = builder.unary(SolveUnaryOperator::Negate, a, at(3))?;
        let condition = builder.constant(SolveValue::boolean(true), at(4))?;
        let results = builder.conditional(
            condition,
            &[b],
            vec![vector()],
            at(5),
            |region, inputs, outputs| arm(region, inputs, outputs, 10),
            |region, inputs, outputs| arm(region, inputs, outputs, 20),
        )?;
        let c = builder.binary(SolveBinaryOperator::Add, results[0], b, at(6))?;
        builder.store(output, c, at(7))
    })
    .unwrap();
    let issued = program.frame_layout().unwrap();
    let [if_true, if_false, owner] = issued.programs() else {
        panic!("both arms, then the owner: {issued:?}");
    };
    let step = |region| {
        let [step]: [SolveRegionStep; 1] = match region {
            SolveRegionField::IfTrue => if_true.path(),
            _ => if_false.path(),
        }
        .try_into()
        .unwrap();
        (step.operation(), step.region())
    };
    assert_eq!(
        step(SolveRegionField::IfTrue),
        (3, SolveRegionField::IfTrue)
    );
    assert_eq!(
        step(SolveRegionField::Otherwise),
        (3, SolveRegionField::Otherwise)
    );
    assert!(owner.path().is_empty());
    let captured = owner.pool_of()[1];
    let result = owner.pool_of()[3];
    let in_true = if_true.pool_of()[1];
    let in_false = if_false.pool_of()[1];
    assert!(captured.is_some() && result.is_some() && in_true.is_some());
    assert_eq!(in_true, in_false, "the arms never run together");
    assert_ne!(captured, in_true, "the capture is read inside the arm");
    assert_ne!(result, in_true, "the result is written by the arm");
    assert_ne!(captured, result, "both are read after the conditional");
}

#[test]
fn compact_pool_lends_only_a_sufficient_prefix_after_the_last_use() {
    for (sizes, expected) in [([5, 3], 1), ([3, 5], 2)] {
        let program = TypedProgram::construct(profile(), |builder| {
            for n in sizes {
                let ty = SolveValueType::tensor(SolveScalarType::real(profile()), vec![n]).unwrap();
                let input = builder.declare_slot(
                    ty.clone(),
                    SolveStorageClass::Input,
                    SolveSlotAccess::ReadOnly,
                    at(0),
                )?;
                let output = builder.declare_slot(
                    ty,
                    SolveStorageClass::Output,
                    SolveSlotAccess::ReadWrite,
                    at(1),
                )?;
                let x = builder.load(input, at(2))?;
                let y = builder.unary(SolveUnaryOperator::Negate, x, at(3))?;
                let z = builder.binary(SolveBinaryOperator::Add, y, y, at(4))?;
                builder.store(output, z, at(5))?;
            }
            Ok(())
        })
        .unwrap();
        assert_eq!(program.frame_layout().unwrap().pools().len(), 2);
        let compact = program.compact_frame_layout().unwrap();
        assert_eq!(compact.pools().len(), expected);
        assert_eq!(compact.pools()[0].scalar_count(), sizes[0]);
    }
}
