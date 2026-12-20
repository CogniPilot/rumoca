//! Ordered stores for scalar assignments.

use super::*;
use crate::{
    SolveArithmeticProfile, SolveIntegerDomain, SolvePureCallIdentity, SolvePureCallOutput,
    SolvePureCallSite, SolvePureCallTable, SolveRealFormat, SolveScalarType, SolveValueType,
};
use rumoca_core::{SourceId, Span};

const FLUSH_AT: usize = 16;
const HELD_RANGE_MAX: usize = 64;

fn constant(dst: Reg, value: f64) -> LinearOp {
    LinearOp::Const { dst, value }
}

fn store(src: Reg) -> LinearOp {
    LinearOp::StoreOutput { src }
}

fn hold(local: usize, src: Reg) -> HeldItem {
    HeldItem::Hold { local, src }
}

fn held(slot: usize, local: usize) -> HeldStore {
    HeldStore { slot, local }
}

fn deferred(items: Vec<HeldItem>) -> OpDeferral {
    OpDeferral {
        flush: Vec::new(),
        held: Some(items),
    }
}

fn flushing(stores: Vec<HeldStore>) -> OpDeferral {
    OpDeferral {
        flush: stores,
        held: None,
    }
}

/// Defers `program` whose stores write `slots` in order, one per stored
/// register.
fn defer(program: &[LinearOp], slots: &[&[usize]]) -> DeferredStores {
    let mut next = slots.iter();
    let per_op: Vec<&[usize]> = program
        .iter()
        .map(|op| match op {
            LinearOp::StoreOutput { .. } | LinearOp::StoreOutputRange { .. } => {
                *next.next().expect("a slot list per store")
            }
            _ => &[],
        })
        .collect();
    defer_stores(
        program,
        &per_op,
        &[],
        NonZeroUsize::new(FLUSH_AT).unwrap(),
        HELD_RANGE_MAX,
    )
}

/// Every flush of a program, in order, as the number of values each stores.
fn flush_sizes(plan: &DeferredStores) -> Vec<usize> {
    let mut sizes = Vec::new();
    for op in &plan.ops {
        if !op.flush.is_empty() {
            sizes.push(op.flush.len());
        }
        sizes.extend(op.held.iter().flatten().filter_map(|item| match item {
            HeldItem::Flush(stores) => Some(stores.len()),
            HeldItem::Hold { .. } => None,
        }));
    }
    if !plan.end.is_empty() {
        sizes.push(plan.end.len());
    }
    sizes
}

fn span() -> Span {
    Span::from_offsets(SourceId::from_source_name("DeferredStores.mo"), 0, 1)
}

/// A pure call of one real returning it.
fn call_site() -> SolvePureCallSite {
    let profile =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
    let real = SolveValueType::scalar(SolveScalarType::real(profile));
    let table = SolvePureCallTable::construct(profile, |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![real.clone()],
            vec![SolvePureCallOutput::result(real)],
            span(),
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], span())?;
                builder.store(outputs[0], value, span())
            },
        )?;
        Ok(())
    })
    .expect("a passthrough owner constructs");
    table.owners()[0].call_site()
}

/// A register a later operation reuses was copied where its store stood,
/// and both values are stored at the end.
#[test]
fn a_held_value_is_copied_where_its_store_stood() {
    let program = [constant(0, 1.0), store(0), constant(0, 2.0), store(0)];
    let plan = defer(&program, &[&[5], &[6]]);
    assert_eq!(
        plan.ops,
        vec![
            OpDeferral::default(),
            deferred(vec![hold(0, 0)]),
            OpDeferral::default(),
            deferred(vec![hold(1, 0)]),
        ]
    );
    assert_eq!(plan.end, vec![held(5, 0), held(6, 1)]);
}

/// A program that reads back a slot it holds stores it first; a read of
/// another slot does not.
#[test]
fn a_program_reading_its_own_output_stores_it_first() {
    let program = [
        constant(0, 1.0),
        store(0),
        LinearOp::LoadY { dst: 1, index: 7 },
        LinearOp::LoadY { dst: 2, index: 5 },
        store(2),
    ];
    let plan = defer(&program, &[&[5], &[8]]);
    assert_eq!(plan.ops[2], OpDeferral::default());
    assert_eq!(plan.ops[3], flushing(vec![held(5, 0)]));
    assert_eq!(plan.end, vec![held(8, 1)]);
}

/// A coordinate range load overlapping a held slot stores it first.
#[test]
fn a_coordinate_range_over_a_held_slot_stores_it_first() {
    let program = [
        constant(0, 1.0),
        store(0),
        LinearOp::TensorLoad {
            dst_start: 1,
            input: TensorInputKind::Y,
            input_start: 3,
            count: 4,
            seed_start: None,
            lanes: 1,
        },
    ];
    let plan = defer(&program, &[&[6]]);
    assert_eq!(plan.ops[2], flushing(vec![held(6, 0)]));
    assert!(plan.end.is_empty());
}

/// A pure call may fail the program: every held value is stored before it.
#[test]
fn a_call_stores_every_held_value_first() {
    let program = [
        constant(0, 1.0),
        store(0),
        LinearOp::PureCall {
            dst_start: 1,
            input_starts: vec![0].into(),
            site: call_site(),
        },
        store(1),
    ];
    let plan = defer(&program, &[&[3], &[4]]);
    assert_eq!(plan.ops[2], flushing(vec![held(3, 0)]));
    assert_eq!(plan.ops[3], deferred(vec![hold(1, 1)]));
    assert_eq!(plan.end, vec![held(4, 1)]);
}

/// At most `FLUSH_AT` values are held: the store that reaches it flushes.
#[test]
fn a_full_hold_is_stored_at_once() {
    let mut program = vec![constant(0, 1.0)];
    program.extend((0..=FLUSH_AT).map(|_| store(0)));
    let slots: Vec<Vec<usize>> = (0..=FLUSH_AT).map(|k| vec![100 + k]).collect();
    let slots: Vec<&[usize]> = slots.iter().map(Vec::as_slice).collect();
    let plan = defer(&program, &slots);
    let last_full = &plan.ops[FLUSH_AT];
    assert_eq!(
        last_full.held,
        Some(vec![
            hold(FLUSH_AT - 1, 0),
            HeldItem::Flush((0..FLUSH_AT).map(|k| held(100 + k, k)).collect()),
        ])
    );
    assert_eq!(plan.end, vec![held(100 + FLUSH_AT, FLUSH_AT)]);
    assert_eq!(flush_sizes(&plan), vec![FLUSH_AT, 1]);
}

/// A range store holds each element; a range wider than `HELD_RANGE_MAX`
/// keeps its loop and stores what is held first.
#[test]
fn a_range_store_holds_its_elements_and_a_wide_one_stores_in_place() {
    let program = [
        LinearOp::StoreOutputRange {
            start: 2,
            count: 3,
            stride: 2,
        },
        LinearOp::StoreOutputRange {
            start: 0,
            count: HELD_RANGE_MAX + 1,
            stride: 1,
        },
    ];
    let wide: Vec<usize> = (20..21 + HELD_RANGE_MAX).collect();
    let plan = defer(&program, &[&[10, 11, 12], &wide]);
    assert_eq!(
        plan.ops[0],
        deferred(vec![hold(0, 2), hold(1, 4), hold(2, 6)])
    );
    assert_eq!(
        plan.ops[1],
        flushing(vec![held(10, 0), held(11, 1), held(12, 2)])
    );
    assert!(plan.end.is_empty());
}

#[test]
fn assignment_plan_uses_this_programs_checked_output_placements() {
    let block = ScalarProgramBlock::with_output_indices(
        vec![
            vec![constant(0, 1.0), store(0)],
            vec![
                constant(0, 2.0),
                store(0),
                LinearOp::LoadY { dst: 1, index: 8 },
                store(1),
            ],
        ],
        vec![span(); 2],
        vec![2, 8, 11],
    )
    .unwrap();
    let width = NonZeroUsize::new(FLUSH_AT).unwrap();
    let ops = block.program(1).unwrap();
    let plan = block
        .deferred_assignment_stores(1, ops, &[], width, HELD_RANGE_MAX)
        .unwrap();
    assert_eq!(plan.flush_before(2).unwrap(), [held(8, 0)]);
    assert_eq!(plan.end(), [held(11, 1)]);
    assert!(
        block
            .deferred_assignment_stores(1, ops, &[None], width, HELD_RANGE_MAX)
            .is_none()
    );
    // Renumbered registers name the held values; another program does not.
    let renumbered = [
        constant(5, 2.0),
        store(5),
        LinearOp::LoadY { dst: 6, index: 8 },
        store(6),
    ];
    let plan = block
        .deferred_assignment_stores(1, &renumbered, &[], width, HELD_RANGE_MAX)
        .unwrap();
    assert!(plan.held_at(1).unwrap().contains(&hold(0, 5)));
    assert!(
        block
            .deferred_assignment_stores(1, &renumbered[..2], &[], width, HELD_RANGE_MAX)
            .is_none()
    );
}
