use rumoca_core::{SourceId, Span};

use super::{Inlining, ReadState, Reads, inlines_counted};
use crate::typed_program::program::{
    SolveBinaryOperator, SolveCompareOperator, SolveConversionOperator, SolveOperation,
    SolveProgramRegion, SolveRegisterId, SolveSlotId, SolveSpannedOperation, TypedProgram,
};
use crate::{
    SolveArithmeticProfile, SolvePureCallOwnerId, SolveScalarType, SolveSlotAccess,
    SolveStorageClass, SolveValue, SolveValueType,
};

fn span(start: usize) -> Span {
    Span::from_offsets(
        SourceId::from_source_name("solve_print_layout_inlining_fixture.mo"),
        start,
        start + 1,
    )
}

fn real() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(SolveArithmeticProfile::BINARY64))
}

fn integer() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::integer(SolveArithmeticProfile::BINARY64))
}

/// The local inputs of inlining, before any register is marked unread.
struct Program {
    issued: Vec<SolveSpannedOperation>,
    types: Vec<SolveValueType>,
    /// Registers already computed straight into a slot.
    forward_to: Vec<Option<usize>>,
}

/// A program whose operations carry the provenance `span(start)`.
fn program(types: Vec<SolveValueType>, operations: Vec<(SolveOperation, usize)>) -> Program {
    let count = types.len();
    Program {
        issued: operations
            .into_iter()
            .map(|(operation, start)| SolveSpannedOperation {
                operation,
                provenance: span(start),
                fold_homes: None,
                row_contraction: None,
            })
            .collect(),
        types,
        forward_to: vec![None; count],
    }
}

/// The registers each operation reads, by the operand fields these programs
/// use, as the typed operations report them.
fn reads(p: &Program) -> Reads {
    let mut count = vec![0usize; p.types.len()];
    let operands = p
        .issued
        .iter()
        .map(|issued| {
            let mut operands = Vec::new();
            issued.operation().visit_input_registers(|register| {
                count[register.index()] += 1;
                operands.push(register.index());
            });
            operands.sort_unstable();
            operands.dedup();
            operands
        })
        .collect();
    Reads { count, operands }
}

fn inlined_counted(p: &Program, work: &mut usize) -> Vec<bool> {
    let unread = vec![ReadState::Read; p.types.len()];
    let reads = reads(p);
    let served = |register: usize| p.forward_to.get(register).is_some_and(Option::is_some);
    inlines_counted(
        &Inlining {
            issued: &p.issued,
            register_types: &p.types,
            reads: &reads,
            served: &served,
            unread: &unread,
        },
        work,
    )
    .iter()
    .map(Option::is_some)
    .collect()
}

fn inlined(p: &Program) -> Vec<bool> {
    inlined_counted(p, &mut 0)
}

fn load(destination: u32, slot: u32) -> SolveOperation {
    SolveOperation::Load {
        destination: SolveRegisterId(destination),
        slot: SolveSlotId(slot),
    }
}

fn add(destination: u32, lhs: u32, rhs: u32) -> SolveOperation {
    SolveOperation::Binary {
        destination: SolveRegisterId(destination),
        operator: SolveBinaryOperator::Add,
        lhs: SolveRegisterId(lhs),
        rhs: SolveRegisterId(rhs),
    }
}

fn store(slot: u32, source: u32) -> SolveOperation {
    SolveOperation::Store {
        slot: SolveSlotId(slot),
        source: SolveRegisterId(source),
    }
}

#[test]
fn a_single_use_pure_real_chain_is_inlined() {
    let p = program(
        vec![real(), real(), real()],
        vec![
            (load(0, 0), 1),
            (load(1, 1), 1),
            (add(2, 0, 1), 1),
            (store(2, 2), 1),
        ],
    );
    assert_eq!(inlined(&p), vec![true, true, true]);
}

#[test]
fn a_register_with_two_occurrences_keeps_its_temporary() {
    let p = program(
        vec![real(), real()],
        vec![(load(0, 0), 1), (add(1, 0, 0), 1), (store(2, 1), 1)],
    );
    assert_eq!(inlined(&p), vec![false, true]);
}

#[test]
fn a_store_between_definition_and_use_is_a_barrier() {
    // r0 reads slot 0; slot 0 is stored before r0's use.
    let p = program(
        vec![real(), real(), real()],
        vec![
            (load(0, 0), 1),
            (load(1, 1), 1),
            (store(0, 1), 1),
            (add(2, 0, 0), 1),
        ],
    );
    assert!(!inlined(&p)[0]);
}

#[test]
fn a_call_compare_or_integer_operation_between_is_a_barrier() {
    for between in [
        SolveOperation::Call {
            assertion_forwarding: Box::new([]),
            owner: SolvePureCallOwnerId::from_index(0),
            arguments: Box::new([]),
            destinations: Box::new([]),
            state_arguments: Box::new([]),
            state_destinations: Box::new([]),
            runtime_arguments: Box::new([]),
            runtime_destinations: Box::new([]),
        },
        SolveOperation::Compare {
            operator: SolveCompareOperator::Less,
            destination: SolveRegisterId(3),
            lhs: SolveRegisterId(3),
            rhs: SolveRegisterId(3),
        },
        add(3, 3, 3),
    ] {
        let types = vec![real(), real(), real(), integer()];
        let p = program(
            types,
            vec![
                (load(0, 0), 1),
                (between, 1),
                (add(1, 0, 2), 1),
                (store(5, 1), 1),
            ],
        );
        assert!(!inlined(&p)[0], "a barrier keeps r0 materialized");
    }
}

#[test]
fn a_use_inside_a_region_keeps_the_value_materialized() {
    let body = TypedProgram::construct(SolveArithmeticProfile::BINARY64, |builder| {
        let input = builder.declare_slot(
            real(),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(1),
        )?;
        let output = builder.declare_slot(
            real(),
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let read = builder.load(input, span(1))?;
        builder.store(output, read, span(1))
    })
    .unwrap();
    let region = SolveProgramRegion {
        inputs: Box::new([real()]),
        outputs: Box::new([real()]),
        body,
        provenance: span(1),
        broadcast_input: Some(0),
    };
    let p = program(
        vec![
            real(),
            real(),
            SolveValueType::scalar(SolveScalarType::Boolean),
        ],
        vec![
            (load(0, 0), 1),
            (
                SolveOperation::Constant {
                    destination: SolveRegisterId(2),
                    value: SolveValue::boolean(true),
                },
                1,
            ),
            (
                SolveOperation::Conditional {
                    condition: SolveRegisterId(2),
                    captures: Box::new([SolveRegisterId(0)]),
                    destinations: Box::new([SolveRegisterId(1)]),
                    if_true: Box::new(region.clone()),
                    else_ifs: Box::new([]),
                    otherwise: Box::new(region),
                },
                1,
            ),
        ],
    );
    assert!(!inlined(&p)[0]);
}

#[test]
fn a_producer_with_another_source_span_keeps_its_temporary() {
    let p = program(
        vec![real(), real(), real()],
        vec![
            (load(0, 0), 7),
            (load(1, 1), 1),
            (add(2, 0, 1), 1),
            (store(2, 2), 1),
        ],
    );
    assert_eq!(inlined(&p), vec![false, true, true]);
}

#[test]
fn expansion_stops_at_the_depth_bound() {
    // r1 = r0 + r0' chains: depth 1, 2, 3, then the fourth keeps its temporary.
    let p = program(
        vec![real(); 6],
        vec![
            (load(0, 0), 1),
            (add(1, 0, 5), 1),
            (add(2, 1, 5), 1),
            (add(3, 2, 5), 1),
            (add(4, 3, 5), 1),
            (store(9, 4), 1),
            (load(5, 1), 1),
        ],
    );
    let inlined = inlined(&p);
    assert!(inlined[0] && inlined[1] && inlined[2]);
    assert!(!inlined[3], "a fourth level keeps its temporary");
}

/// Regression for the analysis cost: two shared leaves, then `n`
/// independent Real adds each read once by its own store.
fn independent_adds(n: u32) -> (Program, usize) {
    let mut operations = vec![(load(0, 0), 1), (load(1, 1), 1)];
    operations.extend((0..n).map(|i| (add(2 + i, 0, 1), 1)));
    operations.extend((0..n).map(|i| (store(10 + i, 2 + i), 1)));
    let p = program(vec![real(); 2 + n as usize], operations);
    let mut work = 0;
    inlined_counted(&p, &mut work);
    (p, work)
}

#[test]
fn the_eligibility_pass_avoids_quadratic_work() {
    let (small, at_16) = independent_adds(16);
    let (large, at_128) = independent_adds(128);
    // Every store is a barrier, so only the first add reaches its store
    // with nothing impure in between.
    for (p, n) in [(&small, 16), (&large, 128)] {
        let mut expected = vec![false; 2 + n];
        expected[2] = true;
        assert_eq!(inlined(p), expected);
    }
    // 8x the operations may cost at most ~8x the work; the earlier
    // per-definition scans grew it 64x or more.
    assert!(
        at_128 <= 9 * at_16,
        "work grew from {at_16} at n=16 to {at_128} at n=128"
    );
}

#[test]
fn expansion_stops_at_the_operator_cap() {
    // r0, r1 are shared leaves; r4 and r7 each hold 3 operators. r4 fits
    // r8's statement (1 + 3), r7 would make it 7 and keeps its own line,
    // and r8's 4 then fit the store.
    let p = program(
        vec![real(); 9],
        vec![
            (load(0, 0), 1),
            (load(1, 1), 1),
            (add(2, 0, 1), 1),
            (add(3, 0, 1), 1),
            (add(4, 2, 3), 1),
            (add(5, 0, 1), 1),
            (add(6, 0, 1), 1),
            (add(7, 5, 6), 1),
            (add(8, 4, 7), 1),
            (store(2, 8), 1),
        ],
    );
    assert_eq!(
        inlined(&p),
        vec![false, false, true, true, true, true, true, false, true]
    );
}

#[test]
fn served_or_integer_registers_are_never_inlined() {
    let mut p = program(
        vec![real(), real()],
        vec![(load(0, 0), 1), (add(1, 0, 0), 1), (store(2, 1), 1)],
    );
    p.forward_to[1] = Some(3);
    assert!(
        !inlined(&p)[1],
        "a forwarded register is computed into its slot"
    );
    let p = program(
        vec![integer(), real()],
        vec![
            (load(0, 0), 1),
            (
                SolveOperation::Convert {
                    operator: SolveConversionOperator::IntegerToReal,
                    destination: SolveRegisterId(1),
                    operand: SolveRegisterId(0),
                },
                1,
            ),
            (store(2, 1), 1),
        ],
    );
    assert_eq!(inlined(&p), vec![false, true], "only Real scalars inline");
}
