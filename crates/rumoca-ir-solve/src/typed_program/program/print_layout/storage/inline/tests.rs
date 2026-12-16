//! Moved with the pass from the C printer, whose JSON programs they build.

use serde_json::{Value, json};

use super::{Inlining, ReadState, Reads, inlines_counted};

fn span(start: u64) -> Value {
    json!({ "source": "1", "start": start, "end": start + 1 })
}

fn real() -> Value {
    json!({ "scalar": { "kind": "real" }, "dimensions": [] })
}

/// A serialized program over `types.len()` registers, every register read.
struct Program {
    issued: Vec<Value>,
    types: Vec<Value>,
    /// Registers already computed straight into a slot.
    forward_to: Vec<Option<usize>>,
}

/// A program whose operations carry the provenance `span(start)`.
fn program(types: Vec<Value>, operations: Vec<(Value, u64)>) -> Program {
    let count = types.len();
    Program {
        issued: operations
            .into_iter()
            .map(|(operation, start)| json!({ "operation": operation, "provenance": span(start) }))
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
            let operation = &issued["operation"];
            let mut operands: Vec<usize> = ["operand", "lhs", "rhs", "source"]
                .iter()
                .filter_map(|field| operation[*field].as_u64())
                .chain(
                    operation["captures"]
                        .as_array()
                        .into_iter()
                        .flatten()
                        .filter_map(Value::as_u64),
                )
                .map(|register| usize::try_from(register).unwrap())
                .collect();
            operands.iter().for_each(|register| count[*register] += 1);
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

fn load(destination: u64, slot: u64) -> Value {
    json!({ "operation": "load", "destination": destination, "slot": slot })
}

fn add(destination: u64, lhs: u64, rhs: u64) -> Value {
    json!({ "operation": "binary", "operator": "add", "destination": destination, "lhs": lhs, "rhs": rhs })
}

fn store(slot: u64, source: u64) -> Value {
    json!({ "operation": "store", "slot": slot, "source": source })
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
        json!({ "operation": "call", "owner": 0, "arguments": [], "destinations": [] }),
        json!({ "operation": "compare", "operator": "less", "destination": 3, "lhs": 3, "rhs": 3 }),
        json!({ "operation": "binary", "operator": "add", "destination": 3, "lhs": 3, "rhs": 3 }),
    ] {
        let mut types = vec![real(), real(), real()];
        types.push(json!({ "scalar": { "kind": "integer" }, "dimensions": [] }));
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
    let p = program(
        vec![real(), real()],
        vec![
            (load(0, 0), 1),
            (
                json!({ "operation": "conditional", "captures": [0], "destinations": [1] }),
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
fn independent_adds(n: u64) -> (Program, usize) {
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
        vec![
            json!({ "scalar": { "kind": "integer" }, "dimensions": [] }),
            real(),
        ],
        vec![
            (load(0, 0), 1),
            (
                json!({ "operation": "convert", "operator": "integer_to_real", "destination": 1, "operand": 0 }),
                1,
            ),
            (store(2, 1), 1),
        ],
    );
    assert_eq!(inlined(&p), vec![false, true], "only Real scalars inline");
}
