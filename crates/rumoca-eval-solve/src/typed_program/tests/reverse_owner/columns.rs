// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use crate::typed_program::{
    AssertionPolicy, EvalFrame, EvaluationMode, FrameStorage, RecursionChain,
};

fn compare(table: SolvePureCallTable, arguments: &[TypedValue]) {
    let owner = table.owners().last().unwrap();
    let forward = table.forward_pullback(owner.id()).unwrap().unwrap();
    let reverse = owner.reverse().unwrap();
    assert_eq!(forward.inputs(), reverse.inputs());
    assert_eq!(forward.outputs(), reverse.outputs());
    let expected = eval_pure_call_reverse(&table, owner.id(), arguments).unwrap();
    let mut storage = FrameStorage::default();
    let mut frame = EvalFrame::new(
        &table,
        forward.body(),
        &mut storage,
        EvaluationMode::directional(AssertionPolicy::Value),
        RecursionChain::ROOT,
        owner.id(),
    );
    for (slot, value) in frame.storage.slots.iter_mut().zip(arguments) {
        *slot = Some(value.clone());
    }
    frame.run();
    assert!(frame.fault.is_none(), "{:?}", frame.fault);
    let results = &frame.storage.slots[arguments.len()..];
    for (actual, expected) in results.iter().zip(expected) {
        let actual = actual.as_ref().unwrap();
        assert_eq!(actual.value_type(), expected.value_type());
        for (a, b) in elements(actual).into_iter().zip(elements(&expected)) {
            assert!((a - b).abs() < 1e-11 * (1.0 + b.abs()), "{a} vs {b}");
        }
    }
}

#[test]
fn mixed_matrix_vector_and_scalar_seeds_through_a_linear_solve() {
    compare(
        straight_line_table(),
        &[
            real_value(&[3, 3], &A),
            real_value(&[3], &B),
            real_value(&[], &[1.5]),
            real_value(&[3], &[0.2, -0.5, 0.8]),
            real_value(&[], &[-3.0]),
            real_value(&[3, 3], &[1., 0., 2., 0., 1., -1., 2., 1., 0.]),
        ],
    );
}

#[test]
fn array_only_nested_calls_do_not_materialize_a_jacobian() {
    let table = inlined::snapshots();
    let forward = table
        .forward_pullback(table.owners()[1].id())
        .unwrap()
        .unwrap();
    assert!(
        forward
            .body()
            .register_types()
            .iter()
            .all(|t| t.scalar_count() <= 64)
    );
    assert!(forward.body().operations().len() < 64);
    compare(
        table,
        &[
            real_value(&[64], &[0.25; 64]),
            real_value(&[64], &[2.0; 64]),
            real_value(&[64], &[-5.0; 64]),
        ],
    );
}
