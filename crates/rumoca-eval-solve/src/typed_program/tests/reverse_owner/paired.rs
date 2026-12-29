// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::*;
use crate::typed_program::{
    AssertionPolicy, EvalFrame, EvaluationMode, FrameStorage, RecursionChain,
};

fn paired(table: &SolvePureCallTable, inputs: &[TypedValue]) -> Vec<TypedValue> {
    let owner = table.owners().last().unwrap();
    let body = table.paired_directional_body(owner.id()).unwrap().unwrap();
    let tangent = owner.directional().unwrap();
    assert_eq!(inputs.len(), tangent.inputs().len());
    let mut storage = FrameStorage::default();
    let mut frame = EvalFrame::new(
        table,
        &body,
        &mut storage,
        EvaluationMode::directional(AssertionPolicy::Value),
        RecursionChain::ROOT,
        owner.id(),
    );
    for (slot, value) in frame.storage.slots.iter_mut().zip(inputs) {
        *slot = Some(value.clone());
    }
    frame.run();
    assert!(frame.fault.is_none(), "{:?}", frame.fault);
    frame.storage.slots[inputs.len()..][..tangent.outputs().len()]
        .iter()
        .map(|value| value.clone().unwrap())
        .collect()
}

#[test]
fn contraction_groups_each_pair_before_adding_over_the_inner_axis() {
    // Distinguish summing product-rule pairs from two independent matmuls,
    // and distinguish a fused first term from two rounded products.
    let a = 1.0 + 2.0_f64.powi(-35);
    let b = 1.0 - 2.0_f64.powi(-35);
    for (left, right, out) in [
        (&[3][..], &[3][..], &[][..]),
        (&[3], &[3, 2], &[2]),
        (&[2, 3], &[3], &[2]),
        (&[2, 3], &[3, 2], &[2, 2]),
    ] {
        let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
            table.add_owner(
                identity(86),
                vec![real_type(left), real_type(right)],
                vec![SolvePureCallOutput::result(real_type(out))],
                span(3),
                |builder, args, out| {
                    let x = builder.load(args[0], span(4))?;
                    let y = builder.load(args[1], span(5))?;
                    let product = builder.matrix_multiply(x, y, span(6))?;
                    builder.store(out[0], product, span(7))
                },
            )?;
            Ok(())
        })
        .unwrap();
        let rows = if left.len() == 2 { 2 } else { 1 };
        let cols = if right.len() == 2 { 2 } else { 1 };
        let x = |v: [f64; 3]| real_value(left, &v.repeat(rows));
        let y = |v: [f64; 3]| {
            real_value(
                right,
                &v.into_iter()
                    .flat_map(|x| std::iter::repeat_n(x, cols))
                    .collect::<Vec<_>>(),
            )
        };
        let args = [
            x([1., 1., 1.]),
            x([1e20, 0., a]),
            y([1., 1., b]),
            y([-1e20, 0., -1.]),
        ];
        let result = paired(&table, &args);
        let expected = eval_pure_call_directional(&table, table.owners()[0].id(), &args).unwrap();
        assert_eq!(elements(&result[0]), elements(&expected[0]));
        assert_eq!(elements(&result[1]), vec![a.mul_add(b, -1.0); rows * cols]);
        assert_ne!(elements(&result[1]), elements(&expected[1]));
    }
}

#[test]
fn paired_quotient_and_square_root_round_after_scaling_the_direction() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(87),
            vec![real_type(&[3]), real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[3]))],
            span(11),
            |builder, args, out| {
                let x = builder.load(args[0], span(12))?;
                let y = builder.load(args[1], span(13))?;
                let norm = builder.unary(SolveUnaryOperator::Sqrt, x, span(14))?;
                let result = builder.broadcast_binary(
                    SolveBinaryOperator::Divide,
                    norm,
                    y,
                    false,
                    span(15),
                )?;
                builder.store(out[0], result, span(16))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let x = [0.0_f64, 7., 11.];
    let dx = [5.0_f64, 3., 0.12345];
    let (y, dy) = (3.1_f64, 0.17_f64);
    let args = [
        real_value(&[3], &x),
        real_value(&[3], &dx),
        real_value(&[], &[y]),
        real_value(&[], &[dy]),
    ];
    let result = paired(&table, &args);
    let actual = elements(&result[1]);
    for i in 0..3 {
        let root = x[i].sqrt();
        let dr = if root > 0. { 0.5 * dx[i] / root } else { 0. };
        assert_eq!(actual[i], dr.mul_add(y, -root * dy) / (y * y));
    }
}
