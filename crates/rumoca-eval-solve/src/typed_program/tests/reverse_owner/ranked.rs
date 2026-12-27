// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
//! Reverse a compact rectangular fold without changing its pass order.

use super::*;

const SHAPE: &[u32] = &[6, 6];

fn order_table(upper: i64) -> SolvePureCallTable {
    let mut domain = stepped(1, upper, 2);
    domain.binders.push(StructuredIndexBinder {
        provenance: rumoca_core::IndexBinderProvenance::Generated,
        id: 1,
        display_name: "j".into(),
        lower: 6,
        upper: 1,
        step: -2,
    });
    let format = profile(SolveRealFormat::Binary64);
    SolvePureCallTable::construct(format, |table| {
        table.add_owner(
            identity(9190),
            vec![real_type(SHAPE)],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(9190),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(9191))?;
                let zero = builder.constant(SolveValue::real(format, 0.0), span(9192))?;
                let total = builder.fold(
                    domain.clone(),
                    &[zero],
                    &[x],
                    span(9193),
                    |builder, carried, captured, binders, outputs| {
                        let c = builder.load(carried[0], span(9194))?;
                        let x = builder.load(captured[0], span(9195))?;
                        let i = builder.load(binders[0], span(9196))?;
                        let j = builder.load(binders[1], span(9197))?;
                        let xi = builder.project_element_dynamic(x, &[i, j], span(9198))?;
                        let two = builder.constant(SolveValue::real(format, 2.0), span(9199))?;
                        let twice =
                            builder.binary(SolveBinaryOperator::Multiply, c, two, span(9200))?;
                        let next =
                            builder.binary(SolveBinaryOperator::Add, twice, xi, span(9201))?;
                        builder.store(outputs[0], next, span(9202))
                    },
                )?;
                builder.store(outputs[0], total[0], span(9203))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn each_pass_in_reverse_uses_its_original_tuple_in_reverse_lexicographic_order() {
    // c = 2*c + x[i,j] makes each wrong permutation observable. Neither
    // stride lands on its upper bound, and the axes run in opposite directions.
    for upper in [0, 1, 6] {
        let table = order_table(upper);
        let x: Vec<_> = (1..=36).map(f64::from).collect();
        let direction: Vec<_> = x.iter().rev().copied().collect();
        assert_dot_product_identity(&table, &[(SHAPE, &x, &direction)], &[(&[], &[1.0])]);
        let reverse = eval_pure_call_reverse(
            &table,
            table.owners()[0].id(),
            &[real_value(SHAPE, &x), real_value(&[], &[1.0])],
        )
        .unwrap();
        let mut expected = vec![0.0; 36];
        let mut weight = 1.0;
        for i in [5, 3, 1].into_iter().filter(|i| *i <= upper) {
            for j in [2, 4, 6] {
                expected[((i - 1) * 6 + j - 1) as usize] = weight;
                weight *= 2.0;
            }
        }
        assert_eq!(elements(&reverse[1]), expected);
    }
}
