//! Splitting cotangents across promoted operands and repeated uses.
use super::*;

fn joined(axis: u32, middle: &[u32], result: &[u32]) -> SolvePureCallTable {
    SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(2350),
            vec![real_type(&[2]), real_type(middle)],
            vec![SolvePureCallOutput::result(real_type(result))],
            span(2350),
            |builder, inputs, outputs| {
                let x = builder.load(inputs[0], span(2351))?;
                let y = builder.load(inputs[1], span(2352))?;
                let joined = builder.concatenate(axis, &[x, y, x], span(2353))?;
                builder.store(outputs[0], joined, span(2354))
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn repeated_vectors_and_a_scalar_form_one_column() {
    let table = joined(0, &[], &[5, 1]);
    let x = [1., 2.];
    let y = [3.];
    let seed = [1., 2., 4., 8., 16.];
    assert_dot_product_identity(
        &table,
        &[(&[2], &x, &[-2., 1.5]), (&[], &y, &[5.])],
        &[(&[5, 1], &seed)],
    );
    let actual = eval_pure_call_reverse(
        &table,
        table.owners()[0].id(),
        &[
            real_value(&[2], &x),
            real_value(&[], &y),
            real_value(&[5, 1], &seed),
        ],
    )
    .unwrap();
    assert_eq!(elements(&actual[0]), [1., 2., 3., 1., 2.]);
    assert_eq!(elements(&actual[1]), [9., 18.]);
    assert_eq!(elements(&actual[2]), [4.]);
}

#[test]
fn promoted_vector_columns_surround_a_matrix() {
    let table = joined(1, &[2, 2], &[2, 4]);
    let x = [1., 2.];
    let y = [3., 4., 5., 6.];
    let seed = [1., 2., 4., 8., 16., 32., 64., 128.];
    assert_dot_product_identity(
        &table,
        &[(&[2], &x, &[-2., 1.5]), (&[2, 2], &y, &[1., -2., 3., 4.])],
        &[(&[2, 4], &seed)],
    );
    let actual = eval_pure_call_reverse(
        &table,
        table.owners()[0].id(),
        &[
            real_value(&[2], &x),
            real_value(&[2, 2], &y),
            real_value(&[2, 4], &seed),
        ],
    )
    .unwrap();
    assert_eq!(elements(&actual[0]), [1., 3., 4., 1., 2., 5., 6., 2.]);
    assert_eq!(elements(&actual[1]), [9., 144.]);
    assert_eq!(elements(&actual[2]), [2., 4., 32., 64.]);
}
