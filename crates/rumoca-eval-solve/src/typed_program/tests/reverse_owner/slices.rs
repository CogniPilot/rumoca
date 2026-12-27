//! Reverse primitives used by small tensor operations inside larger maps.
use super::*;
use rumoca_core::native_body::NativeBody;

#[test]
fn overlapping_reads_accumulate_and_replacements_cut_the_original_path() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(2310),
            vec![real_type(&[2, 3]), real_type(&[1, 2])],
            vec![SolvePureCallOutput::result(real_type(&[2, 2]))],
            span(2310),
            |b, inputs, outputs| {
                let matrix = b.load(inputs[0], span(2311))?;
                let patch = b.load(inputs[1], span(2312))?;
                let updated = b.update_slice(matrix, patch, vec![1, 1], span(2313))?;
                let left = b.project_slice(updated, vec![0, 0], vec![2, 2], span(2314))?;
                let right = b.project_slice(updated, vec![0, 1], vec![2, 2], span(2315))?;
                let result = b.binary(SolveBinaryOperator::Add, left, right, span(2316))?;
                b.store(outputs[0], result, span(2317))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let x = [2., 4., 6., 8., 10., 12.];
    let p = [20., 30.];
    let seed = [1., 2., 4., 8.];
    assert_dot_product_identity(
        &table,
        &[
            (&[2, 3], &x, &[0., 1., -1., 1.5, 2.5, 3.5]),
            (&[1, 2], &p, &[-0.5, 0.75]),
        ],
        &[(&[2, 2], &seed)],
    );
    let actual = eval_pure_call_reverse(
        &table,
        table.owners()[0].id(),
        &[
            real_value(&[2, 3], &x),
            real_value(&[1, 2], &p),
            real_value(&[2, 2], &seed),
        ],
    )
    .unwrap();
    assert_eq!(elements(&actual[0]), [6., 10., 28., 50.]);
    assert_eq!(elements(&actual[1]), [1., 3., 2., 4., 0., 0.]);
    assert_eq!(elements(&actual[2]), [12., 8.]);
}

#[test]
fn fused_primal_keeps_cancellation_and_all_three_operands_contribute() {
    let table = SolvePureCallTable::construct(profile(SolveRealFormat::Binary64), |table| {
        table.add_owner(
            identity(2320),
            vec![real_type(&[]), real_type(&[]), real_type(&[])],
            vec![SolvePureCallOutput::result(real_type(&[]))],
            span(2320),
            |b, inputs, outputs| {
                let a = b.load(inputs[0], span(2321))?;
                let b1 = b.load(inputs[1], span(2322))?;
                let c = b.load(inputs[2], span(2323))?;
                let primal = b.native(NativeBody::FusedMultiplyAdd, &[a, b1, c], span(2324))?[0];
                b.store(outputs[0], primal, span(2325))
            },
        )?;
        Ok(())
    })
    .unwrap();
    let h = 2f64.powi(-30);
    let (a, b) = (1. + h, 1. - h);
    assert_dot_product_identity(
        &table,
        &[
            (&[], &[a], &[0.5]),
            (&[], &[b], &[-1.25]),
            (&[], &[-1.], &[0.25]),
        ],
        &[(&[], &[2.])],
    );
    let actual = eval_pure_call_reverse(
        &table,
        table.owners()[0].id(),
        &[a, b, -1., 2.].map(|v| real_value(&[], &[v])),
    )
    .unwrap();
    assert_eq!(
        actual.iter().flat_map(elements).collect::<Vec<_>>(),
        [-h * h, 2. * b, 2. * a, 2.]
    );
}
