use super::tests::{Experiment, Oscillator, scalar};

#[test]
fn work_counts_keep_all_steps_and_host_calls_across_resets() {
    let mut test = scalar(|_, x| -x, -1.0, 0.001, 1.0);
    assert_eq!(test.work.rhs_evaluations, 1);
    test.advance(1.0).unwrap();
    assert_eq!(test.work.steps, 1);
    assert_eq!(test.work.jacobian_products, 1);
    assert_eq!(test.work.factorizations, 1);
    assert_eq!(test.work.newton_iterations, 1);
    assert_eq!(test.work.rhs_evaluations, 4);
    test.advance(1.0).unwrap();
    assert_eq!(test.work.steps, 2);
    assert_eq!(test.work.factorizations, 1);
    test.reset(1.0, &[2.0]);
    assert_eq!(test.work.rhs_evaluations, 8);
    test.advance(1.1).unwrap();
    assert_eq!(test.work.steps, 3);
    assert_eq!(test.work.jacobian_products, 2);
}

#[test]
fn disjoint_certified_rows_share_one_product_and_empty_columns_are_skipped() {
    let mut test = Experiment::new(Oscillator, 1e-5, 1e-6, &[1.0, 0.0], &[vec![1], vec![0]]);
    let step = test.advance(1.0).unwrap();
    let t = step.accepted_time();
    assert!((step.accepted_states()[0] - t.cos()).abs() < 1e-9);
    assert!((step.accepted_states()[1] + t.sin()).abs() < 1e-9);
    assert_eq!(test.work.jacobian_products, 1);
    let mut empty = Experiment::new(
        super::tests::Scalar(|_, _| 1.0, 0.0),
        1e-3,
        1e-6,
        &[0.0],
        &[vec![]],
    );
    empty.advance(1.0).unwrap();
    assert_eq!(empty.work.jacobian_products, 0);
}

#[test]
fn reinitialization_reuses_only_the_structure_when_the_equation_changes() {
    use super::{Equations, MeNumericalFailure, tests::Scalar};
    let mut test = scalar(|_, _| 0.0, 0.0, 1e-3, 1.0);
    test.advance(0.1).unwrap();
    let before = test.work;
    let next = Scalar(|_t, x| -10.0 * x, -10.0);
    let mut calls = Equations::new(&next, &mut test.work);
    test.method
        .restart(
            &mut calls,
            0.1,
            &[2.0],
            &[1.0],
            MeNumericalFailure::Construction,
        )
        .unwrap();
    assert_eq!(calls.counts.jacobian_products, before.jacobian_products + 1);
    assert_eq!(test.method.history.regular_steps, 0);
    assert!(test.method.history.sample(0.0, &mut [0.0]).is_err());
    test.method.advance(&mut calls, 0.2).unwrap();
    assert!(test.work.factorizations > before.factorizations);
    let elapsed = test.method.history.time - 0.1;
    let expected = 2.0 * (-10.0 * elapsed).exp();
    assert!((test.sample(test.method.history.time)[0] - expected).abs() < 2e-6);
}
