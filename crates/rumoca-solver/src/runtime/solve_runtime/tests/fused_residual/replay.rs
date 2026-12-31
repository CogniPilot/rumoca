//! The checked residual selection also owns the affine solution snapshot.

use super::*;
use crate::runtime::projection::project_algebraics;

#[test]
fn replay_reads_discarded_index_checks_and_skips_unread_gaps() {
    use crate::runtime::execution_inputs::{ExecutionInputs, Extent};
    use solve::LinearOp as L;
    let block = spanned_block(
        vec![vec![
            L::LoadY { dst: 0, index: 0 },
            L::LoadY { dst: 1, index: 2 },
            L::LoadIndexedRegister {
                dst: 2,
                base: 1,
                stride: 1,
                dimensions: Box::new([1]),
                indices: Box::new([solve::TensorIndex::Runtime(0)]),
            },
            L::StoreOutput { src: 1 },
        ]],
        "complete_reads.mo",
    );
    let mut extent = Extent::default();
    let reads = ExecutionInputs::for_affine_origin(&block, &[], &mut extent).unwrap();
    assert_eq!(extent.packed, 2);
    assert!(!extent.fits(&[0.0; 2], &[]));
    let mut saved = [0.0; 2];
    let mut changed = |y: &[f64]| reads.update((y, &[], 0.0), 0, &mut saved);
    assert!(changed(&[0.0, 0.0, 3.0]));
    assert!(!changed(&[0.0, 2.0, 3.0]));
    assert!(changed(&[1.0, 2.0, 3.0]));

    // The block overwrites y[2] at the origin. The discarded check still
    // reads y[0], including its sign bit, and a hit must fit both slots.
    let mut extent = Extent::default();
    let origin = ExecutionInputs::for_affine_origin(&block, &[2], &mut extent).unwrap();
    assert_eq!(extent.packed, 1);
    assert!(!extent.fits(&[0.0; 2], &[]));
    assert!(extent.fits(&[0.0; 3], &[]));
    assert!(origin.matches((&[0.0, 1.0, 9.0], &[], 0.0), 0, &[0.0]));
    assert!(!origin.matches((&[-0.0, 1.0, 9.0], &[], 0.0), 0, &[0.0]));
}

fn batched(model: &solve::SolveModel) -> (SolveRuntime, Rc<Counts>) {
    let counts = Rc::new(Counts {
        batches: true,
        ..Default::default()
    });
    let runtime =
        SolveRuntime::new_fixture_with_backend(model, Rc::new(CountingBackend(Rc::clone(&counts))))
            .unwrap();
    (runtime, counts)
}

#[test]
fn repeat_affine_projection_reuses_the_solution_only_at_identical_inputs() {
    let (runtime, counts) = batched(&fused_model());
    let projection = super::super::native_projection_jvp::selected_projection(&runtime, false);
    let project = |start, parameter, t, tol| {
        let mut y = [start; 5];
        reset(&counts);
        project_algebraics(&projection, &mut y, &[parameter], t, 0, tol).unwrap();
        assert_eq!(y, [0.0, 0.0, 0.0, 0.0, parameter]);
        counts.fused.get()
    };
    assert!(project(-1.0, 0.5, 0.0, 1e-9) > 0);
    // Neither the incoming guess nor time occurs in the origin residual.
    assert_eq!(project(40.0, 0.5, 2.0, 1e-9), 0);
    assert!(project(40.0, 0.75, 2.0, 1e-9) > 0);
    // An endpoint, a midpoint check, then another read at the endpoint.
    assert_eq!(project(3.0, 0.5, 2.0, 1e-9), 0);
    assert!(project(40.0, 0.75, 2.0, 1e-12) > 0);
    assert_eq!(project(1.0, 0.75, 3.0, 1e-12), 0);
    assert_eq!(project(1.0, 0.5, 3.0, 1e-9), 0);
    assert!(
        project(1.0, 0.75, 3.0, 1e-9) > 0,
        "earliest input was evicted"
    );
}

#[test]
fn time_and_parameter_bits_key_the_origin_and_a_fault_revokes_it() {
    use solve::{BinaryOp as B, LinearOp as L};
    let mut primal = rows(false);
    primal[2] = vec![
        L::LoadY { dst: 0, index: 4 },
        L::LoadP { dst: 1, index: 0 },
        L::LoadTime { dst: 2 },
        L::Binary {
            dst: 3,
            op: B::Add,
            lhs: 1,
            rhs: 2,
        },
        L::Binary {
            dst: 4,
            op: B::Sub,
            lhs: 0,
            rhs: 3,
        },
        L::StoreOutput { src: 4 },
    ];
    let (runtime, counts) = batched(&fused_model_with(primal));
    let projection = super::super::native_projection_jvp::selected_projection(&runtime, false);
    let mut y = Y;
    let project = |y: &mut [f64], p, t| {
        reset(&counts);
        project_algebraics(&projection, y, &[p], t, 0, 1e-9)
    };
    project(&mut y, 0.0, 1.0).unwrap();
    assert_eq!(y[4], 1.);
    project(&mut y, -0.0, 1.0).unwrap();
    assert_ne!(counts.fused.get(), 0, "parameter sign bit changed");
    project(&mut y, -0.0, 1.0).unwrap();
    assert_eq!(counts.fused.get(), 0);
    project(&mut y, -0.0, 2.0).unwrap();
    assert_eq!(y[4], 2.0);

    counts.fail_fused.set(true);
    counts.fail_pair.set(true);
    let before = y;
    assert!(project(&mut y, 0.5, 2.0).is_err());
    assert_eq!(y, before);
    counts.fail_fused.set(false);
    counts.fail_pair.set(false);
    project(&mut y, -0.0, 2.0).unwrap();
    assert_ne!(counts.fused.get(), 0, "a fault must revoke both snapshots");
    project(&mut y, 0.5, 2.0).unwrap();
    assert_ne!(counts.fused.get(), 0);
    assert_eq!(y[4], 2.5);
}

#[test]
fn a_free_coordinate_keeps_its_current_value_on_every_replay() {
    use solve::{BinaryOp as B, LinearOp as L};
    // The second pair becomes y[2] +/- p[0]*y[3]. At zero gain,
    // the origin solution cannot say anything about y[3].
    let scaled = |derivative| {
        let mut programs = rows(derivative);
        programs[1].splice(
            2..2,
            [
                L::LoadP { dst: 4, index: 0 },
                L::Binary {
                    dst: 1,
                    op: B::Mul,
                    lhs: 1,
                    rhs: 4,
                },
            ],
        );
        programs
    };
    let mut model = fused_model_with(scaled(false));
    set_test_implicit_jvp(&mut model, scaled(true), "scaled_jvp.mo");
    derive_test_structural_artifacts(&mut model);
    let (runtime, counts) = batched(&model);
    let projection = super::super::native_projection_jvp::selected_projection(&runtime, false);
    for (gain, incoming, expected, replayed) in [
        (0.0, 5.0, 5.0, false),
        (0.0, 7.0, 7.0, true),
        (1.0, 7.0, 0.0, false),
        (1.0, 3.0, 0.0, true),
        // A zero in one origin can be free in the other. Each replay
        // must use its own Jacobian support and the new incoming value.
        (0.0, 9.0, 9.0, true),
        (1.0, 5.0, 0.0, true),
    ] {
        let mut y = Y;
        y[3] = incoming;
        reset(&counts);
        project_algebraics(&projection, &mut y, &[gain], 0.0, 0, 1e-9).unwrap();
        assert_eq!(y[3], expected);
        assert_eq!(counts.fused.get() == 0, replayed);
    }
}

fn scalar_trial_model() -> solve::SolveModel {
    use solve::{BinaryOp as B, LinearOp as L};
    let mut primal = rows(false);
    primal[2] = vec![
        L::LoadY { dst: 0, index: 4 },
        L::LoadP { dst: 1, index: 0 },
        L::LoadTime { dst: 2 },
        L::Binary {
            dst: 3,
            op: B::Mul,
            lhs: 0,
            rhs: 0,
        },
        L::Binary {
            dst: 4,
            op: B::Sub,
            lhs: 3,
            rhs: 1,
        },
        L::Binary {
            dst: 5,
            op: B::Add,
            lhs: 4,
            rhs: 2,
        },
        L::StoreOutput { src: 5 },
    ];
    let mut model = fused_model_with(primal);
    let mut jvp = rows(true);
    jvp[2] = vec![
        L::LoadY { dst: 0, index: 4 },
        L::LoadSeed { dst: 1, index: 4 },
        L::Binary {
            dst: 2,
            op: B::Mul,
            lhs: 0,
            rhs: 1,
        },
        L::Binary {
            dst: 3,
            op: B::Add,
            lhs: 2,
            rhs: 2,
        },
        L::StoreOutput { src: 3 },
    ];
    set_test_implicit_jvp(&mut model, jvp, "scalar_trial_jvp.mo");
    let blocks = [0..4, 4..5].map(|range| solve::AlgebraicProjectionBlock {
        rows: range.clone().collect(),
        y_indices: range.collect(),
        tearing: None,
        alternate_charts: Vec::new(),
    });
    model.problem.continuous.algebraic_projection_plan.blocks = Vec::from(blocks).into();
    derive_test_structural_artifacts(&mut model);
    model
}

#[test]
fn a_scalar_trial_is_reused_only_for_identical_reads_and_success() {
    let (runtime, counts) = fused_runtime_with(&scalar_trial_model());
    let projection = super::super::native_projection_jvp::selected_projection(&runtime, false);
    reset(&counts);
    let evaluate =
        |z, p, t, other| projection.eval_implicit_residual_row(4, &[other, 0., 0., 0., z], &[p], t);
    assert_eq!(evaluate(2., 1., 0., 2.).unwrap(), Some(3.));
    assert_eq!(evaluate(2., 1., 0., 3.).unwrap(), Some(3.));
    assert_eq!(counts.single.get(), 1);
    assert_eq!(evaluate(2., 1., -0., 3.).unwrap(), Some(3.));
    assert_eq!(evaluate(2., 4., -0., 3.).unwrap(), Some(0.));
    assert_eq!(evaluate(3., 4., -0., 3.).unwrap(), Some(5.));
    assert_eq!(counts.single.get(), 4);
    counts.fail_single.set(true);
    assert!(evaluate(4., 4., -0., 3.).is_err());
    assert!(evaluate(3., 4., -0., 3.).is_err());
    counts.fail_single.set(false);
    assert_eq!(evaluate(3., 4., -0., 3.).unwrap(), Some(5.));
    assert_eq!(counts.single.get(), 7);
}
