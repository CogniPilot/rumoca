//! The settled initialization view is a function of the point it is
//! evaluated at: an outer step inside the tolerance band still moves the
//! algebraics it reads.

use super::super::tests::{
    affine_seed_row, derivative_placeholder_row, shifted_variable_residual_row,
    warm_start_test_model,
};
use super::*;

fn spanned_block(rows: Vec<Vec<solve::LinearOp>>, name: &'static str) -> solve::ScalarProgramBlock {
    let span = rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name(name), 1, 2);
    solve::ScalarProgramBlock::with_source_span(
        rows,
        span.require_provenance("settled view fixture").unwrap(),
    )
    .unwrap()
}

/// `x` a state, `z` the algebraic `z + sin(z)/2 - x = 0` (no assignment
/// solves it, so the refresh runs Newton), and one initial row `z - 3` that
/// reads `z` through the settled view.
pub(super) fn settled_read_model() -> solve::SolveModel {
    let mut model = warm_start_test_model();
    use solve::BinaryOp::{Add, Mul, Sub};
    use solve::LinearOp::{Binary, Const, LoadSeed, LoadY, StoreOutput, Unary};
    let half = |op, dst| {
        [
            LoadY { dst: 0, index: 1 },
            Unary { dst: 1, op, arg: 0 },
            Const { dst: 2, value: 0.5 },
            Binary {
                dst,
                op: Mul,
                lhs: 1,
                rhs: 2,
            },
        ]
    };
    let mut z_row = half(solve::UnaryOp::Sin, 3).to_vec();
    z_row.extend([
        Binary {
            dst: 4,
            op: Add,
            lhs: 0,
            rhs: 3,
        },
        LoadY { dst: 5, index: 0 },
        Binary {
            dst: 6,
            op: Sub,
            lhs: 4,
            rhs: 5,
        },
        StoreOutput { src: 6 },
    ]);
    // (1 + cos(z)/2) dz - dx
    let mut z_tangent = half(solve::UnaryOp::Cos, 3).to_vec();
    z_tangent.extend([
        Const { dst: 4, value: 1.0 },
        Binary {
            dst: 5,
            op: Add,
            lhs: 4,
            rhs: 3,
        },
        LoadSeed { dst: 6, index: 1 },
        Binary {
            dst: 7,
            op: Mul,
            lhs: 5,
            rhs: 6,
        },
        LoadSeed { dst: 8, index: 0 },
        Binary {
            dst: 9,
            op: Sub,
            lhs: 7,
            rhs: 8,
        },
        StoreOutput { src: 9 },
    ]);
    model.problem.continuous.implicit_rhs =
        solve::ComputeBlock::from_scalar_program_block(spanned_block(
            vec![derivative_placeholder_row(0), z_row],
            "settled_view.mo",
        ));
    super::super::tests::set_test_implicit_jvp(
        &mut model,
        vec![affine_seed_row(&[(0, 1.0)]), z_tangent],
        "settled_view_jvp.mo",
    );
    model.problem.initialization =
        solve::InitializationSolveSystem::construct(solve::InitializationSystemInput {
            residual: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                vec![shifted_variable_residual_row(1, 3.0)],
                "settled_view_initial.mo",
            )),
            row_roles: vec![solve::InitializationRowRole::Solved],
            projection_plan: solve::InitializationProjectionPlan {
                blocks: vec![solve::InitializationProjectionBlock {
                    rows: vec![0],
                    unknowns: vec![solve::scalar_slot_y(0)],
                    scales: vec![solve::InitializationUnknownScale::Solver],
                }],
                iterates_discretes: false,
            },
            ..Default::default()
        })
        .unwrap();
    model.artifacts.initialization.residual_jacobian_v =
        solve::ComputeBlock::from_scalar_program_block(spanned_block(
            vec![affine_seed_row(&[(1, 1.0)])],
            "settled_view_initial_jvp.mo",
        ))
        .into();
    crate::test_fixtures::derive_structural_artifacts(&mut model);
    model
}

#[test]
fn an_outer_step_inside_the_tolerance_band_moves_the_settled_algebraics() {
    let model = settled_read_model();
    let runtime = SolveRuntime::new_fixture(&model).unwrap();
    let tol = 1e-6;
    let projection = InitialProjectionModel {
        view: Default::default(),
        runtime: runtime.scalar_execution().unwrap(),
        tol,
        max_iters: 16,
        refreshes_algebraic_reads: true,
    };
    // `z = 2` is warm-started at its root for `x0`; the step moves `x` by a
    // hundredth of the band, so the warm start stays within tolerance.
    let x0 = 2.0 + 2.0_f64.sin() / 2.0;
    let step = tol / 100.0;
    let dz = step / (1.0 + 2.0_f64.cos() / 2.0);
    for rows in [None, Some([0_usize].as_slice())] {
        let residual = |x: f64| {
            let mut out = [f64::NAN];
            projection
                .eval_initial_residual(&[x, 2.0], &[], 0.0, rows, &mut out)
                .unwrap();
            out[0]
        };
        let (at, moved) = (residual(x0), residual(x0 + step));
        assert!((at + 1.0).abs() <= 1e-15, "rows {rows:?}: {at}");
        // One Newton correction from the warm start is exact to O(step^2).
        assert!(
            ((moved - at) - dz).abs() <= 1e-6 * dz,
            "rows {rows:?}: the residual moved by {:e}, not by dz = {dz:e}",
            moved - at
        );
    }
}

#[test]
fn residual_and_tangent_share_only_the_same_certified_view() {
    let model = settled_read_model();
    let runtime = SolveRuntime::new_fixture(&model).unwrap();
    let projection = InitialProjectionModel::new(
        runtime.scalar_execution().unwrap(),
        AlgebraicSettle {
            tol: 1e-7,
            max_iters: 16,
        },
    );
    let y = [2.0, 0.0];
    let selected = projection
        .runtime
        .settled_execution_blocks_read_by(&[0])
        .unwrap();
    assert_eq!(selected, [0]);
    let initial = projection
        .settled_initial_coordinates(&y, &[], 0.0, Some(selected))
        .unwrap();
    assert_ne!(initial.y[1], y[1]);
    let independent = projection
        .settled_initial_coordinates(&y, &[], 0.0, Some(Vec::new()))
        .unwrap();
    assert_eq!(independent.y, y);
    let tangent = projection
        .initial_tangent_point((&y, &[], 0.0), 2, Some(&[0]))
        .unwrap();
    assert!(Rc::ptr_eq(&initial, &tangent.coordinates));
    let moved = projection
        .initial_tangent_point((&[2.0, -0.0], &[], 0.0), 2, Some(&[0]))
        .unwrap();
    assert!(!Rc::ptr_eq(&initial, &moved.coordinates));
    assert!(Rc::ptr_eq(
        tangent.subset.as_ref().unwrap(),
        moved.subset.as_ref().unwrap()
    ));
}

#[test]
fn a_nonrepeatable_pass_reexecutes_even_with_the_same_projection_plan() {
    let model = settled_read_model();
    let mut runtime = SolveRuntime::new_fixture(&model).unwrap();
    match &mut runtime.execution {
        RuntimeExecutionInventory::Scalar(scalar) => scalar.initial_scales_repeatable = false,
        #[cfg(feature = "native-wasm")]
        RuntimeExecutionInventory::Native(_) => unreachable!("scalar fixture"),
    }
    let projection = InitialProjectionModel::new(
        runtime.scalar_execution().unwrap(),
        AlgebraicSettle {
            tol: 1e-7,
            max_iters: 16,
        },
    );
    let evaluate = || {
        projection
            .initial_tangent_point((&[2.0, 0.0], &[], 0.0), 2, Some(&[0]))
            .unwrap()
    };
    let first = evaluate();
    let second = evaluate();
    assert!(Rc::ptr_eq(
        first.subset.as_ref().unwrap(),
        second.subset.as_ref().unwrap()
    ));
    assert!(!Rc::ptr_eq(&first.coordinates, &second.coordinates));
}

#[test]
fn an_unsolved_trial_cannot_publish_or_reuse_the_previous_coordinates() {
    let model = settled_read_model();
    let runtime = SolveRuntime::new_fixture(&model).unwrap();
    let projection = InitialProjectionModel::new(
        runtime.scalar_execution().unwrap(),
        AlgebraicSettle {
            tol: 1e-7,
            max_iters: 16,
        },
    );
    let evaluate = |x| projection.initial_tangent_point((&[x, 0.0], &[], 0.0), 2, Some(&[0]));
    let previous = evaluate(2.0).unwrap();
    assert!(evaluate(f64::NAN).is_err());
    assert!(evaluate(f64::NAN).is_err());
    let fresh = evaluate(2.0).unwrap();
    assert!(!Rc::ptr_eq(&previous.coordinates, &fresh.coordinates));
    assert_eq!(previous.coordinates.y, fresh.coordinates.y);
}
