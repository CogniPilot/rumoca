//! A batch of directions shares the zero direction of its own point, over the
//! read lists of the issued block programs.

use super::settled_view_tests::settled_read_model;
use super::*;

#[test]
fn a_batch_that_shares_the_zero_direction_gives_each_single_directions_bits() {
    let model = settled_read_model();
    let runtime = SolveRuntime::new_fixture(&model).unwrap();
    let projection = InitialProjectionModel::new(
        runtime.scalar_execution().unwrap(),
        AlgebraicSettle {
            tol: 1e-7,
            max_iters: 16,
        },
    );
    let products = |indices: &[usize]| {
        let mut products = Vec::new();
        projection
            .eval_initial_products(
                (&[2.0, 0.0], &[], 0.0),
                2,
                InitialDirections::units(indices),
                &mut |_, product| {
                    products.push(product.iter().map(|v| v.to_bits()).collect::<Vec<_>>());
                    Ok(())
                },
            )
            .unwrap();
        products
    };
    // The algebraic's block reads the direction of the state, not the one of
    // the algebraic itself, which it solves for.
    let single = [products(&[0]), products(&[1])].concat();
    assert_eq!(single.len(), 2);
    assert_ne!(single[0], [0], "the row reads the algebraic");
    let indices = [0, 1].repeat(MIN_SHARING_DIRECTIONS / 2);
    assert_eq!(
        products(&indices),
        vec![single; MIN_SHARING_DIRECTIONS / 2].concat()
    );
    let point = projection
        .initial_tangent_point((&[2.0, 0.0], &[], 0.0), 2, None)
        .unwrap();
    let recorded = projection
        .runtime
        .untouched_initial_blocks(&point, projection.settle())
        .unwrap();
    assert!(recorded.solved(0, &[0.0, 0.0]).is_some());
    assert!(recorded.solved(0, &[1.0, 0.0]).is_none());
}

#[test]
fn a_block_shares_only_over_the_complete_directional_programs() {
    let model = settled_read_model();
    let runtime = SolveRuntime::new_fixture(&model).unwrap();
    let view = runtime.scalar_execution().unwrap();
    let refresh = &view.scalar.algebraic_refresh;
    let inputs = |jacobian_v| {
        let model = RefreshProjectionModel {
            runtime: view,
            seed_linearizations: None,
            plan: &refresh.simultaneous_plan,
            block_indices: &refresh.simultaneous_block_indices,
            plan_validated: false,
            jacobian_v,
        };
        model.algebraic_seed_inputs(0).map(<[usize]>::to_vec)
    };
    let complete = ProjectionJacobian::SolverYAndParameters(&view.scalar.implicit_jacobian_v);
    assert_eq!(inputs(complete), Some(vec![0, 1]));
    let solver_y_only =
        ProjectionJacobian::SolverY(&view.scalar.implicit_projection_scalar_jacobian_v);
    assert_eq!(inputs(solver_y_only), None);
}
