//! Dependence of a state derivative on a coefficient supplied through Y.

use super::*;
use solve::BinaryOp::{Mul, Sub};
use solve::LinearOp::{Binary, LoadTime, LoadY, StoreOutput, TensorLoad};
use solve::TensorInputKind;

fn product_row(mut inputs: Vec<solve::LinearOp>) -> Vec<solve::LinearOp> {
    inputs.extend([
        Binary {
            dst: 4,
            op: Mul,
            lhs: 2,
            rhs: 0,
        },
        Binary {
            dst: 5,
            op: Sub,
            lhs: 3,
            rhs: 4,
        },
        StoreOutput { src: 5 },
    ]);
    inputs
}

fn input_variants() -> [Vec<solve::LinearOp>; 2] {
    [
        vec![
            LoadY { dst: 0, index: 0 },
            LoadY { dst: 2, index: 2 },
            LoadY { dst: 3, index: 3 },
        ],
        vec![TensorLoad {
            dst_start: 0,
            input: TensorInputKind::Y,
            input_start: 0,
            count: 4,
            lanes: 1,
            seed_start: None,
        }],
    ]
}

/// `a = source`, `b = a + 1`, `z = b*x`, `der(x) = z`.
fn coefficient_model(
    source: Vec<solve::LinearOp>,
    inputs: Vec<solve::LinearOp>,
) -> solve::SolveModel {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                solve::VarLayout::from_parts(Default::default(), 0, 1),
                ["x", "a", "b", "z"].map(str::to_owned).to_vec(),
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 3,
                parameter_count: 1,
                compiled_parameter_len: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(0),
                        source,
                        add_assignment_residual_row(2, 1, 1.0),
                        product_row(inputs),
                    ],
                    "coefficient.mo",
                )),
                implicit_row_targets: (0..4)
                    .map(|i| (i > 0).then(|| solve::scalar_slot_y(i)))
                    .collect::<Vec<_>>()
                    .into(),
                derivative_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![direct_y_visible_value_row(3)],
                    "coefficient.mo",
                )),
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![0.0; 4].into(),
        parameters: vec![2.0].into(),
        ..Default::default()
    };
    set_causal_test_projection_plan(&mut model);
    model
}

#[test]
fn a_parameter_only_coefficient_carries_its_snapshot_through_the_chain() {
    for inputs in input_variants() {
        let model = coefficient_model(parameter_assignment_residual_row(1, 0), inputs);
        let runtime = SolveRuntime::new_fixture(&model).unwrap();
        let memo = runtime
            .state_jacobian_memo()
            .expect("a and b are fixed by p");
        let mut result = [0.0];
        memo.put(&[2.0], &[1.0], &[3.0]);
        assert!(!memo.get(&[3.0], &[1.0], &mut result));
        assert!(!memo.get(&[2.0], &[2.0], &mut result));
        assert!(memo.get(&[2.0], &[1.0], &mut result));
        assert_eq!(result, [3.0]);
    }
}

#[test]
fn a_seed_in_a_simultaneous_block_does_not_fix_a_coefficient() {
    for inputs in input_variants() {
        let mut model = coefficient_model(parameter_assignment_residual_row(1, 0), inputs);
        set_complete_test_projection_plan(&mut model);
        let implicit =
            PreparedScalarProgramBlock::from_compute_block(&model.problem.continuous.implicit_rhs)
                .unwrap();
        let plan = valid_algebraic_refresh_plan(&model, &implicit);
        assert_eq!(
            plan.simultaneous_plan.blocks.scalar_blocks()[0].rows.len(),
            3
        );
        assert!(implicit.projected_gradient_parameters(&plan).is_none());
    }
}

#[test]
fn a_time_or_state_dependent_coefficient_never_issues_a_memo() {
    let time = vec![
        LoadY { dst: 0, index: 1 },
        LoadTime { dst: 1 },
        Binary {
            dst: 2,
            op: Sub,
            lhs: 0,
            rhs: 1,
        },
        StoreOutput { src: 2 },
    ];
    for source in [time, add_assignment_residual_row(1, 0, 0.0)] {
        for inputs in input_variants() {
            let model = coefficient_model(source.clone(), inputs);
            let runtime = SolveRuntime::new_fixture(&model).unwrap();
            assert!(runtime.state_jacobian_memo().is_none());
        }
    }
}
