//! Render-time refusals of the state-manifold view.

use std::sync::{Arc, OnceLock};

use minijinja::Value;
use rumoca_ir_solve as solve;

use super::{KEYS, StateManifoldBlocks, program_reach};
use crate::codegen::solve_lazy::SolveRenderHandle;

const STATES: usize = 2;

#[test]
fn a_constraint_over_the_states_is_admitted() {
    let program = vec![
        solve::LinearOp::LoadY { dst: 0, index: 1 },
        solve::LinearOp::LoadSeed { dst: 1, index: 0 },
    ];
    assert_eq!(program_reach(&[program], STATES, STATES), None);
}

/// The linked kernel evaluates the retained rows on the state prefix, so a row
/// that reads an algebraic coordinate, or a direction seeded past the states,
/// has no linked meaning and refuses the view before any byte.
#[test]
fn a_constraint_past_the_states_is_refused() {
    let algebraic = vec![solve::LinearOp::LoadY {
        dst: 0,
        index: STATES,
    }];
    let range = vec![solve::LinearOp::TensorLoad {
        dst_start: 0,
        input: solve::TensorInputKind::Y,
        input_start: 1,
        count: 2,
        seed_start: None,
        lanes: 1,
    }];
    let seed = vec![solve::LinearOp::LoadSeed {
        dst: 0,
        index: STATES,
    }];
    for (program, reason) in [
        (algebraic, "reads an algebraic coordinate"),
        (range, "reads an algebraic coordinate range"),
        (seed, "seeds a coordinate outside the states"),
    ] {
        let refusal =
            program_reach(&[program], STATES, STATES).expect("a reach past the states is refused");
        assert!(refusal.contains(reason), "{refusal}");
    }
}

/// Without retained constraints the view still lists its keys, builds on its
/// first read and holds no block, so the kernel emits nothing.
#[test]
fn a_model_without_constraints_has_an_empty_view() {
    let blocks = StateManifoldBlocks {
        handle: SolveRenderHandle::standalone(
            Arc::new(solve::SolveProblem::default()),
            Arc::new(solve::SolveArtifacts::default()),
        ),
        value: OnceLock::new(),
    };
    assert!(format!("{blocks:?}").contains("ready: false"));
    let view = Value::from_object(blocks);
    let keys = view
        .try_iter()
        .expect("the view is a map")
        .map(|key| key.to_string())
        .collect::<Vec<_>>();
    assert_eq!(keys, KEYS);
    assert_eq!(view.get_attr("blocks").expect("blocks").len(), Some(0));
    assert!(view.get_attr("pool").expect("pool").is_undefined());
    assert!(format!("{view:?}").contains("blocks"));
}

/// The view scales each block state by its solver variable scale, which only
/// the retained model or its FMI component carries, so a standalone problem
/// with retained constraints refuses the view on its first read.
#[test]
fn a_standalone_problem_with_constraints_refuses_the_view() {
    let mut problem = solve::SolveProblem::default();
    problem.continuous.manifold_projection_plan = solve::AlgebraicProjectionPlan {
        blocks: (vec![solve::AlgebraicProjectionBlock {
            rows: vec![0],
            y_indices: vec![0],
            tearing: None,
            alternate_charts: Vec::new(),
        }])
        .into(),
    };
    let view = Value::from_object(StateManifoldBlocks {
        handle: SolveRenderHandle::standalone(
            Arc::new(problem),
            Arc::new(solve::SolveArtifacts::default()),
        ),
        value: OnceLock::new(),
    });
    let refusal = format!("{:?}", view.get_attr("blocks"));
    assert!(
        refusal.contains("unsupported-feature:manifold_projection")
            && refusal.contains("the solver variable scales need the retained model"),
        "{refusal}"
    );
}
