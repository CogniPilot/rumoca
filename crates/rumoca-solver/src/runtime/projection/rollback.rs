//! Atomic updates of primal and directional projection unknowns.

use std::cell::RefCell;

use super::{RuntimeSolveError, solve};

/// The snapshot belongs to this invocation. A nested projection takes
/// its own buffer, so no mutable borrow spans an evaluator call.
pub(super) fn project(
    storage: Option<&RefCell<Vec<f64>>>,
    plan: &solve::AlgebraicProjectionPlan,
    values: &mut [f64],
    run: impl FnOnce(&mut [f64]) -> Result<(), RuntimeSolveError>,
) -> Result<(), RuntimeSolveError> {
    let blocks = plan.blocks.scalar_blocks();
    let mut saved = storage.map(RefCell::take).unwrap_or_default();
    saved.clear();
    if saved.capacity() == 0 {
        saved.reserve(blocks.iter().map(|block| block.y_indices.len()).sum());
    }
    for block in blocks {
        saved.extend(block.y_indices.iter().map(|&index| values[index]));
    }
    let result = run(values);
    if result.is_err() {
        let indices = blocks.iter().flat_map(|block| &block.y_indices);
        for (&index, &value) in indices.zip(&saved) {
            values[index] = value;
        }
    }
    if let Some(storage) = storage {
        saved.clear();
        storage.replace(saved);
    }
    result
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn nested_failures_restore_their_own_selected_bits() {
        let storage = RefCell::new(vec![1.0]);
        let plan = solve::AlgebraicProjectionPlan {
            blocks: vec![solve::AlgebraicProjectionBlock {
                rows: vec![0, 1],
                y_indices: vec![2, 0],
                ..Default::default()
            }]
            .into(),
        };
        let mut y = [-0.0, 4.0, f64::from_bits(0x7ff8_0000_0000_0023)];
        let original = y.map(f64::to_bits);
        let result = project(Some(&storage), &plan, &mut y, |outer| {
            outer[0] = 5.0;
            outer[2] = 6.0;
            let inner = project(Some(&storage), &plan, outer, |inner| {
                inner[0] = 7.0;
                inner[2] = 8.0;
                Err(RuntimeSolveError::solve_ir("inner failure"))
            });
            assert!(inner.is_err());
            assert_eq!(outer, &[5.0, 4.0, 6.0]);
            Err(RuntimeSolveError::solve_ir("outer failure"))
        });
        assert!(result.is_err());
        assert_eq!(y.map(f64::to_bits), original);
        assert!(storage.borrow().is_empty());
    }
}
