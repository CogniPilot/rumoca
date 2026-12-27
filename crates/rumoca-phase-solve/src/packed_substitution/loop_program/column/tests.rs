// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::factor_and_solve;
use crate::packed_substitution::{Expressions, loop_program::evaluate};

#[test]
fn every_column_and_right_hand_side_pass_is_independent() {
    for n in [2, 6, 32, 35, 64] {
        let mut terms = Expressions::new(2_000_000);
        let inputs = [terms.real_inputs(0, n * n), terms.real_inputs(1, n)];
        let plan = factor_and_solve(n, n.min(32));
        let result = evaluate(&plan, &inputs, None, &mut terms).unwrap();
        assert!(result.guards.is_empty());
        assert_eq!(result.outputs.len(), 2);
        assert_eq!(result.outputs[0].len(), n);
        // No implicit mirroring of the upper triangle.
        for row in 0..n {
            assert_eq!(
                &result.outputs[1][row * n + row + 1..(row + 1) * n],
                &inputs[0][row * n + row + 1..(row + 1) * n]
            );
        }
    }
}

#[test]
fn changing_the_tail_order_changes_the_traced_solution_only() {
    let n = 35;
    let mut terms = Expressions::new(2_000_000);
    let inputs = [terms.real_inputs(0, n * n), terms.real_inputs(1, n)];
    let first = evaluate(&factor_and_solve(n, 32), &inputs, None, &mut terms).unwrap();
    let other = evaluate(&factor_and_solve(n, n), &inputs, None, &mut terms).unwrap();
    assert_ne!(first.outputs[0], other.outputs[0]);
    assert_eq!(first.outputs[1], other.outputs[1]);
}
