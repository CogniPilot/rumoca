use super::{Solution, solve};

#[test]
fn replay_preserves_the_same_bits_and_change_flag_as_restoring_a_fresh_solve() {
    let block = solve::AlgebraicProjectionBlock {
        y_indices: vec![3, 0, 4, 2],
        ..Default::default()
    };
    let solution = Solution {
        values: vec![-0.0, 1.0, 0.0, 0.0],
        free: vec![0, 2],
    };
    // A finite, nonzero free value survives. Otherwise the solution
    // supplies its exact zero sign, which alone does not signal a change.
    for (free, retained, changed) in [
        (2.0, 2.0, false),
        (-3.0, -3.0, false),
        (-0.0, -0.0, false),
        (0.0, -0.0, false),
        (f64::INFINITY, -0.0, true),
        (f64::NAN, -0.0, true),
    ] {
        for fixed in [1.0, -1.0] {
            let mut candidate = [fixed, 10.0, -0.0, free, -7.0];
            let expected = [1.0, 10.0, 0.0, retained, -7.0];
            assert_eq!(
                solution.restore(&mut candidate, &block),
                changed || fixed != 1.0
            );
            assert_eq!(candidate.map(f64::to_bits), expected.map(f64::to_bits));
        }
    }
}
