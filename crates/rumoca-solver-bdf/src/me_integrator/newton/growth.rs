//! Detect an isolated expanding mode in the frozen state Jacobian.

use super::{History, SparseIterationLu, kernels};

#[derive(Clone, Copy)]
pub(super) struct ExpandingMode {
    coordinate: usize,
    step: f64,
}

impl ExpandingMode {
    /// The selected row and column split J into [d b; c D]. Accumulate
    /// the absolute row sum of b, the maximum absolute entry of c and
    /// the right edges of D's Gershgorin discs in the seed scratch.
    pub(super) fn detect(matrix: &SparseIterationLu, edges: &mut [f64]) -> Option<Self> {
        let (coordinate, _, diagonal) = matrix
            .jacobian_entries()
            .filter(|&(i, j, value)| i == j && value > 0.0)
            .max_by(|a, b| a.2.total_cmp(&b.2))?;
        edges.fill(0.0);
        let mut row_radius = 0.0;
        let mut column_radius = 0.0_f64;
        for (row, column, value) in matrix.jacobian_entries() {
            match (row == coordinate, column == coordinate) {
                (true, true) => {}
                (true, false) => row_radius += value.abs(),
                (false, true) => column_radius = column_radius.max(value.abs()),
                (false, false) if row == column => edges[row] += value,
                (false, false) => edges[row] += value.abs(),
            }
        }
        let other_edge = edges.iter().copied().fold(0.0, f64::max);
        let [step] = kernels::growth_limit([diagonal, row_radius, column_radius, other_edge]);
        (step > 0.0 && step.is_finite()).then_some(Self { coordinate, step })
    }

    /// An exact equilibrium does not need to resolve a latent mode.
    pub(super) fn active_limit(self, history: &History, trial: &[f64]) -> Option<f64> {
        (history.value(self.coordinate) != trial[self.coordinate]).then_some(self.step)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_positive_diagonal_alone_does_not_prove_growth() {
        // Both eigenvalues are -1. A diagonal-only bound would suppress
        // large stable steps for the positive first diagonal entry.
        let mut matrix = SparseIterationLu::new(2, &[vec![1, 0], vec![0, 1]]).unwrap();
        matrix.scatter_column(0, &[2.0, -3.0]);
        matrix.scatter_column(1, &[3.0, -4.0]);
        assert!(ExpandingMode::detect(&matrix, &mut [0.0; 2]).is_none());
    }

    #[test]
    fn a_coupled_expanding_mode_retires_with_its_jacobian() {
        let mut matrix =
            SparseIterationLu::new(3, &[vec![0, 1], vec![0, 1, 2], vec![0, 2]]).unwrap();
        matrix.scatter_column(0, &[-3.0, 2.0, 0.0]);
        matrix.scatter_column(1, &[0.1, 8.0, -0.1]);
        matrix.scatter_column(2, &[1.0, 0.0, -2.0]);
        let mut edges = [f64::NAN; 3];
        let mode = ExpandingMode::detect(&matrix, &mut edges).unwrap();
        assert_eq!(mode.coordinate, 1);
        assert_eq!(mode.step, 0.0625);
        matrix.scatter_column(1, &[0.1, -8.0, -0.1]);
        assert!(ExpandingMode::detect(&matrix, &mut edges).is_none());
    }
}
