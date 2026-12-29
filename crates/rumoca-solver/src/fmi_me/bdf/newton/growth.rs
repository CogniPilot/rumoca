//! Detect an isolated expanding mode in the frozen state Jacobian.

use super::{History, SparseIterationLu};
use crate::numerics::bdf_startup;

#[derive(Clone, Copy)]
pub(super) struct ExpandingMode {
    coordinate: usize,
    step: f64,
}

impl ExpandingMode {
    pub(super) fn detect(
        matrix: &SparseIterationLu,
        state: &[f64],
        edges: &mut [f64],
    ) -> Option<Self> {
        let (rows, columns, entries) = matrix.modelica_entries()?;
        let (index, step) = bdf_startup::array_expansion(
            (state.len(), entries.len()),
            state,
            rows,
            columns,
            entries,
            edges,
        )?;
        let coordinate = usize::try_from(index).ok()?.checked_sub(1)?;
        Some(Self { coordinate, step })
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
        matrix.prepare_repeated_solve();
        assert!(ExpandingMode::detect(&matrix, &[0.; 2], &mut [0.0; 2]).is_none());
    }

    #[test]
    fn a_coupled_expanding_mode_retires_with_its_jacobian() {
        let mut matrix =
            SparseIterationLu::new(3, &[vec![0, 1], vec![0, 1, 2], vec![0, 2]]).unwrap();
        matrix.scatter_column(0, &[-3.0, 2.0, 0.0]);
        matrix.scatter_column(1, &[0.1, 8.0, -0.1]);
        matrix.scatter_column(2, &[1.0, 0.0, -2.0]);
        let mut edges = [f64::NAN; 3];
        matrix.prepare_repeated_solve();
        let mode = ExpandingMode::detect(&matrix, &[0.; 3], &mut edges).unwrap();
        assert_eq!(mode.coordinate, 1);
        assert_eq!(mode.step, 0.0625);
        matrix.scatter_column(1, &[0.1, -8.0, -0.1]);
        matrix.prepare_repeated_solve();
        assert!(ExpandingMode::detect(&matrix, &[0.; 3], &mut edges).is_none());
    }
}
