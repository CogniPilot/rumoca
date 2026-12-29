//! A local exponential Euler starter for a rapidly decaying mode. A Jacobian
//! predicts a trial, never the model evaluations that check that trial.

use crate::numerics::bdf_startup;

use crate::sparse_lu::SparseIterationLu;

use super::{
    MeIntegrationError, Settings,
    equations::{Failure, Trial, finite},
    history::History,
};

// One column of the Modelica series output.
type Polynomial = [f64; 37];

#[derive(Default)]
pub(super) struct Series(Vec<Polynomial>);

pub(super) fn jacobian_norm(
    matrix: &SparseIterationLu,
    settings: &Settings,
    work: &mut [f64],
) -> Option<f64> {
    let (rows, columns, entries) = matrix.modelica_entries()?;
    let (norm, valid) = bdf_startup::array_jacobian_norm(
        (settings.atol.len(), entries.len()),
        &settings.atol,
        rows,
        columns,
        entries,
        work,
    )?;
    valid.then_some(norm)
}

impl Series {
    pub(super) fn form(
        &mut self,
        matrix: &SparseIterationLu,
        h: f64,
        history: &History,
        rate: &[f64],
        product: &mut [f64],
    ) -> Result<(), MeIntegrationError> {
        if self.0.is_empty() {
            self.0
                .try_reserve_exact(rate.len())
                .map_err(|_| MeIntegrationError::Allocation {
                    context: "exponential startup coefficients",
                    entries: rate.len(),
                })?;
            self.0.resize(rate.len(), [0.0; 37]);
        }
        let (rows, columns, entries) = matrix.modelica_entries().ok_or_else(invalid_startup)?;
        super::controller::array_series(
            (rate.len(), entries.len()),
            history.columns(),
            rate,
            h,
            rows,
            columns,
            entries,
            self.0.as_flattened_mut(),
            product,
        )
        .ok_or_else(invalid_startup)
    }

    pub(super) fn tail_resolved(&self, settings: &Settings, h: f64, grid: Grid) -> bool {
        super::controller::array_tail_resolved(
            self.0.len(),
            self.0.as_flattened(),
            &settings.atol,
            h,
            grid.norm,
        ) == Some(true)
    }

    pub(super) fn sample(&self, theta: f64, state: &mut [f64]) {
        for (out, row) in state.iter_mut().zip(&self.0) {
            *out = super::controller::array_series_value(row.len(), row, theta)
                .expect("nonempty exponential series")
                .0;
        }
    }

    pub(super) fn evaluate(
        &self,
        theta: f64,
        state: &mut [f64],
        derivative: &mut [f64],
    ) -> Trial<()> {
        for (i, row) in self.0.iter().enumerate() {
            (state[i], derivative[i]) =
                super::controller::array_series_value(row.len(), row, theta)
                    .ok_or(Failure::NonFinite)?;
        }
        finite(state)?;
        finite(derivative)
    }
}

#[derive(Clone, Copy)]
pub(super) struct Grid {
    norm: f64,
    pub(super) spacing: f64,
}

/// The same origin Jacobian and its scaled row-sum norm serve both starters.
#[derive(Clone, Copy)]
pub(super) struct Linearization<'a> {
    pub(super) matrix: &'a SparseIterationLu,
    pub(super) norm: f64,
}

fn invalid_startup() -> MeIntegrationError {
    super::numerical(
        super::MeNumericalFailure::Construction,
        "invalid startup arrays",
    )
}

/// Evidence available before the first BDF solve, including the actual
/// rate at the forward Euler prediction.
pub(super) struct Probe<'a> {
    pub(super) h: f64,
    pub(super) change: f64,
    pub(super) suggested: f64,
    pub(super) settings: &'a Settings,
    pub(super) origin: &'a [f64],
    pub(super) initial_rate: &'a [f64],
    pub(super) state: &'a [f64],
    pub(super) rate: &'a [f64],
}

impl Probe<'_> {
    pub(super) fn quadratic_grid(
        &self,
        tangent: Linearization<'_>,
        spacing: f64,
        work: &mut [f64],
    ) -> Result<(f64, bool), MeIntegrationError> {
        let (rows, columns, entries) = tangent
            .matrix
            .modelica_entries()
            .ok_or_else(invalid_startup)?;
        bdf_startup::array_quadratic_grid(
            (self.origin.len(), entries.len()),
            self.origin,
            self.initial_rate,
            self.rate,
            &self.settings.atol,
            self.settings.rtol,
            self.settings.newton_tolerance,
            self.h,
            self.change,
            tangent.norm,
            self.suggested,
            spacing,
            rows,
            columns,
            entries,
            work,
        )
        .ok_or_else(invalid_startup)
    }

    pub(super) fn decay_grid(
        &self,
        tangent: Linearization<'_>,
        floor: f64,
        work: &mut [f64],
    ) -> Result<(Option<Grid>, f64), MeIntegrationError> {
        let (rows, columns, entries) = tangent
            .matrix
            .modelica_entries()
            .ok_or_else(invalid_startup)?;
        work.copy_from_slice(self.initial_rate);
        let (spacing, shorter) = bdf_startup::array_decay_grid(
            (self.origin.len(), entries.len()),
            self.origin,
            self.state,
            work,
            self.rate,
            &self.settings.atol,
            self.settings.rtol,
            self.settings.newton_tolerance,
            self.h,
            self.change,
            tangent.norm,
            self.settings.initial,
            self.suggested,
            floor,
            rows,
            columns,
            entries,
        )
        .ok_or_else(invalid_startup)?;
        Ok((
            (spacing > 0.0).then_some(Grid {
                norm: tangent.norm,
                spacing,
            }),
            shorter,
        ))
    }
}

pub(super) enum Handoff {
    Continue,
    Bdf(f64),
}

/// Check the derivative of the series against a fresh model evaluation at
/// its right endpoint. Scale both speeds in the same nominal coordinates.
pub(super) fn handoff(
    settings: &Settings,
    h: f64,
    derivative: &[f64],
    initial_rate: &[f64],
    state: &[f64],
    rhs: &[f64],
) -> Trial<Option<Handoff>> {
    let (next, valid) = super::controller::array_handoff(
        rhs.len(),
        h,
        derivative,
        initial_rate,
        state,
        rhs,
        &settings.atol,
        settings.rtol,
        settings.newton_tolerance,
        settings.initial,
    )
    .ok_or(Failure::NonFinite)?;
    if !valid {
        return Err(Failure::NonFinite);
    }
    Ok(if next > 0.0 {
        Some(Handoff::Bdf(next))
    } else if next == 0.0 {
        Some(Handoff::Continue)
    } else {
        None
    })
}
