//! A local exponential Euler starter for a rapidly decaying mode. A Jacobian
//! predicts a trial, never the model evaluations that check that trial.

#[rustfmt::skip]
mod kernels;

use rumoca_solver::sparse_lu::SparseIterationLu;

use super::{
    MeIntegrationError, Settings,
    equations::{Trial, finite},
    history::History,
};

// At the proposed radius of six the last term of exp(6) at degree
// 36 is below 3e-14. The actual tail is tested for each trial.
const DEGREE: usize = 36;
type Polynomial = [f64; DEGREE + 1];

#[derive(Default)]
pub(super) struct Series(Vec<Polynomial>);

pub(super) fn jacobian_norm(
    matrix: &SparseIterationLu,
    settings: &Settings,
    work: &mut [f64],
) -> Option<f64> {
    work.fill(0.0);
    for (i, j, a) in matrix.jacobian_entries() {
        work[i] = kernels::row_norm([work[i], a, settings.atol[j], settings.atol[i]])[0];
    }
    finite(work).ok()?;
    Some(work.iter().copied().fold(0.0, f64::max))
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
            self.0.resize(rate.len(), [0.0; DEGREE + 1]);
        }
        for (i, row) in self.0.iter_mut().enumerate() {
            row[0] = history.value(i);
            row[1] = kernels::coefficient([rate[i], h, 1.0])[0];
        }
        for degree in 2..=DEGREE {
            product.fill(0.0);
            for (i, j, a) in matrix.jacobian_entries() {
                product[i] = kernels::accumulate([product[i], a, self.0[j][degree - 1]])[0];
            }
            for (row, &value) in self.0.iter_mut().zip(product.iter()) {
                row[degree] = kernels::coefficient([value, h, degree as f64])[0];
            }
        }
        Ok(())
    }

    pub(super) fn tail_resolved(&self, settings: &Settings, h: f64, grid: Grid) -> bool {
        let [weight] = kernels::tail_weight([h, grid.norm, DEGREE as f64]);
        weight >= 0.0
            && self
                .0
                .iter()
                .zip(&settings.atol)
                .all(|(row, &atol)| kernels::tail_bound([row[DEGREE], atol, weight])[0] <= 1.0)
    }

    pub(super) fn sample(&self, theta: f64, state: &mut [f64]) {
        for (out, row) in state.iter_mut().zip(&self.0) {
            *out = row
                .iter()
                .rev()
                .fold(0.0, |sum, &term| kernels::accumulate([term, theta, sum])[0]);
        }
    }

    pub(super) fn evaluate(
        &self,
        theta: f64,
        state: &mut [f64],
        derivative: &mut [f64],
    ) -> Trial<()> {
        for (i, row) in self.0.iter().enumerate() {
            let mut pair = [0.0; 2];
            for degree in (1..=DEGREE).rev() {
                pair = kernels::horner([pair[0], pair[1], row[degree], theta, degree as f64]);
            }
            state[i] = kernels::accumulate([row[0], theta, pair[0]])[0];
            derivative[i] = pair[1];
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

/// Evidence available before the first BDF solve, including the actual
/// rate at the forward Euler prediction.
pub(super) struct Probe<'a> {
    pub(super) h: f64,
    pub(super) origin: &'a [f64],
    pub(super) initial_rate: &'a [f64],
    pub(super) state: &'a [f64],
    pub(super) rate: &'a [f64],
}

impl Probe<'_> {
    /// Use only the linearization already built at the origin. Project the
    /// rate change onto it when the quadratic displacement limits the grid.
    pub(super) fn limit_quadratic(
        &self,
        tangent: Linearization<'_>,
        change: f64,
        linear: f64,
        spacing: f64,
        settings: &Settings,
        work: &mut [f64],
    ) -> f64 {
        let [h] = super::kernels::curvature_grid([self.h, change, spacing, tangent.norm]);
        if h >= spacing {
            return spacing;
        }
        work.fill(0.0);
        for (i, j, a) in tangent.matrix.jacobian_entries() {
            work[i] = kernels::tangent([work[i], a, self.rate[j], self.initial_rate[j]])[0];
        }
        let estimates = work.iter().enumerate().map(|(i, &product)| {
            super::kernels::forecast_defect([
                h,
                self.h,
                product,
                self.origin[i],
                self.initial_rate[i],
                settings.atol[i],
                settings.rtol,
                settings.newton_tolerance,
            ])
        });
        let Some([state, excursion]) = settings.defect_norms(estimates) else {
            return 0.0;
        };
        super::kernels::forecast_grid([h, state, excursion, linear])[0]
    }

    /// Estimate the decay time before asking for a fresh Jacobian. This
    /// affects trial selection only. The model still checks every trial.
    pub(super) fn rapid_decay(&self, horizon: f64, settings: &Settings) -> bool {
        let margin: f64 = self
            .initial_rate
            .iter()
            .zip(self.rate)
            .zip(&settings.atol)
            .map(|((&initial, &rate), &atol)| {
                kernels::decay_margin([initial, rate, atol, self.h, horizon])[0]
            })
            .sum();
        margin.is_finite() && margin > 0.0
    }

    pub(super) fn grid(
        &self,
        tangent: Linearization<'_>,
        settings: &Settings,
        work: &mut [f64],
    ) -> Option<Grid> {
        work.copy_from_slice(self.initial_rate);
        for (i, j, a) in tangent.matrix.jacobian_entries() {
            work[i] = kernels::tangent([work[i], a, self.state[j], self.origin[j]])[0];
        }
        if !self.agrees(settings, work) {
            return None;
        }
        let norm = tangent.norm;
        let [spacing] = kernels::spacing([norm, settings.initial]);
        (spacing > 0.0).then_some(Grid { norm, spacing })
    }

    fn agrees(&self, settings: &Settings, work: &[f64]) -> bool {
        work.iter().enumerate().all(|(i, &estimate)| {
            kernels::probe_error([
                self.h,
                self.rate[i],
                estimate,
                self.state[i],
                settings.atol[i],
                settings.rtol,
            ])[0]
                <= settings.newton_tolerance
        })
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
    let mut before = 0.0_f64;
    let mut after = 0.0_f64;
    let mut movement = 0.0_f64;
    for (i, &rate) in rhs.iter().enumerate() {
        let [defect, initial, speed, increment] = kernels::endpoint([
            h,
            derivative[i],
            initial_rate[i],
            rate,
            state[i],
            settings.atol[i],
            settings.rtol,
        ]);
        finite(&[defect, initial, speed, increment])?;
        if defect > settings.newton_tolerance {
            return Ok(None);
        }
        before = before.max(initial);
        after = after.max(speed);
        movement = movement.max(increment);
    }
    let [next] = kernels::handoff([
        h,
        before,
        after,
        movement,
        settings.newton_tolerance,
        settings.initial,
    ]);
    Ok(if next > 0.0 {
        Some(Handoff::Bdf(next))
    } else if next == 0.0 {
        Some(Handoff::Continue)
    } else {
        None
    })
}
