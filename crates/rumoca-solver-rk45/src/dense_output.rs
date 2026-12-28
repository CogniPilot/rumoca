//! Dormand-Prince dense output. A fresh segment uses the single-step
//! Shampine extension. Consecutive intervals can also use the preceding
//! endpoint pair without additional derivative requests.

#[rustfmt::skip]
mod kernels;
#[cfg(test)]
mod tests;

use rumoca_solver::fmi_me::{MeIntegrationError, MeNumericalFailure};

const METHOD: &str = "rk45";

/// Always provides at least the native fourth-order extension. The first
/// two coefficients retain the mean rate and initial rate offset for the
/// next interval. All polynomial arithmetic lives in the Modelica library.
pub(super) struct Dopri5DenseOutput {
    t_start: f64,
    step: f64,
    start_state: Vec<f64>,
    polynomial: Vec<[f64; 5]>,
}

impl Dopri5DenseOutput {
    pub(super) fn new(
        t_start: f64,
        step: f64,
        start_state: &[f64],
        stages: [&[f64]; 7],
        previous: Option<&Self>,
    ) -> Result<Self, MeIntegrationError> {
        if !t_start.is_finite() || !step.is_finite() || step <= 0.0 {
            return Err(contract_error(
                "DOPRI5 dense output requires finite time and a positive step",
            ));
        }
        for (index, stage) in stages.iter().enumerate() {
            if stage.len() != start_state.len() {
                return Err(contract_error(format!(
                    "DOPRI5 dense stage {index} length {} does not match state width {}",
                    stage.len(),
                    start_state.len()
                )));
            }
        }
        let mut polynomial =
            checked_vec_with_capacity(start_state.len(), "DOPRI5 dense coefficients")?;
        let history = previous
            .filter(|old| old.end_time().to_bits() == t_start.to_bits())
            .filter(|old| old.polynomial.len() == start_state.len())
            .map(|old| (old, kernels::history_ratio([old.step, step])[0]))
            .filter(|(_, ratio)| *ratio > 0.0);
        for i in 0..start_state.len() {
            let rates = rates_at(&stages, i);
            let [mean] = kernels::mean_rate(rates);
            let [k1, k3, k4, k5, k6] = rates;
            let [a, b, c, d] = kernels::shampine([mean, k1, k3, k4, k5, k6, stages[6][i]]);
            let [fourth, fifth] = history
                .map(|(old, ratio)| {
                    let [slope, offset, ..] = old.polynomial[i];
                    kernels::hermite_tail([ratio, slope, offset, a, b, c])
                })
                .filter(|pair| pair.iter().all(|v| v.is_finite()))
                .unwrap_or([d, 0.0]);
            polynomial.push([a, b, c, fourth, fifth]);
        }
        let mut start_state_copy =
            checked_vec_with_capacity(start_state.len(), "DOPRI5 dense start state")?;
        start_state_copy.extend_from_slice(start_state);
        Ok(Self {
            t_start,
            step,
            start_state: start_state_copy,
            polynomial,
        })
    }

    pub(super) fn start_time(&self) -> f64 {
        self.t_start
    }

    pub(super) fn end_time(&self) -> f64 {
        self.t_start + self.step
    }

    #[cfg(test)]
    pub(super) fn evaluate(&self, time: f64) -> Result<Vec<f64>, MeIntegrationError> {
        let mut state = checked_vec_with_capacity(self.start_state.len(), "DOPRI5 dense state")?;
        state.resize(self.start_state.len(), 0.0);
        self.evaluate_into(time, &mut state)?;
        Ok(state)
    }

    pub(super) fn evaluate_into(
        &self,
        time: f64,
        state: &mut [f64],
    ) -> Result<(), MeIntegrationError> {
        if !time.is_finite() {
            return Err(contract_error("DOPRI5 dense output time must be finite"));
        }
        if state.len() != self.start_state.len() {
            return Err(contract_error(format!(
                "DOPRI5 dense output buffer has {} states for width {}",
                state.len(),
                self.start_state.len()
            )));
        }
        let theta = ((time - self.t_start) / self.step).clamp(0.0, 1.0);
        for ((slot, start), coefficients) in state
            .iter_mut()
            .zip(&self.start_state)
            .zip(&self.polynomial)
        {
            let [a, b, c, d, e] = *coefficients;
            [*slot] = kernels::evaluate([*start, self.step, theta, a, b, c, d, e]);
        }
        Ok(())
    }
}

fn checked_vec_with_capacity<T>(
    capacity: usize,
    context: &'static str,
) -> Result<Vec<T>, MeIntegrationError> {
    let mut values = Vec::new();
    values
        .try_reserve_exact(capacity)
        .map_err(|_| MeIntegrationError::Allocation {
            context,
            entries: capacity,
        })?;
    Ok(values)
}

fn contract_error(reason: impl Into<String>) -> MeIntegrationError {
    MeIntegrationError::numerical(METHOD, MeNumericalFailure::Construction, reason)
}

fn rates_at(stages: &[&[f64]; 7], i: usize) -> [f64; 5] {
    [0, 2, 3, 4, 5].map(|k| stages[k][i])
}

pub(super) fn endpoint(state: &[f64], step: f64, stages: [&[f64]; 7], out: &mut [f64]) {
    for (i, (slot, &x)) in out.iter_mut().zip(state).enumerate() {
        let [slope] = kernels::mean_rate(rates_at(&stages, i));
        [*slot] = kernels::endpoint([x, step, slope]);
    }
}
