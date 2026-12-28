//! Dormand-Prince 5(4) behind the solver-neutral FMI ME plugin contract.
//!
//! This module owns only numerical-method state: the tableau, adaptive step
//! controller, and the most recently accepted continuous extension. FMI
//! lifecycle, event/root handling, output cadence, tracing, and component
//! policy remain in the common host.
//!
//! # References
//!
//! The stage tableau and the embedded fourth-order error estimate are the pair
//! of J. R. Dormand and P. J. Prince, "A family of embedded Runge-Kutta
//! formulae", Journal of Computational and Applied Mathematics 6(1):19-26,
//! 1980, doi:10.1016/0771-050X(80)90013-3. The step-size controller is the
//! standard elementary one: E. Hairer, S. P. Norsett and G. Wanner, "Solving
//! Ordinary Differential Equations I: Nonstiff Problems", 2nd rev. ed.,
//! Springer 1993, section II.4. The continuous extension lives in
//! [`crate::dense_output`] and carries its own citation.

mod automatic;
#[rustfmt::skip]
mod control;
mod numerical_observation;
#[rustfmt::skip]
mod switching;

pub use automatic::{ExplicitPhase, ExplicitSeed};

use rumoca_solver::fmi_me::numerical_observation::{AdapterWriter, SettingsStage};
use rumoca_solver::fmi_me::{
    MeAdvanceRequest, MeContinuousPoint, MeDerivativeHandle, MeIntegrationError,
    MeIntegratorBackend, MeNumericalFailure, MeNumericalSetup, MeStepCandidate, MeWorkCounts,
    accepted_interval_contains,
};

use crate::dense_output::Dopri5DenseOutput;

const METHOD: &str = "rk45";
const MIN_STEP: f64 = 1.0e-12;
/// How often one advance retakes a step a stage of which left the start's
/// root domains while its end did not; past it the step is accepted as before.
const MAX_DEPARTURE_RETAKES: u32 = 8;
const CONTINUOUS_EXTENSION_ORDER: u32 = 4;
/// Step factor after the component discarded a trial point.
const DISCARD_SHRINK: f64 = 0.25;

/// Build the RK45 numerical plugin accepted by the common FMI ME host.
///
/// The returned trait object exposes no RK-specific structure to the host.
#[must_use]
pub fn model_exchange_integrator(
    setup: MeNumericalSetup,
) -> Box<dyn MeIntegratorBackend + 'static> {
    model_exchange_integrator_with_observation(setup, None)
}

/// Construct the same method with passive, preallocated settings recording.
#[must_use]
pub fn model_exchange_integrator_with_observation(
    setup: MeNumericalSetup,
    observation: Option<AdapterWriter>,
) -> Box<dyn MeIntegratorBackend + 'static> {
    if let Some(writer) = &observation {
        numerical_observation::record_requested(writer, &setup);
    }
    let mut plugin = Rk45Integrator::new(&setup);
    plugin.observation = observation;
    plugin.record_settings(SettingsStage::Constructed);
    Box::new(Plugin {
        method: plugin,
        derivatives: None,
    })
}

struct Plugin {
    method: Rk45Integrator,
    derivatives: Option<MeDerivativeHandle>,
}

struct Rk45Integrator {
    observation: Option<AdapterWriter>,
    relative_tolerance: f64,
    state_absolute_tolerances: Vec<f64>,
    initial_step: f64,
    next_step: f64,
    accepted_interval: Option<Dopri5DenseOutput>,
    work: Rk45Work,
    fsal_time: Option<f64>,
}

struct Rk45Work {
    derivatives: [Vec<f64>; 7],
    states: [Vec<f64>; 7],
    departures: [Vec<usize>; 6],
}

impl Default for Rk45Work {
    fn default() -> Self {
        Self {
            derivatives: std::array::from_fn(|_| Vec::new()),
            states: std::array::from_fn(|_| Vec::new()),
            departures: std::array::from_fn(|_| Vec::new()),
        }
    }
}

impl Rk45Work {
    fn resize(&mut self, width: usize) -> Result<(), MeIntegrationError> {
        for derivative in &mut self.derivatives {
            resize_work(derivative, width, "RK45 derivative workspace")?;
        }
        for state in &mut self.states {
            resize_work(state, width, "RK45 state workspace")?;
        }
        Ok(())
    }
}

impl Rk45Integrator {
    fn new(setup: &MeNumericalSetup) -> Self {
        let state_absolute_tolerances = setup.scaled_absolute_tolerances().collect();
        let initial_step = setup.initial_step_hint().unwrap_or(1.0e-3);
        Self {
            observation: None,
            relative_tolerance: setup.relative_tolerance(),
            state_absolute_tolerances,
            initial_step,
            next_step: initial_step,
            accepted_interval: None,
            work: Rk45Work::default(),
            fsal_time: None,
        }
    }

    /// One trial step: its error estimates and the abscissa of the
    /// first stage that lay past a root surface where the step's end does not
    /// ([`MeDerivativeHandle::departed_start_domains`]).
    fn trial_step(
        &mut self,
        start: &MeContinuousPoint,
        step: f64,
        derivatives: &MeDerivativeHandle,
        counts: &mut MeWorkCounts,
    ) -> Result<(TrialError, Option<f64>), MeIntegrationError> {
        let time = start.time();
        let state = start.states();
        let mut evaluate = |time, state: &[f64], out: &mut Vec<f64>| {
            counts.rhs_evaluations += 1;
            evaluate_derivative(derivatives, time, state, out)
        };
        let Rk45Work {
            derivatives: k,
            states: y,
            departures,
        } = &mut self.work;

        if self
            .fsal_time
            .take()
            .is_some_and(|cached| cached.to_bits() == time.to_bits())
        {
            k.swap(0, 6);
        } else {
            evaluate(time, state, &mut k[0])?;
        }
        combine_stage_into(state, step, &[(&k[0], 1.0 / 5.0)], &mut y[0])?;
        evaluate(time + step * (1.0 / 5.0), &y[0], &mut k[1])?;
        derivatives.departed_start_domains(time + step * (1.0 / 5.0), &mut departures[0])?;

        combine_stage_into(
            state,
            step,
            &[(&k[0], 3.0 / 40.0), (&k[1], 9.0 / 40.0)],
            &mut y[1],
        )?;
        evaluate(time + step * (3.0 / 10.0), &y[1], &mut k[2])?;
        derivatives.departed_start_domains(time + step * (3.0 / 10.0), &mut departures[1])?;

        combine_stage_into(
            state,
            step,
            &[
                (&k[0], 44.0 / 45.0),
                (&k[1], -56.0 / 15.0),
                (&k[2], 32.0 / 9.0),
            ],
            &mut y[2],
        )?;
        evaluate(time + step * (4.0 / 5.0), &y[2], &mut k[3])?;
        derivatives.departed_start_domains(time + step * (4.0 / 5.0), &mut departures[2])?;

        combine_stage_into(
            state,
            step,
            &[
                (&k[0], 19372.0 / 6561.0),
                (&k[1], -25360.0 / 2187.0),
                (&k[2], 64448.0 / 6561.0),
                (&k[3], -212.0 / 729.0),
            ],
            &mut y[3],
        )?;
        evaluate(time + step * (8.0 / 9.0), &y[3], &mut k[4])?;
        derivatives.departed_start_domains(time + step * (8.0 / 9.0), &mut departures[3])?;

        combine_stage_into(
            state,
            step,
            &[
                (&k[0], 9017.0 / 3168.0),
                (&k[1], -355.0 / 33.0),
                (&k[2], 46732.0 / 5247.0),
                (&k[3], 49.0 / 176.0),
                (&k[4], -5103.0 / 18656.0),
            ],
            &mut y[4],
        )?;
        evaluate(time + step, &y[4], &mut k[5])?;
        derivatives.departed_start_domains(time + step, &mut departures[4])?;

        crate::dense_output::endpoint(state, step, k.each_ref().map(Vec::as_slice), &mut y[5]);
        evaluate(time + step, &y[5], &mut k[6])?;
        derivatives.departed_start_domains(time + step, &mut departures[5])?;
        let departure = hidden_departure(departures);
        let norm = embedded_error_norm(
            state,
            step,
            k,
            y,
            &self.state_absolute_tolerances,
            self.relative_tolerance,
            self.accepted_interval.is_none(),
        )?;
        Ok((norm, departure))
    }

    fn proposed_step(&self, request: &MeAdvanceRequest) -> Result<f64, MeIntegrationError> {
        let now = request.current().time();
        let latest = request.latest_accepted_time();
        let remaining = latest - now;
        let step = self.next_step.min(remaining);
        if !step.is_finite() || step <= 0.0 || now + step == now {
            return Err(MeIntegrationError::StepSizeUnderflow {
                method: METHOD,
                from_time: now,
                to_time: latest,
            });
        }
        if step < MIN_STEP && step < remaining {
            return Err(MeIntegrationError::StepSizeUnderflow {
                method: METHOD,
                from_time: now,
                to_time: latest,
            });
        }
        Ok(step)
    }

    /// The retry step after a discarded trial, or step-size underflow.
    fn shrink_after_discard(
        &self,
        request: &MeAdvanceRequest,
        step: f64,
    ) -> Result<f64, MeIntegrationError> {
        if step <= MIN_STEP {
            return Err(MeIntegrationError::StepSizeUnderflow {
                method: METHOD,
                from_time: request.current().time(),
                to_time: request.latest_accepted_time(),
            });
        }
        Ok((step * DISCARD_SHRINK).min(request.latest_accepted_time() - request.current().time()))
    }

    fn retain_interval(
        &mut self,
        start: &MeContinuousPoint,
        step: f64,
        error: TrialError,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let interval = Dopri5DenseOutput::new(
            start.time(),
            step,
            start.states(),
            self.work.derivatives.each_ref().map(Vec::as_slice),
            self.accepted_interval.as_ref(),
        )
        .map_err(|error| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Construction,
                error.to_string(),
            )
        })?;
        let accepted_time = interval.end_time();
        let endpoint = try_copied(&self.work.states[5], "RK45 accepted endpoint")?;
        self.next_step = error.next_step(step);
        self.fsal_time = Some(accepted_time);
        self.accepted_interval = Some(interval);
        Ok(MeStepCandidate::new(
            accepted_time,
            endpoint,
            CONTINUOUS_EXTENSION_ORDER,
        ))
    }
}

impl MeIntegratorBackend for Plugin {
    fn continuous_extension_order(&self) -> Option<u32> {
        Some(CONTINUOUS_EXTENSION_ORDER)
    }

    fn initialize(
        &mut self,
        point: &MeContinuousPoint,
        derivatives: MeDerivativeHandle,
    ) -> Result<(), MeIntegrationError> {
        self.method.initialize(point, &derivatives)?;
        self.derivatives = Some(derivatives);
        Ok(())
    }

    fn advance(
        &mut self,
        request: &MeAdvanceRequest,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let derivatives = self.derivatives.as_ref().ok_or_else(|| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Construction,
                "the host has not initialized the derivative capability",
            )
        })?;
        let (candidate, _) =
            self.method
                .advance(request, derivatives, &mut MeWorkCounts::default())?;
        Ok(candidate)
    }

    fn sample(&self, time: f64, states: &mut [f64]) -> Result<(), MeIntegrationError> {
        self.method.sample(time, states)
    }

    fn truncate_reset(&mut self, point: &MeContinuousPoint) -> Result<(), MeIntegrationError> {
        self.method.truncate_reset(point)
    }
}

impl Rk45Integrator {
    fn initialize(
        &mut self,
        point: &MeContinuousPoint,
        derivatives: &MeDerivativeHandle,
    ) -> Result<(), MeIntegrationError> {
        if derivatives.state_count() != point.width()
            || self.state_absolute_tolerances.len() != point.width()
        {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Construction,
                "numerical setup, derivative source, and component state widths differ",
            ));
        }
        self.work.resize(point.width())?;
        self.next_step = self.initial_step;
        self.accepted_interval = None;
        self.fsal_time = None;
        if let Some(writer) = &self.observation {
            writer.initialized();
        }
        Ok(())
    }

    fn advance(
        &mut self,
        request: &MeAdvanceRequest,
        derivatives: &MeDerivativeHandle,
        counts: &mut MeWorkCounts,
    ) -> Result<(MeStepCandidate, f64), MeIntegrationError> {
        let mut step = self.proposed_step(request)?;
        if self.accepted_interval.is_some() && !self.ends_at(request.current()) {
            self.accepted_interval = None;
            self.fsal_time = None;
        }
        let mut retakes = 0;
        loop {
            let (error, departure) =
                match self.trial_step(request.current(), step, derivatives, counts) {
                    // The component refused a trial point of this step: reject
                    // it and retry a smaller one, exactly as for a large error.
                    Err(MeIntegrationError::ComponentDiscard { .. }) => {
                        counts.rejected_steps += 1;
                        self.fsal_time = None;
                        step = self.shrink_after_discard(request, step)?;
                        continue;
                    }
                    outcome => outcome?,
                };
            // A stage past a root surface the step's end is not past: the
            // held relation's model there bent the step back, and neither
            // end shows the crossing. Retake it shorter, at most up to that
            // stage, until its end lies past the surface or no stage does.
            if error.acceptable()
                && retakes < MAX_DEPARTURE_RETAKES
                && let Some(abscissa) = departure
                && let Some(retry) =
                    bounded_departure_retake(request.current().time(), step, abscissa)
            {
                counts.rejected_steps += 1;
                retakes += 1;
                self.fsal_time = None;
                step = retry;
                continue;
            }
            if error.acceptable() {
                let candidate = self.retain_interval(request.current(), step, error)?;
                counts.steps += 1;
                counts.explicit_steps += 1;
                return Ok((candidate, step));
            }
            counts.rejected_steps += 1;
            self.fsal_time = None;
            if step <= MIN_STEP {
                return Err(MeIntegrationError::StepSizeUnderflow {
                    method: METHOD,
                    from_time: request.current().time(),
                    to_time: request.latest_accepted_time(),
                });
            }
            step = error
                .next_step(step)
                .min(request.latest_accepted_time() - request.current().time());
        }
    }

    fn ends_at(&self, point: &MeContinuousPoint) -> bool {
        self.fsal_time == Some(point.time())
            && self.work.states[5]
                .iter()
                .map(|x| x.to_bits())
                .eq(point.states().iter().map(|x| x.to_bits()))
    }

    fn sample(&self, time: f64, states: &mut [f64]) -> Result<(), MeIntegrationError> {
        let interval = self.accepted_interval.as_ref().ok_or_else(|| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                "no accepted interval is available",
            )
        })?;
        if states.len() != self.state_absolute_tolerances.len() {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                "the sampler output width differs from the initialized component width",
            ));
        }
        if !accepted_interval_contains(interval.start_time(), interval.end_time(), time) {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                format!(
                    "sample time {time} lies outside [{}, {}]",
                    interval.start_time(),
                    interval.end_time()
                ),
            ));
        }
        interval.evaluate_into(time, states).map_err(|error| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                error.to_string(),
            )
        })
    }

    fn truncate_reset(&mut self, point: &MeContinuousPoint) -> Result<(), MeIntegrationError> {
        if point.width() != self.state_absolute_tolerances.len() {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Reset,
                "the reset point width differs from the initialized component width",
            ));
        }
        self.accepted_interval = None;
        self.fsal_time = None;
        self.record_settings(SettingsStage::RetainedAfterReset);
        Ok(())
    }
}

#[cfg(test)]
fn combine_stage(
    state: &[f64],
    step: f64,
    stages: &[(&[f64], f64)],
) -> Result<Vec<f64>, MeIntegrationError> {
    let mut combined = Vec::new();
    combine_stage_into(state, step, stages, &mut combined)?;
    Ok(combined)
}

fn combine_stage_into(
    state: &[f64],
    step: f64,
    stages: &[(&[f64], f64)],
    combined: &mut Vec<f64>,
) -> Result<(), MeIntegrationError> {
    if stages.iter().any(|(stage, _)| stage.len() != state.len()) {
        return Err(MeIntegrationError::numerical(
            METHOD,
            MeNumericalFailure::Construction,
            "a Dormand-Prince stage width differs from the component width",
        ));
    }
    resize_work(combined, state.len(), "RK45 stage")?;
    for (index, value) in state.iter().copied().enumerate() {
        let delta = stages
            .iter()
            .map(|(stage, coefficient)| coefficient * stage[index])
            .sum::<f64>();
        combined[index] = value + step * delta;
    }
    Ok(())
}

/// The step's embedded fourth-order solution from its stages `k`, into `y[6]`,
/// and the error norm of the fifth-order one, `y[5]`, against it.
fn embedded_error_norm(
    state: &[f64],
    step: f64,
    k: &[Vec<f64>; 7],
    y: &mut [Vec<f64>; 7],
    absolute_tolerances: &[f64],
    relative_tolerance: f64,
    fresh: bool,
) -> Result<TrialError, MeIntegrationError> {
    combine_stage_into(
        state,
        step,
        &[
            (&k[0], 5179.0 / 57600.0),
            (&k[2], 7571.0 / 16695.0),
            (&k[3], 393.0 / 640.0),
            (&k[4], -92097.0 / 339200.0),
            (&k[5], 187.0 / 2100.0),
            (&k[6], 1.0 / 40.0),
        ],
        &mut y[6],
    )?;
    error_norm(
        state,
        &y[5],
        &y[6],
        absolute_tolerances,
        relative_tolerance,
        |i| {
            if fresh {
                control::start_defect([step, k[0][i], k[1][i], k[2][i], k[3][i], k[6][i]])[0]
            } else {
                0.0
            }
        },
    )
}

#[derive(Default)]
struct TrialError {
    embedded: f64,
    start: f64,
}

fn error_norm(
    state: &[f64],
    high: &[f64],
    low: &[f64],
    absolute_tolerances: &[f64],
    relative_tolerance: f64,
    start_defect: impl Fn(usize) -> f64,
) -> Result<TrialError, MeIntegrationError> {
    if high.len() != state.len()
        || low.len() != state.len()
        || absolute_tolerances.len() != state.len()
    {
        return Err(MeIntegrationError::numerical(
            METHOD,
            MeNumericalFailure::Construction,
            "the embedded estimates and tolerance vector have different widths",
        ));
    }
    let mut error = TrialError::default();
    for (i, value) in state.iter().enumerate() {
        let scale = (absolute_tolerances[i] + relative_tolerance * value.abs().max(high[i].abs()))
            .max(f64::MIN_POSITIVE);
        let embedded = (high[i] - low[i]).abs() / scale;
        let start = start_defect(i) / scale;
        if !embedded.is_finite() || !start.is_finite() {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::AdvanceExhausted,
                "the trial error estimate is not finite",
            ));
        }
        error.embedded = error.embedded.max(embedded);
        error.start = error.start.max(start);
    }
    Ok(error)
}

impl TrialError {
    fn acceptable(&self) -> bool {
        self.embedded <= 1.0 && self.start <= 1.0
    }

    fn next_step(&self, step: f64) -> f64 {
        let [mut factor] = control::embedded_factor([self.embedded]);
        // A jump at the left endpoint contributes linearly in h. Limit
        // retries only, since an accepted step leaves that endpoint.
        if self.start > 1.0 {
            factor = factor.min(control::start_factor([self.start])[0]);
        }
        (step * factor).max(MIN_STEP)
    }
}

fn try_vec<T>(capacity: usize, context: &'static str) -> Result<Vec<T>, MeIntegrationError> {
    let mut values = Vec::new();
    values
        .try_reserve_exact(capacity)
        .map_err(|_| MeIntegrationError::Allocation {
            context,
            entries: capacity,
        })?;
    Ok(values)
}

pub(crate) fn resize_work<T: Clone + Default>(
    values: &mut Vec<T>,
    len: usize,
    context: &'static str,
) -> Result<(), MeIntegrationError> {
    if len > values.capacity() {
        values.try_reserve_exact(len - values.len()).map_err(|_| {
            MeIntegrationError::Allocation {
                context,
                entries: len,
            }
        })?;
    }
    values.resize(len, T::default());
    Ok(())
}

pub(crate) fn try_copied<T: Copy>(
    values: &[T],
    context: &'static str,
) -> Result<Vec<T>, MeIntegrationError> {
    let mut copied = try_vec(values.len(), context)?;
    copied.extend_from_slice(values);
    Ok(copied)
}

fn bounded_departure_retake(time: f64, step: f64, abscissa: f64) -> Option<f64> {
    let retry = (step * abscissa.min(0.5)).max(MIN_STEP);
    (retry < step && time + retry > time).then_some(retry)
}

fn hidden_departure(departures: &[Vec<usize>; 6]) -> Option<f64> {
    let endpoint = &departures[5];
    departures[..5]
        .iter()
        .zip([1.0 / 5.0, 3.0 / 10.0, 4.0 / 5.0, 8.0 / 9.0, 1.0])
        .find_map(|(stage, abscissa)| {
            stage
                .iter()
                .any(|id| endpoint.binary_search(id).is_err())
                .then_some(abscissa)
        })
}

fn evaluate_derivative(
    derivatives: &MeDerivativeHandle,
    time: f64,
    states: &[f64],
    out: &mut Vec<f64>,
) -> Result<(), MeIntegrationError> {
    evaluate_derivative_in(derivatives, time, states, out, "RK45 derivative workspace")
}

/// One checked derivative evaluation through the retained handle, shared by
/// every explicit method of this crate: a refused trial point is the typed
/// discard, and a latched failure is the opaque refusal whose typed cause the
/// host substitutes. `context` names the caller's workspace in an allocation
/// failure.
pub(crate) fn evaluate_derivative_in(
    derivatives: &MeDerivativeHandle,
    time: f64,
    states: &[f64],
    out: &mut Vec<f64>,
    context: &'static str,
) -> Result<(), MeIntegrationError> {
    resize_work(out, derivatives.state_count(), context)?;
    derivatives.derivatives_into(time, states, out);
    if derivatives.take_discard() {
        return Err(MeIntegrationError::ComponentDiscard { time });
    }
    if derivatives.has_failed() {
        return Err(MeIntegrationError::DerivativeRefused);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_unrelated_endpoint_crossing_does_not_hide_a_stage_departure() {
        let mut departures = [vec![3], vec![], vec![], vec![], vec![], vec![8]];
        assert_eq!(hidden_departure(&departures), Some(0.2));
        departures[5].insert(0, 3);
        assert_eq!(hidden_departure(&departures), None);
    }

    #[test]
    fn a_departure_retake_respects_the_minimum_step() {
        assert_eq!(bounded_departure_retake(0.0, MIN_STEP, 0.2), None);
        assert_eq!(bounded_departure_retake(1.0e5, 2.0 * MIN_STEP, 0.2), None);
        assert_eq!(
            bounded_departure_retake(0.0, 2.0 * MIN_STEP, 0.2),
            Some(MIN_STEP)
        );
        assert_eq!(
            bounded_departure_retake(0.0, 20.0 * MIN_STEP, 0.8),
            Some(10.0 * MIN_STEP)
        );
    }

    fn setup() -> MeNumericalSetup {
        MeNumericalSetup::new(1.0e-6, 1.0e-9, vec![1.0], 1, Some(0.01))
            .expect("fixture setup is checked")
    }

    #[test]
    fn zero_embedded_error_grows_by_no_more_than_the_controller_cap() {
        assert_eq!(TrialError::default().next_step(0.01), 0.05);
    }

    #[test]
    fn rejected_step_strictly_shrinks() {
        let old = 0.01;
        let adapted = TrialError {
            embedded: 2.0,
            start: 0.0,
        }
        .next_step(old);
        assert!(adapted < old);
        assert!(adapted >= MIN_STEP);
    }

    #[test]
    fn constant_stages_preserve_the_expected_endpoint() {
        let state = [3.0];
        let derivative = [2.0];
        let combined = combine_stage(
            &state,
            0.5,
            &[(&derivative, 35.0 / 384.0), (&derivative, 349.0 / 384.0)],
        )
        .expect("matching stages");
        assert!((combined[0] - 4.0).abs() < 1.0e-14);
    }

    #[test]
    fn setup_derives_one_positive_absolute_tolerance_per_state() {
        let backend = Rk45Integrator::new(&setup());
        assert_eq!(backend.state_absolute_tolerances.len(), 1);
        assert!(backend.state_absolute_tolerances[0] > 0.0);
        assert_eq!(backend.initial_step.to_bits(), backend.next_step.to_bits());
    }
}
