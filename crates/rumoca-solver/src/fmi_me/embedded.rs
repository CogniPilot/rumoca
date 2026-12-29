//! FMI Model Exchange driver for the Modelica embedded step.
//!
//! The library supplies stage points, error decisions and retry intervals.
//! The driver retains derivative buffers, delivers callbacks in order and
//! reports domain departures and typed failures to the common host.

mod automatic;
// SPEC_0021: Exception - generated code retains the Modelica argument list, grouping and assignment order.
#[allow(clippy::double_parens, clippy::too_many_arguments, clippy::assign_op_pattern)]
#[rustfmt::skip]
mod control;
mod dense_output;
mod numerical_observation;
#[rustfmt::skip]
mod switching;

pub use automatic::{ExplicitPhase, ExplicitSeed};

use crate::fmi_me::numerical_observation::{AdapterWriter, SettingsStage};
use crate::fmi_me::{
    MeAdvanceRequest, MeContinuousPoint, MeDerivativeHandle, MeIntegrationError,
    MeIntegratorBackend, MeNumericalFailure, MeNumericalSetup, MeStepCandidate, MeWorkCounts,
    accepted_interval_contains,
};

use dense_output::Dopri5DenseOutput;

/// Session option identity for the embedded method with default settings.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct Rk45Options;

const METHOD: &str = "rk45";
struct Limits {
    minimum: f64,
    retakes: i64,
    dense_order: u32,
}

fn limits() -> Limits {
    let (minimum, retakes, order) = control::array_limits().expect("Dormand-Prince limits");
    Limits {
        minimum,
        retakes,
        dense_order: u32::try_from(order).expect("valid dense order"),
    }
}

/// Run the embedded Modelica step through the host derivative callback.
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
    let mut plugin = EmbeddedStep::new(&setup);
    plugin.observation = observation;
    plugin.record_settings(SettingsStage::Constructed);
    Box::new(CallbackDriver {
        method: plugin,
        derivatives: None,
    })
}

struct CallbackDriver {
    method: EmbeddedStep,
    derivatives: Option<MeDerivativeHandle>,
}

struct EmbeddedStep {
    observation: Option<AdapterWriter>,
    relative_tolerance: f64,
    state_absolute_tolerances: Vec<f64>,
    initial_step: f64,
    next_step: f64,
    accepted_interval: Option<Dopri5DenseOutput>,
    work: StageStorage,
    fsal_time: Option<f64>,
}

#[derive(Default)]
struct StageStorage {
    rates: Vec<f64>,
    stage: Vec<f64>,
    endpoint: Vec<f64>,
    departures: [Vec<usize>; 6],
}

impl StageStorage {
    fn resize(&mut self, width: usize) -> Result<(), MeIntegrationError> {
        let entries =
            width
                .checked_mul(self.departures.len() + 1)
                .ok_or(MeIntegrationError::Allocation {
                    context: "RK45 stage storage",
                    entries: width,
                })?;
        resize_work(&mut self.rates, entries, "RK45 derivative workspace")?;
        resize_work(&mut self.stage, width, "RK45 stage")?;
        resize_work(&mut self.endpoint, width, "RK45 accepted state")
    }

    fn rates(&self) -> [&[f64]; 7] {
        let width = self.endpoint.len();
        std::array::from_fn(|i| &self.rates[i * width..][..width])
    }

    fn endpoint_rate_mut(&mut self) -> &mut [f64] {
        let start = self.rates.len() - self.endpoint.len();
        &mut self.rates[start..]
    }
}

fn invalid_stage() -> MeIntegrationError {
    MeIntegrationError::numerical(
        METHOD,
        MeNumericalFailure::Construction,
        "the Modelica trial does not match the derivative or state workspace",
    )
}

impl EmbeddedStep {
    fn new(setup: &MeNumericalSetup) -> Self {
        let state_absolute_tolerances = setup.scaled_absolute_tolerances().collect();
        let initial_step = setup
            .initial_step_hint()
            .unwrap_or_else(crate::fixed_step::initial_step);
        Self {
            observation: None,
            relative_tolerance: setup.relative_tolerance(),
            state_absolute_tolerances,
            initial_step,
            next_step: initial_step,
            accepted_interval: None,
            work: StageStorage::default(),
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
        let width = state.len();
        let times = control::array_stage_times(time, step).ok_or_else(invalid_stage)?;
        let StageStorage {
            rates,
            stage,
            endpoint,
            departures,
        } = &mut self.work;
        if self
            .fsal_time
            .take()
            .is_some_and(|cached| cached.to_bits() == time.to_bits())
        {
            let last = rates.len() - width;
            rates.copy_within(last.., 0);
        } else {
            counts.rhs_evaluations += 1;
            evaluate_derivative(derivatives, time, state, &mut rates[..width])?;
        }
        for (i, (at, changed)) in times.into_iter().zip(departures.iter_mut()).enumerate() {
            let point = if i + 1 == times.len() {
                &mut *endpoint
            } else {
                &mut *stage
            };
            let number = i64::try_from(i + 2).map_err(|_| invalid_stage())?;
            control::array_stage_point(width, state, step, rates, number, point)
                .ok_or_else(invalid_stage)?;
            let out = &mut rates[(i + 1) * width..][..width];
            counts.rhs_evaluations += 1;
            evaluate_derivative(derivatives, at, point, out)?;
            derivatives.departed_start_domains(at, changed)?;
        }
        let (embedded, jump, finite) = control::array_estimate(
            width,
            state,
            endpoint,
            step,
            rates,
            &self.state_absolute_tolerances,
            self.relative_tolerance,
            self.accepted_interval.is_none(),
        )
        .ok_or_else(invalid_stage)?;
        if !finite {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::AdvanceExhausted,
                "the trial error estimate is not finite",
            ));
        }
        Ok((
            TrialError::adapt(step, embedded, jump)?,
            hidden_departure(departures),
        ))
    }

    fn proposed_step(
        request: &MeAdvanceRequest,
        suggestion: f64,
    ) -> Result<f64, MeIntegrationError> {
        let now = request.current().time();
        let latest = request.latest_accepted_time();
        let (step, advances) = control::array_propose(now, latest, suggestion, limits().minimum)
            .ok_or_else(invalid_stage)?;
        if !step.is_finite() || !advances {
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
        if step <= limits().minimum {
            return Err(MeIntegrationError::StepSizeUnderflow {
                method: METHOD,
                from_time: request.current().time(),
                to_time: request.latest_accepted_time(),
            });
        }
        control::array_discard(
            request.current().time(),
            request.latest_accepted_time(),
            step,
        )
        .ok_or_else(invalid_stage)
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
            self.work.rates(),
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
        let endpoint = try_copied(&self.work.endpoint, "RK45 accepted endpoint")?;
        self.next_step = error.suggestion;
        self.fsal_time = Some(accepted_time);
        self.accepted_interval = Some(interval);
        Ok(MeStepCandidate::new(
            accepted_time,
            endpoint,
            limits().dense_order,
        ))
    }
}

impl MeIntegratorBackend for CallbackDriver {
    fn continuous_extension_order(&self) -> Option<u32> {
        Some(limits().dense_order)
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

impl EmbeddedStep {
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
        let mut step = Self::proposed_step(request, self.next_step)?;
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
            if error.accepted
                && retakes < limits().retakes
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
            if error.accepted {
                let candidate = self.retain_interval(request.current(), step, error)?;
                counts.steps += 1;
                counts.explicit_steps += 1;
                return Ok((candidate, step));
            }
            counts.rejected_steps += 1;
            self.fsal_time = None;
            if step <= limits().minimum {
                return Err(MeIntegrationError::StepSizeUnderflow {
                    method: METHOD,
                    from_time: request.current().time(),
                    to_time: request.latest_accepted_time(),
                });
            }
            step = Self::proposed_step(request, error.suggestion)?;
        }
    }

    fn ends_at(&self, point: &MeContinuousPoint) -> bool {
        self.fsal_time == Some(point.time())
            && self
                .work
                .endpoint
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

struct TrialError {
    suggestion: f64,
    accepted: bool,
}

impl TrialError {
    fn adapt(step: f64, embedded: f64, jump: f64) -> Result<Self, MeIntegrationError> {
        let (suggestion, accepted) = control::array_adapt(step, embedded, jump, limits().minimum)
            .ok_or_else(invalid_stage)?;
        Ok(Self {
            suggestion,
            accepted,
        })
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
    let (retry, advances) = control::array_retake(time, step, abscissa, limits().minimum)?;
    advances.then_some(retry)
}

fn hidden_departure(departures: &[Vec<usize>; 6]) -> Option<f64> {
    let endpoint = &departures[5];
    departures[..5]
        .iter()
        .zip(control::array_stage_times(0., 1.)?)
        .find_map(|(stage, abscissa)| {
            stage
                .iter()
                .any(|id| endpoint.binary_search(id).is_err())
                .then_some(abscissa)
        })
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
    evaluate_derivative(derivatives, time, states, out)
}

fn evaluate_derivative(
    derivatives: &MeDerivativeHandle,
    time: f64,
    states: &[f64],
    out: &mut [f64],
) -> Result<(), MeIntegrationError> {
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
        assert_eq!(bounded_departure_retake(0.0, limits().minimum, 0.2), None);
        assert_eq!(
            bounded_departure_retake(1.0e5, 2.0 * limits().minimum, 0.2),
            None
        );
        assert_eq!(
            bounded_departure_retake(0.0, 2.0 * limits().minimum, 0.2),
            Some(limits().minimum)
        );
        assert_eq!(
            bounded_departure_retake(0.0, 20.0 * limits().minimum, 0.8),
            Some(10.0 * limits().minimum)
        );
    }

    fn setup() -> MeNumericalSetup {
        MeNumericalSetup::new(1.0e-6, 1.0e-9, vec![1.0], 1, Some(0.01))
            .expect("fixture setup is checked")
    }

    #[test]
    fn zero_embedded_error_grows_by_no_more_than_the_controller_cap() {
        assert_eq!(TrialError::adapt(0.01, 0., 0.).unwrap().suggestion, 0.05);
    }

    #[test]
    fn rejected_step_strictly_shrinks() {
        let old = 0.01;
        let adapted = TrialError::adapt(old, 2., 0.).unwrap().suggestion;
        assert!(adapted < old);
        assert!(adapted >= limits().minimum);
    }

    #[test]
    fn constant_stages_preserve_the_expected_endpoint() {
        let mut combined = [0.];
        control::array_stage_point(1, &[3.], 0.5, &[2.; 7], 7, &mut combined).unwrap();
        assert!((combined[0] - 4.0).abs() < 1.0e-14);
    }

    #[test]
    fn stage_storage_must_be_complete_before_the_model_is_called() {
        let mut point = [42.0];
        assert!(control::array_stage_point(1, &[3.], 0.5, &[2.; 6], 2, &mut point).is_none());
        assert_eq!(point, [42.0]);
        let mut rates = [f64::NAN; 7];
        rates[0] = 2.;
        control::array_stage_point(1, &[3.], 0.5, &rates, 2, &mut point).unwrap();
        assert_eq!(point, [3.2]);
        let (_, _, finite) =
            control::array_estimate(1, &[3.], &point, 0.5, &rates, &[1e-8], 1e-6, true).unwrap();
        assert!(!finite);
    }

    #[test]
    fn setup_derives_one_positive_absolute_tolerance_per_state() {
        let backend = EmbeddedStep::new(&setup());
        assert_eq!(backend.state_absolute_tolerances.len(), 1);
        assert!(backend.state_absolute_tolerances[0] > 0.0);
        assert_eq!(backend.initial_step.to_bits(), backend.next_step.to_bits());
    }
}
