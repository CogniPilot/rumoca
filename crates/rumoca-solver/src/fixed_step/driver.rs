//! Fixed-step FMI ME driver. The Modelica catalogue supplies the stage
//! program and the default method at each order. A named request can
//! select another table of the same order.
//!
//! The semi-implicit scheme, valid with order 1 only, is the partitioned
//! (symplectic) Euler step over the kinematic states the Solve IR issues
//! through the derivative handle (`MeDerivativeHandle::kinematic_states`):
//! one full evaluation `f(t, x)`; every other state advances by `h f`; the
//! kinematic states then advance by `h g`, where `g` is their derivative at
//! `t` with the other states already advanced, evaluated without a second
//! algebraic refresh. For a mechanical model the kinematic states are the
//! positions, so positions move with the new velocities. With no kinematic
//! state, or no other state, the step is explicit Euler bit for bit and spends
//! one evaluation; otherwise one full and one kinematic evaluation.
//!
//! The checked table supplies the folds, stage coordinates, update and
//! continuous extension. With an end slope, the driver samples the
//! Hermite extension. Otherwise it samples the chord. Neither requires
//! a new model evaluation. On a failed trial the driver forwards the
//! typed discard without committing the step.

mod options;
#[cfg(test)]
mod reference_tests;
#[cfg(test)]
mod semi_implicit_tests;
#[cfg(test)]
mod tests;

pub use options::FixedStepOptionsKey;

use super::{bounded_step, kernels};
use crate::BackendOptionsError;
use crate::fmi_me::{
    MeAdvanceRequest, MeContinuousPoint, MeDerivativeHandle, MeFixedStepRoles, MeFixedStepTableau,
    MeFixedStepTerms, MeIntegrationError, MeIntegratorBackend, MeNumericalFailure,
    MeNumericalSetup, MeStepCandidate, accepted_interval_contains,
};

use crate::fmi_me::embedded::{evaluate_derivative_in, resize_work, try_copied};

const METHOD: &str = "fixed-step";

/// Fixed step, order and scheme of the fixed-step plugin.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct FixedStepConfig {
    /// The fixed internal step `h` in seconds.
    pub step: f64,
    /// The endpoint order of the method.
    pub order: u32,
    /// How the states advance; the semi-implicit scheme requires order 1.
    pub scheme: FixedStepScheme,
}

impl Default for FixedStepConfig {
    fn default() -> Self {
        let defaults = super::defaults();
        Self {
            step: defaults.step,
            order: defaults.order,
            scheme: FixedStepScheme::Explicit,
        }
    }
}

/// How one fixed step advances the states.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub enum FixedStepScheme {
    /// Every state from the stages of the explicit method the order selects.
    #[default]
    Explicit,
    /// A specific explicit method from the Modelica catalogue.
    Named(&'static str),
    /// Partitioned Euler over the Solve IR kinematic states: the other states
    /// advance first and the kinematic states from their derivative at the
    /// advanced values.
    SemiImplicit,
}

/// The issued tableau of the method one configured order and scheme select.
#[derive(Debug, Clone, PartialEq)]
struct Method(MeFixedStepTableau);

impl Method {
    fn from_config(order: u32, scheme: FixedStepScheme) -> Result<Self, BackendOptionsError> {
        let roles = match scheme {
            FixedStepScheme::Named(name) => {
                let (declared, table) =
                    MeFixedStepTableau::named(name).map_err(|_| options::invalid_method())?;
                if declared != order {
                    return Err(options::invalid_order());
                }
                return Ok(Self(table));
            }
            FixedStepScheme::Explicit => MeFixedStepRoles::Uniform,
            FixedStepScheme::SemiImplicit => MeFixedStepRoles::Kinematic,
        };
        MeFixedStepTableau::issue(order, roles)
            .map(Self)
            .map_err(|reason| {
                if reason.roles_not_admitted() {
                    options::invalid_scheme()
                } else {
                    options::invalid_order()
                }
            })
    }

    /// Local accuracy order of the method's native continuous extension.
    const fn continuous_extension_order(&self) -> u32 {
        self.0.extension_order()
    }

    /// Index of the stage evaluated at the end time, when the method has one.
    const fn end_stage(&self) -> Option<usize> {
        self.0.end_stage()
    }

    /// Stage slopes the workspace holds: one per stage, and one for the
    /// kinematic derivative of the partitioned scheme.
    fn slope_count(&self) -> usize {
        self.0.stage_count() + usize::from(self.0.roles() == MeFixedStepRoles::Kinematic)
    }
}

/// Build the fixed-step explicit plugin accepted by the common FMI ME host.
///
/// `config` is validated here as well, so a value that never passed
/// [`FixedStepConfig::validate_request`] is the same typed failure rather than
/// a silently substituted method.
pub fn fixed_step_integrator(
    setup: MeNumericalSetup,
    config: FixedStepConfig,
) -> Result<Box<dyn MeIntegratorBackend + 'static>, BackendOptionsError> {
    let method = config.checked_method()?;
    Ok(Box::new(FixedStepIntegrator::new(
        setup.state_nominals().len(),
        config.step,
        method,
    )))
}

struct FixedStepIntegrator {
    width: usize,
    step: f64,
    derivatives: Option<MeDerivativeHandle>,
    work: ExplicitStages,
    accepted_interval: Option<HermiteInterval>,
}

/// One checked stage program and the scratch space it needs. Both FMI
/// importers run this same program against their own derivative callbacks.
pub(crate) struct ExplicitStages {
    method: Method,
    /// Stage derivatives `k_1..k_s` of the current step, then the kinematic
    /// derivative of the partitioned scheme.
    slopes: Vec<Vec<f64>>,
    /// The stage state a derivative is evaluated at.
    stage: Vec<f64>,
    /// The step's endpoint.
    end: Vec<f64>,
}

impl ExplicitStages {
    fn new(method: Method) -> Self {
        Self {
            slopes: vec![Vec::new(); method.slope_count()],
            stage: Vec::new(),
            end: Vec::new(),
            method,
        }
    }

    pub(crate) fn named(name: &str, width: usize) -> Result<Self, MeIntegrationError> {
        let (_, tableau) = MeFixedStepTableau::named(name).map_err(|_| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Construction,
                "unknown Modelica fixed-step method",
            )
        })?;
        let mut stages = Self::new(Method(tableau));
        stages.resize(width)?;
        Ok(stages)
    }

    fn resize(&mut self, width: usize) -> Result<(), MeIntegrationError> {
        for slope in &mut self.slopes {
            resize_work(slope, width, "fixed-step derivative workspace")?;
        }
        resize_work(&mut self.stage, width, "fixed-step stage workspace")?;
        resize_work(&mut self.end, width, "fixed-step endpoint workspace")?;
        Ok(())
    }

    pub(crate) fn evaluate<E>(
        &mut self,
        time: f64,
        state: &[f64],
        step: f64,
        end_time: f64,
        mut derivative: impl FnMut(f64, &[f64], &mut Vec<f64>) -> Result<(), E>,
    ) -> Result<&[f64], E> {
        let Self {
            method: Method(tableau),
            slopes: k,
            stage,
            end,
        } = self;
        for index in 0..tableau.stage_count() {
            let (done, rest) = k.split_at_mut(index);
            let terms = tableau.stage_terms(index);
            // A stage that folds no slope is evaluated at the start state.
            let point: &[f64] = if terms.is_empty() {
                state
            } else {
                combine_into(tableau, state, step, terms, done, stage);
                stage
            };
            let at = tableau.stage_time(index, time, step, end_time);
            derivative(at, point, &mut rest[0])?;
        }
        combine_into(tableau, state, step, tableau.update_terms(), k, end);
        Ok(end)
    }
}

/// One accepted interval and what its continuous extension reads.
#[derive(Default)]
struct HermiteInterval {
    start_time: f64,
    end_time: f64,
    /// The step length the slopes are scaled by.
    step: f64,
    start: Vec<f64>,
    end: Vec<f64>,
    start_slope: Vec<f64>,
    /// Empty for the one-stage method, whose extension is the chord.
    end_slope: Vec<f64>,
}

impl HermiteInterval {
    /// Reserve all state-sized buffers before changing the accepted interval.
    fn reserve(&mut self, width: usize, slopes: bool) -> Result<(), MeIntegrationError> {
        let buffers = [
            &mut self.start,
            &mut self.end,
            &mut self.start_slope,
            &mut self.end_slope,
        ];
        for buffer in buffers.into_iter().take(if slopes { 4 } else { 2 }) {
            if buffer.capacity() < width {
                buffer
                    .try_reserve_exact(width - buffer.len())
                    .map_err(|_| MeIntegrationError::Allocation {
                        context: "fixed-step continuous extension",
                        entries: width,
                    })?;
            }
        }
        Ok(())
    }

    fn evaluate_into(&self, time: f64, states: &mut [f64]) {
        let [theta] = kernels::fraction([self.start_time, self.end_time, time]);
        let chord = states.iter_mut().zip(&self.start).zip(&self.end);
        if self.end_slope.is_empty() {
            for ((out, start), end) in chord {
                [*out] = kernels::chord([*start, *end, theta]);
            }
            return;
        }
        let slopes = self.start_slope.iter().zip(&self.end_slope);
        for (((out, start), end), (start_slope, end_slope)) in chord.zip(slopes) {
            [*out] = kernels::hermite([*start, *end, *start_slope, *end_slope, self.step, theta]);
        }
    }
}

impl FixedStepIntegrator {
    fn new(width: usize, step: f64, method: Method) -> Self {
        let work = ExplicitStages::new(method);
        Self {
            width,
            step,
            derivatives: None,
            work,
            accepted_interval: None,
        }
    }

    /// One step of length `step` ending at `end_time`; the endpoint lands in
    /// `work.end` and the stage derivatives stay in `work.slopes`.
    fn trial_step(
        &mut self,
        time: f64,
        state: &[f64],
        step: f64,
        end_time: f64,
    ) -> Result<(), MeIntegrationError> {
        let derivatives = self.derivatives.as_ref().ok_or_else(missing_handle)?;
        self.work
            .evaluate(time, state, step, end_time, |at, point, slope| {
                evaluate(derivatives, at, point, slope)
            })?;
        let ExplicitStages {
            method: Method(tableau),
            slopes: k,
            stage,
            end,
        } = &mut self.work;
        if tableau.roles() == MeFixedStepRoles::Kinematic {
            let slope = &mut k[tableau.stage_count()];
            advance_kinematic(derivatives, time, state, step, stage, slope, end)?;
        }
        if end.iter().any(|value| !value.is_finite()) {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::AdvanceExhausted,
                "the explicit step produced a non-finite state",
            ));
        }
        Ok(())
    }

    /// Retain the step just taken as the accepted interval, reusing the
    /// previous interval's buffers.
    fn retain_interval(
        &mut self,
        start: &MeContinuousPoint,
        step: f64,
        end_time: f64,
    ) -> Result<(), MeIntegrationError> {
        let mut fresh = HermiteInterval::default();
        let interval = self.accepted_interval.as_mut().unwrap_or(&mut fresh);
        interval.reserve(self.width, self.work.method.end_stage().is_some())?;
        interval.start_time = start.time();
        interval.end_time = end_time;
        interval.step = step;
        overwrite(&mut interval.start, start.states());
        overwrite(&mut interval.end, &self.work.end);
        interval.end_slope.clear();
        if let Some(end_stage) = self.work.method.end_stage() {
            overwrite(&mut interval.start_slope, &self.work.slopes[0]);
            overwrite(&mut interval.end_slope, &self.work.slopes[end_stage]);
        }
        if self.accepted_interval.is_none() {
            self.accepted_interval = Some(fresh);
        }
        Ok(())
    }
}

impl MeIntegratorBackend for FixedStepIntegrator {
    fn continuous_extension_order(&self) -> Option<u32> {
        Some(self.work.method.continuous_extension_order())
    }

    fn initialize(
        &mut self,
        point: &MeContinuousPoint,
        derivatives: MeDerivativeHandle,
    ) -> Result<(), MeIntegrationError> {
        if derivatives.state_count() != point.width() || self.width != point.width() {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Construction,
                "numerical setup, derivative source, and component state widths differ",
            ));
        }
        self.work.resize(self.width)?;
        self.derivatives = Some(derivatives);
        self.accepted_interval = None;
        Ok(())
    }

    fn advance(
        &mut self,
        request: &MeAdvanceRequest,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let start = request.current();
        let now = start.time();
        let latest = request.latest_accepted_time();
        let (step, end_time) = bounded_step(now, latest, request.max_step_duration(), self.step)
            .ok_or(MeIntegrationError::StepSizeUnderflow {
                method: METHOD,
                from_time: now,
                to_time: latest,
            })?;
        // The step is fixed: a refused trial point would be refused again by
        // the same step, so the typed failure is returned at once with the
        // accepted interval untouched.
        self.trial_step(now, start.states(), step, end_time)?;
        let endpoint = try_copied(&self.work.end, "fixed-step accepted endpoint")?;
        self.retain_interval(start, step, end_time)?;
        Ok(MeStepCandidate::new(
            end_time,
            endpoint,
            self.work.method.continuous_extension_order(),
        ))
    }

    fn sample(&self, time: f64, states: &mut [f64]) -> Result<(), MeIntegrationError> {
        let interval = self.accepted_interval.as_ref().ok_or_else(|| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                "no accepted interval is available",
            )
        })?;
        if states.len() != self.width {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                "the sampler output width differs from the initialized component width",
            ));
        }
        if !accepted_interval_contains(interval.start_time, interval.end_time, time) {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                format!(
                    "sample time {time} lies outside [{}, {}]",
                    interval.start_time, interval.end_time
                ),
            ));
        }
        interval.evaluate_into(time, states);
        Ok(())
    }

    fn truncate_reset(&mut self, point: &MeContinuousPoint) -> Result<(), MeIntegrationError> {
        if point.width() != self.width {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Reset,
                "the reset point width differs from the initialized component width",
            ));
        }
        // No stage, slope or step-size history survives a step, so the only
        // thing to forget is the interval the host just truncated.
        self.accepted_interval = None;
        Ok(())
    }
}

fn missing_handle() -> MeIntegrationError {
    MeIntegrationError::numerical(
        METHOD,
        MeNumericalFailure::Construction,
        "the host has not initialized the derivative capability",
    )
}

fn evaluate(
    derivatives: &MeDerivativeHandle,
    time: f64,
    states: &[f64],
    out: &mut Vec<f64>,
) -> Result<(), MeIntegrationError> {
    evaluate_derivative_in(
        derivatives,
        time,
        states,
        out,
        "fixed-step derivative workspace",
    )
}

/// Replace the kinematic entries of the explicit endpoint `end` by
/// `state + step * g`, where `g` is the kinematic derivative with every other
/// state already at `end`. Nothing to do when either side of the partition
/// is empty: `end` is then the explicit Euler endpoint.
fn advance_kinematic(
    derivatives: &MeDerivativeHandle,
    time: f64,
    state: &[f64],
    step: f64,
    stage: &mut [f64],
    slope: &mut Vec<f64>,
    end: &mut [f64],
) -> Result<(), MeIntegrationError> {
    let kinematic = derivatives.kinematic_states();
    if kinematic.is_empty() || kinematic.len() >= state.len() {
        return Ok(());
    }
    // The kinematic states are read at the step start, as the full
    // evaluation saw them.
    stage.copy_from_slice(end);
    for &index in kinematic {
        stage[index] = state[index];
    }
    evaluate_kinematic(derivatives, time, stage, slope)?;
    for &index in kinematic {
        end[index] = super::advance(state[index], step, slope[index]);
    }
    Ok(())
}

/// The kinematic state derivatives at a point that differs from the last full
/// evaluation only in the other states; the same refusal routing as
/// [`evaluate`].
fn evaluate_kinematic(
    derivatives: &MeDerivativeHandle,
    time: f64,
    states: &[f64],
    out: &mut Vec<f64>,
) -> Result<(), MeIntegrationError> {
    resize_work(
        out,
        derivatives.state_count(),
        "fixed-step kinematic workspace",
    )?;
    derivatives.kinematic_derivatives_into(time, states, out);
    if derivatives.take_discard() {
        return Err(MeIntegrationError::ComponentDiscard { time });
    }
    if derivatives.has_failed() {
        return Err(MeIntegrationError::DerivativeRefused);
    }
    Ok(())
}

/// Overwrite a retained buffer, keeping its allocation.
fn overwrite(buffer: &mut Vec<f64>, source: &[f64]) {
    buffer.clear();
    buffer.extend_from_slice(source);
}

/// `out = state + step * fold(terms)`, the fold `tableau` issues over the
/// stage `slopes`.
fn combine_into(
    tableau: &MeFixedStepTableau,
    state: &[f64],
    step: f64,
    terms: MeFixedStepTerms<'_>,
    slopes: &[Vec<f64>],
    out: &mut [f64],
) {
    for (index, (out, value)) in out.iter_mut().zip(state).enumerate() {
        let delta = tableau.fold(terms, |stage| slopes[stage][index]);
        *out = super::advance(*value, step, delta);
    }
}
