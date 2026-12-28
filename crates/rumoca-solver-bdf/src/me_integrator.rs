//! Rumoca numerical differentiation behind the opaque Model Exchange interface.

mod decay;
mod equations;
mod history;
mod method;
mod newton;

#[cfg(test)]
mod convergence_tests;
#[cfg(test)]
mod decay_tests;
#[cfg(test)]
mod failure_budget_tests;
#[cfg(test)]
mod ndf_error_tests;
#[cfg(test)]
mod observation_tests;
#[cfg(test)]
mod tests;
#[cfg(test)]
mod work_counts_tests;

use crate::kernels;
use equations::Equations;
use method::Method;
use rumoca_solver::fmi_me::numerical_observation::{
    AdapterWriter, SettingField, SettingValue, SettingsStage,
};
use rumoca_solver::fmi_me::{
    MeAdvanceRequest, MeContinuousPoint, MeDerivativeHandle, MeIntegrationError,
    MeIntegratorBackend, MeNumericalFailure, MeNumericalSetup, MeStepCandidate, MeWorkCounts,
    MeWorkCountsSink, accepted_interval_contains, accepted_step_roundoff,
};

const METHOD: &str = "bdf";

/// Build the BDF numerical plugin accepted by the common FMI ME host.
///
/// No method-specific type crosses the returned trait-object boundary.
#[must_use]
pub fn model_exchange_integrator(
    setup: MeNumericalSetup,
) -> Box<dyn MeIntegratorBackend + 'static> {
    model_exchange_integrator_with_observation(setup, None)
}

/// Construct the same numerical method with an optional write-only settings endpoint.
#[must_use]
pub fn model_exchange_integrator_with_observation(
    setup: MeNumericalSetup,
    observation: Option<AdapterWriter>,
) -> Box<dyn MeIntegratorBackend + 'static> {
    model_exchange_integrator_with_work_counts(setup, observation, None)
}

/// Construct the same numerical method, also publishing its running work totals
/// to `work` (measurement only; see `rumoca_solver::fmi_me::work_counts`).
#[must_use]
pub fn model_exchange_integrator_with_work_counts(
    setup: MeNumericalSetup,
    observation: Option<AdapterWriter>,
    work: Option<MeWorkCountsSink>,
) -> Box<dyn MeIntegratorBackend + 'static> {
    Box::new(BdfIntegrator {
        setup,
        observation,
        work,
        counts: MeWorkCounts::default(),
        active: None,
    })
}

struct BdfIntegrator {
    setup: MeNumericalSetup,
    observation: Option<AdapterWriter>,
    work: Option<MeWorkCountsSink>,
    counts: MeWorkCounts,
    active: Option<Active>,
}

/// A derivative handle and the method initialized from its certified pattern.
/// Only an identical pattern admits reusing the allocation at a new point.
struct Active {
    source: MeDerivativeHandle,
    method: Method,
}

struct Settings {
    rtol: f64,
    initial: f64,
    atol: Vec<f64>,
    newton_tolerance: f64,
}

impl Settings {
    fn new(setup: &MeNumericalSetup) -> Result<Self, MeIntegrationError> {
        let rtol = setup.relative_tolerance();
        Ok(Self {
            rtol,
            initial: setup.initial_step_hint().unwrap_or(1.0e-3),
            atol: scaled_absolute_tolerances(setup)?,
            newton_tolerance: kernels::newton_tolerance([rtol, f64::EPSILON])[0],
        })
    }

    fn observe(&self, writer: Option<&AdapterWriter>, stage: SettingsStage) {
        if let Some(writer) = writer {
            record_bdf_settings(writer, stage, &[self.rtol, self.initial], &self.atol);
        }
    }

    fn square(&self, index: usize, value: f64, error: f64) -> f64 {
        kernels::scaled_square([error, value, self.atol[index], self.rtol])[0]
    }

    fn probe_limit(&self, state: &[f64], rate: &[f64], nominals: &[f64]) -> f64 {
        state.iter().zip(rate).zip(nominals).fold(
            self.initial,
            |bound, ((&value, &rate), &nominal)| {
                kernels::probe_limit([bound, value, rate, nominal])[0]
            },
        )
    }

    fn scaled_norm(&self, state: &[f64], error: &[f64]) -> f64 {
        debug_assert_eq!(state.len(), self.atol.len());
        debug_assert_eq!(error.len(), state.len());
        self.norm(
            error
                .iter()
                .enumerate()
                .map(|(i, &value)| self.square(i, state[i], value))
                .sum(),
        )
    }

    fn norm(&self, sum: f64) -> f64 {
        kernels::root_mean_square([sum, self.atol.len() as f64])[0]
    }
}

impl BdfIntegrator {
    fn construct(
        &mut self,
        point: &MeContinuousPoint,
        source: MeDerivativeHandle,
    ) -> Result<Active, MeIntegrationError> {
        let previous = self.active.take();
        let failure = MeNumericalFailure::Construction;
        let width = self.setup.state_nominals().len();
        if point.width() != width || source.state_count() != width {
            return Err(numerical(
                failure,
                "BDF point, setup and derivative widths disagree",
            ));
        }
        let settings = Settings::new(&self.setup)?;
        let writer = self.observation.as_ref();
        settings.observe(writer, SettingsStage::Requested);
        let pattern = source.state_jacobian_columns().ok_or_else(|| {
            numerical(failure, "the component carries no certified state-Jacobian relation to color the BDF Jacobian with")
        })?;
        settings.observe(writer, SettingsStage::ConstructionStarted);
        // This plugin's setup is immutable. Reuse the coloring, symbolic LU
        // and storage only when the component certifies the same ordered rows.
        // Restart always rebuilds the history and evaluates the new Jacobian.
        let mut method = match previous {
            Some(active) if active.source.state_jacobian_columns() == Some(pattern) => {
                active.method
            }
            _ => Method::new(settings, pattern)?,
        };
        method.settings.observe(writer, SettingsStage::Constructed);
        let mut calls = Equations::new(&source, &mut self.counts);
        method.restart(
            &mut calls,
            point.time(),
            point.states(),
            self.setup.state_nominals(),
            failure,
        )?;
        if let Some(writer) = writer {
            writer.initialized();
        }
        Ok(Active { source, method })
    }

    fn publish_work(&self) {
        if let Some(sink) = &self.work {
            sink.set(self.counts);
        }
    }

    fn advance_once(
        &mut self,
        request: &MeAdvanceRequest,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let active = self.active.as_mut().ok_or_else(uninitialized)?;
        let point = request.current();
        if !active
            .method
            .history
            .starts_at(point.time(), point.states())
        {
            return Err(numerical(
                MeNumericalFailure::AdvanceExhausted,
                "the retained BDF history does not start at the host-issued current point",
            ));
        }
        let mut calls = Equations::new(&active.source, &mut self.counts);
        active
            .method
            .advance(&mut calls, request.latest_accepted_time())
    }
}

fn uninitialized() -> MeIntegrationError {
    numerical(
        MeNumericalFailure::Construction,
        "the host has not initialized BDF",
    )
}

impl MeIntegratorBackend for BdfIntegrator {
    fn initialize(
        &mut self,
        point: &MeContinuousPoint,
        source: MeDerivativeHandle,
    ) -> Result<(), MeIntegrationError> {
        let active = self.construct(point, source);
        self.publish_work();
        self.active = Some(active?);
        Ok(())
    }

    fn advance(
        &mut self,
        request: &MeAdvanceRequest,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let result = self.advance_once(request);
        self.publish_work();
        result
    }

    fn sample(&self, time: f64, states: &mut [f64]) -> Result<(), MeIntegrationError> {
        self.active
            .as_ref()
            .ok_or_else(uninitialized)?
            .method
            .history
            .sample(time, states)
    }

    fn truncate_reset(&mut self, point: &MeContinuousPoint) -> Result<(), MeIntegrationError> {
        let active = self.active.as_mut().ok_or_else(uninitialized)?;
        active
            .method
            .settings
            .observe(self.observation.as_ref(), SettingsStage::RetainedAfterReset);
        let mut calls = Equations::new(&active.source, &mut self.counts);
        let result = active.method.restart(
            &mut calls,
            point.time(),
            point.states(),
            self.setup.state_nominals(),
            MeNumericalFailure::Reset,
        );
        self.publish_work();
        result
    }
}

fn try_copy(source: &[f64], context: &'static str) -> Result<Vec<f64>, MeIntegrationError> {
    let mut values = Vec::new();
    values
        .try_reserve_exact(source.len())
        .map_err(|_| MeIntegrationError::Allocation {
            context,
            entries: source.len(),
        })?;
    values.extend_from_slice(source);
    Ok(values)
}

fn scaled_absolute_tolerances(setup: &MeNumericalSetup) -> Result<Vec<f64>, MeIntegrationError> {
    let nominals = setup.state_nominals();
    let mut tolerances = Vec::new();
    tolerances
        .try_reserve_exact(nominals.len())
        .map_err(|_| MeIntegrationError::Allocation {
            context: "BDF absolute tolerances",
            entries: nominals.len(),
        })?;
    let absolute_tolerance = setup.absolute_tolerance();
    tolerances.extend(
        nominals
            .iter()
            .map(|nominal| (absolute_tolerance * nominal).clamp(f64::MIN_POSITIVE, f64::MAX)),
    );
    Ok(tolerances)
}

fn numerical(category: MeNumericalFailure, error: impl std::fmt::Display) -> MeIntegrationError {
    MeIntegrationError::numerical(METHOD, category, error.to_string())
}

/// BDF owns the schema: two scalar cells (rtol, initial step), then all actual
/// per-state absolute tolerances. The neutral record never assumes that shape.
fn record_bdf_settings(
    observation: &AdapterWriter,
    stage: SettingsStage,
    scalars: &[f64; 2],
    absolute_tolerances: &[f64],
) {
    observation.backend_values(
        stage,
        rumoca_solver::NumericalBackend::Bdf,
        1,
        scalars,
        absolute_tolerances,
    );
    observation.setting(
        stage,
        SettingField::RelativeTolerance,
        SettingValue::Known(&scalars[..1]),
    );
    observation.setting(
        stage,
        SettingField::InitialStep,
        SettingValue::Known(&scalars[1..]),
    );
    // The problem uses its complete per-state vector (backend tag 1), not
    // a retained scalar tolerance. The scalar request stays host-owned.
    observation.setting(
        stage,
        SettingField::ScalarAbsoluteTolerance,
        SettingValue::NotApplicable,
    );
    observation.setting(
        stage,
        SettingField::StateAbsoluteTolerances,
        SettingValue::Known(absolute_tolerances),
    );
    // The integrator stores scaled tolerances, not a separate nominal vector. The
    // host's complete issued nominals remain in the distinct setup record.
    observation.setting(
        stage,
        SettingField::StateNominals,
        SettingValue::NotApplicable,
    );
}
