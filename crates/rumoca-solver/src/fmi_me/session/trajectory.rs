//! The plugin's continuous extension of an accepted step, as the session
//! reads it: the session's own sampler, the sampler policy it shares with the
//! root scan, and the check that the accepted trajectory has a value at each
//! refused trial time a step covers (SPEC_0044).

use super::error::latched_failure;
use super::{MeSessionError, MeSessionLoss, MeSimulationSession, try_filled};
use crate::fmi_me::integrator::{
    MeDerivativeController, MeIntegrationError, MeIntegratorBackend, sample_complete,
};

impl MeSimulationSession<'_, '_> {
    /// Evaluate the plugin's native continuous extension.
    ///
    /// The session stands on its own accepted point here, so nothing above this
    /// call moved the component and nothing below it could: the sampler's own
    /// unwind has only the plugin's interior history to lose, and that loss is
    /// committed before the payload resumes.
    pub(super) fn sample_states(
        &self,
        time: f64,
        states: &mut [f64],
    ) -> Result<(), MeSessionError> {
        match caught_sample(self.backend.as_ref(), &self.host.derivatives, time, states) {
            Ok(sampled) => sampled,
            Err(payload) => {
                self.host.mark_unusable(MeSessionLoss::NumericalStep);
                std::panic::resume_unwind(payload);
            }
        }
    }

    /// Evaluate the model on the accepted trajectory at every refused trial
    /// time this step covers, from `start` through `end`.
    ///
    /// A trial refused because a value was not finite is retried with a smaller
    /// step, and a later step may then cross the refused time with no stage
    /// there. Where the accepted trajectory itself has no finite value, the run
    /// ends with the component's own error, as it would had a stage landed
    /// there; where it has one, the refused trial lay off the trajectory.
    pub(super) fn require_finite_at_refused_times(
        &self,
        start: f64,
        end: f64,
    ) -> Result<(), MeSessionError> {
        let refused = self.host.derivatives.take_refused_times_through(start, end);
        if refused.is_empty() {
            return Ok(());
        }
        let width = self.host.state_count;
        let mut states = try_filled(width, 0.0, "refused trial states")?;
        let mut derivatives = try_filled(width, 0.0, "refused trial derivatives")?;
        let event_boundary = self.host.next_event_time;
        for time in refused {
            self.sample_states(time, &mut states)?;
            self.host.settle_caught_excursion(|| {
                self.host
                    .derivatives
                    .evaluate_on_trajectory(time, &states, event_boundary, &mut derivatives)
                    .map_err(|error| latched_failure(MeIntegrationError::from(error)))
            })?;
        }
        Ok(())
    }
}

/// The whole `sample` policy, owned once for both sampler wrappers.
///
/// The capability is deactivated throughout, so a plugin that reaches for the
/// component here latches the typed misuse failure instead of evaluating it,
/// and the host surfaces that rather than the sample.
///
/// A panic out of the sampler moves nothing for exactly that reason: with the
/// window closed the plugin could not have reached the component at all. It can
/// still leave the plugin's own interior history half written, and
/// `MeIntegratorBackend` promises no rollback of it, so the numerical step is
/// lost either way; *whether the accepted point is also lost* depends instead
/// on what the caller already did to the component, which only the caller knows.
/// The payload is therefore handed back rather than acted on: the direct
/// session sampler, which stands on its accepted point, commits the
/// numerical-history loss itself, while a sampler reached from inside a scan
/// leaves both decisions to the one enclosing transaction, so a failed
/// restoration is never hidden behind an already-written numerical step
pub(super) fn caught_sample(
    backend: &dyn MeIntegratorBackend,
    derivatives: &MeDerivativeController,
    time: f64,
    states: &mut [f64],
) -> CaughtSample {
    let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        sample_complete(backend, time, states)
    }));
    caught.map(|outcome| match derivatives.take_error() {
        Some(latched) => Err(latched_failure(latched)),
        None => outcome.map_err(MeSessionError::from),
    })
}

/// What one closed-capability sampler call produced: the typed sample outcome,
/// or the plugin's original panic payload for its caller to route.
type CaughtSample = Result<Result<(), MeSessionError>, Box<dyn std::any::Any + Send>>;
