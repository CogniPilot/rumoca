//! Test-only hooks that read a session's private state, for the session tests
//! in `fmi_me::tests`. None of this is compiled outside tests.

use super::MeSimulationSession;
use crate::fmi_me::{MeSessionError, MeTime};
use crate::runtime::timeout::TimeoutBudget;

impl MeSimulationSession<'_, '_> {
    /// The session's own accepted point, bit-exact.
    pub(in crate::fmi_me) fn verification_session_point(&self) -> (u64, Vec<u64>) {
        (
            self.host.time.to_bits(),
            self.host
                .states
                .iter()
                .map(|value| value.to_bits())
                .collect(),
        )
    }

    /// The right endpoint of the held live observation, before commitment.
    pub(in crate::fmi_me) fn verification_deferred_end(&self) -> Option<f64> {
        self.deferred
            .as_ref()
            .map(|crossing| crossing.step.accepted().time())
    }

    /// At `time` on the session's current states: the retained indicators the
    /// host refreshes there, and the indicators the root scan reads at the same
    /// coordinate under the session's event boundary. One judging point means
    /// the two are equal, including on the boundary instant itself.
    pub(in crate::fmi_me) fn verification_retained_and_scan_indicators_at(
        &mut self,
        time: f64,
    ) -> (Vec<f64>, Vec<f64>) {
        self.host.time = time;
        self.host
            .refresh_retained_indicators()
            .expect("the retained indicators refresh");
        let retained = self.host.retained_indicators.clone();
        let mut scan = Vec::new();
        {
            let mut kernel = self
                .host
                .kernel
                .borrow_mut()
                .expect("verification requires an active session");
            kernel
                .set_time(MeTime::new(time, self.host.next_event_time))
                .expect("the scan coordinate is admissible");
            kernel
                .set_continuous_states(&self.host.states)
                .expect("the scan states are admissible");
            kernel
                .get_event_indicators(&mut scan)
                .expect("the scan reads its indicators");
        }
        (retained, scan)
    }

    /// The coordinate the *component* is standing on, bit-exact.
    ///
    /// ME-BUF-001 makes this and [`Self::verification_session_point`] one fact;
    /// an ablation asserts they agree after every failure
    pub(in crate::fmi_me) fn verification_component_point(&self) -> (u64, Vec<u64>) {
        let (_, time, states, _) = self
            .host
            .kernel
            .borrow()
            .expect("verification requires an active session")
            .verification_observable_state();
        (time, states)
    }

    /// Whether the component and not just the host flag reached FMI
    /// Terminated.  This is deliberately a boolean: the private lifecycle type
    /// does not become part of the session API merely to support an ablation.
    pub(in crate::fmi_me) fn verification_component_is_terminated(&self) -> bool {
        self.host
            .kernel
            .borrow()
            .expect("verification requires an active session")
            .verification_observable_state()
            .0
            == crate::fmi_me::lifecycle::MeState::Terminated
    }

    /// Expire the wall budget now without sleeping: a zero-length deadline is
    /// already reached at every later check.
    pub(in crate::fmi_me) fn verification_expire_budget(&mut self) {
        self.host.budget = TimeoutBudget::new(Some(f64::MIN_POSITIVE));
    }

    /// Whether the retained derivative capability is currently reachable.
    pub(in crate::fmi_me) fn verification_capability_is_active(&self) -> bool {
        self.host.derivatives.is_active()
    }

    /// Issue `fmi3Terminate` on the component underneath the session.
    ///
    /// `fmi3Terminate` is an ordinary standard call; the master algorithm simply
    /// never issues it mid-run, so this is the only way to reach the cases where
    /// an excursion's own body *and* its restoration both fail. It moves nothing
    /// and decides nothing: every later operation an ablation drives is a
    /// production one.
    pub(in crate::fmi_me) fn verification_terminate_component(&mut self) {
        self.host
            .kernel
            .borrow_mut()
            .expect("verification requires an active session")
            .terminate()
            .expect("fmi3Terminate is legal once");
    }

    /// Run one off-point observation against a component that has been
    /// terminated underneath the session.
    ///
    /// The excursion is the production one — nothing here is a test-only branch
    /// inside the master algorithm.
    pub(in crate::fmi_me) fn verification_observe_off_point_after_terminate(
        &mut self,
        time: f64,
        states: &[f64],
    ) -> MeSessionError {
        self.verification_terminate_component();
        self.host
            .observe_off_point(time, states)
            .expect_err("a terminated component refuses the observation and the restoration")
    }
}
