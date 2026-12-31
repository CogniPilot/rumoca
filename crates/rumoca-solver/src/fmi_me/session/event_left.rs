//! Keep an accepted endpoint's left observation until its FMI callback
//! decides whether the session needs to publish it.

use super::{MeContinuousPoint, MeSessionError, MeSimulationSession, TraceObservationRole};
use crate::fmi_me::kernel::StepEventSnapshot;

/// A scheduled event can need the point for entry even with tracing disabled.
pub(super) struct PendingEventLeft {
    pub(super) point: MeContinuousPoint,
    observation: Option<EventLeftObservation>,
}

enum EventLeftObservation {
    Scheduled(Vec<f64>),
    Speculative(StepEventSnapshot),
}

impl MeSimulationSession<'_, '_> {
    /// Observe the event-left candidate of an accepted endpoint.
    ///
    /// This runs while the plugin's native interval still exists and before
    /// `fmi3CompletedIntegratorStep`, so the coordinate, the sampled states, and
    /// retained component context describe the same continuous-left point. The
    /// row's admissibility is decided here, before any FMI getter runs; the
    /// recorder makes its own atomic decision when the row is published.
    ///
    /// At a scheduled event the component can need the same left point
    /// for an event-entry read, even when no observation can be published.
    pub(super) fn capture_endpoint_event_left(
        &mut self,
        event_time: f64,
        scheduled: bool,
    ) -> Result<Option<PendingEventLeft>, MeSessionError> {
        let coordinate = crate::timeline::event_left_limit_time(event_time);
        let publish = self.host.options.records_trace()
            && self
                .host
                .event_left_coordinate(coordinate, event_time)
                .is_some();
        if !publish && !scheduled {
            return Ok(None);
        }
        let Some((previous, accepted)) = self.host.retained_interval else {
            return Ok(None);
        };
        if coordinate < previous || coordinate > accepted {
            return Ok(None);
        }
        let mut workspace = self.scan_workspace.borrow_mut();
        let states = workspace.sample_buffer(self.host.state_count, "event-left sample")?;
        self.sample_states(coordinate, states)?;
        let point =
            MeContinuousPoint::new(coordinate, std::mem::take(states), self.host.state_count)?;
        let observation = if !publish {
            None
        } else if scheduled {
            let values = self
                .host
                .observe_scheduled_point(point.time(), point.states())?;
            Some(EventLeftObservation::Scheduled(values))
        } else {
            let kernel = self.host.kernel.borrow()?;
            Some(EventLeftObservation::Speculative(
                StepEventSnapshot::capture(&kernel)?,
            ))
        };
        Ok(Some(PendingEventLeft { point, observation }))
    }

    /// Retain a captured left candidate as published evidence.
    pub(super) fn publish_event_left(
        &mut self,
        pending: Option<&PendingEventLeft>,
    ) -> Result<(), MeSessionError> {
        let Some(PendingEventLeft {
            point,
            observation: Some(observation),
        }) = pending
        else {
            return Ok(());
        };
        let deferred;
        let values = match observation {
            EventLeftObservation::Scheduled(values) => values,
            EventLeftObservation::Speculative(component) => {
                deferred = self.host.observe_saved_point(
                    component.at_event()?,
                    point.time(),
                    point.states(),
                )?;
                &deferred
            }
        };
        self.host
            .record_observed(TraceObservationRole::EventLeft, point.time(), values)
    }
}
