//! Component-owned processing of one Modelica event boundary.

use super::{
    MeError, SharedCoordinates, SolveMeKernel, StateTimeCoincidence, advance_states_to_event_probe,
    event_right_limit_state_derivatives, event_update_application_time, state_values_match,
};
use crate::{
    runtime::{
        schedule::{RuntimeEventStop, StopPhases},
        solve_ops::EventPreMode,
        solve_runtime::{EventObservation, EventUpdateRowFilter},
    },
    timeline::bounded_event_right_limit_time,
};

pub(super) struct EventBoundaryOutcome {
    pub(super) final_t: f64,
    pub(super) right_limit_t: Option<f64>,
}

pub(super) fn event_boundary_horizon(event: RuntimeEventStop, target: f64, horizon: f64) -> f64 {
    match (event.pre_mode, event.observe_right_limit) {
        // (a time relation crossing at this instant is read past it: as far as a time event's)
        (EventPreMode::EventEntry | EventPreMode::Fixed, _) if event.relation_right_limit => {
            horizon
        }
        (EventPreMode::EventEntry | EventPreMode::Fixed, _) => target,
        (EventPreMode::FollowCurrent, true) => horizon,
        (EventPreMode::FollowCurrent, false) => target,
    }
}

impl SolveMeKernel {
    pub(super) fn process_runtime_event_boundary(
        &mut self,
        event_time: f64,
        horizon: f64,
        event: RuntimeEventStop,
    ) -> Result<EventBoundaryOutcome, MeError> {
        if self.advance_state_to_event_right_limit {
            self.time = event_time;
        }
        let right_time = bounded_event_right_limit_time(event_time, horizon);
        let replay = !event.phases.has_terminal()
            && event.observe_right_limit
            && event.pre_mode == EventPreMode::FollowCurrent
            && right_time > event_time;
        if event.phases != StopPhases::Terminal || self.state_time_coincidence.is_some() {
            let observation = if replay {
                EventObservation::Probe(event_time)
            } else {
                EventObservation::At(event_time)
            };
            self.apply_event_time(event_time, event, observation)?;
        }
        if event.phases.has_terminal() {
            if self.termination.is_none() && !self.state_time_coincidence.is_consumed() {
                self.apply_terminal_event(event_time)?;
            }
            return Ok(EventBoundaryOutcome {
                final_t: event_time,
                right_limit_t: None,
            });
        }
        let right_limit_t = if replay && self.termination.is_none() {
            self.apply_event_right_limit(event_time, right_time)?;
            Some(right_time)
        } else if event.relation_right_limit
            && self.termination.is_none()
            && right_time > event_time
        {
            // (Not after a tick that terminated the simulation: nothing follows
            // it. Nor where a root is found again at an instant whose pass ran
            // already: the schedule records the pass below and hands that root
            // an event that no longer asks for it.)
            // The instant's own event is done: the clock ticked at the instant.
            // A scheduled time event shares it; its relation (`time > c`) is
            // false at the instant itself and is read past it now, as that
            // event alone would be (MLS 3.7 §8.5: every event of an instant).
            // The tick's own rows and actions ran at the instant and stay as
            // they are, its reinitializations too: this pass is an event
            // after the tick's. It enters from what the tick committed (no
            // entry snapshot of the tick's to go back to) and settles what no
            // clock owns.
            let entry_y = self.boundary_event_pre_y.take();
            let entry_p = self.boundary_event_pre_p.take();
            let coincidence = std::mem::replace(
                &mut self.state_time_coincidence,
                StateTimeCoincidence::Unconsumed,
            );
            let applied = self.apply_event_right_limit(event_time, right_time);
            self.state_time_coincidence = coincidence;
            self.boundary_event_pre_y = entry_y;
            self.boundary_event_pre_p = entry_p;
            applied?;
            self.stop_schedule.record_relation_read(event_time);
            Some(right_time)
        } else {
            None
        };
        let final_t = if event.observe_right_limit || right_limit_t.is_some() {
            right_time
        } else {
            event_time
        };
        Ok(EventBoundaryOutcome {
            final_t,
            right_limit_t,
        })
    }

    fn begin_event_pass(&mut self, event_pre_y: SharedCoordinates, event_pre_p: SharedCoordinates) {
        self.boundary_event_pre_y = Some(event_pre_y.clone());
        self.boundary_event_pre_p = Some(event_pre_p.clone());
        self.pending_event_pre_y = Some(event_pre_y);
        self.pending_event_pre_p = Some(event_pre_p);
    }

    /// The final event (MLS §8.6) sees the completed stop-time event as
    /// its entry state. A coincident sample has already consumed its tick.
    fn apply_terminal_event(&mut self, event_time: f64) -> Result<(), MeError> {
        let index = self
            .runtime
            .model()
            .problem
            .solve_layout
            .terminal_event_parameter_index
            .ok_or_else(|| MeError::Contract {
                reason: "terminal event has no activation slot".into(),
            })?;
        self.begin_event_pass(
            std::rc::Rc::new(self.current_solver_y()?),
            self.params.clone(),
        );
        self.parameter_observations.invalidate();
        std::rc::Rc::make_mut(&mut self.params)[index] = 1.0;
        self.apply_discrete_event_updates(
            event_time,
            EventObservation::At(event_time),
            EventUpdateRowFilter::Terminal,
            None,
        )
    }

    fn apply_event_time(
        &mut self,
        event_time: f64,
        event: RuntimeEventStop,
        observation: EventObservation,
    ) -> Result<(), MeError> {
        let (event_pre_y, event_pre_p) = self.event_pre_for_update(event_time, event)?;
        self.begin_event_pass(event_pre_y, event_pre_p);
        self.seed_scheduled_root_relation_overrides(event_time, event);
        let application_time =
            event_update_application_time(event_time, self.time, self.state_time_coincidence);
        let row_filter = if self.state_time_coincidence.is_consumed() {
            EventUpdateRowFilter::AfterTick
        } else {
            EventUpdateRowFilter::All
        };
        self.apply_discrete_event_updates(application_time, observation, row_filter, None)
    }

    pub(super) fn event_probe_derivatives(&self) -> Result<Vec<f64>, MeError> {
        let retained = self.solver_y_guess.borrow();
        if let Some(settled) = self.cached_algebraic_solver_y(self.time, &self.states, &self.params)
            && state_values_match(&settled, &retained)
            && let Some(derivatives) = self
                .runtime
                .scalar_execution()?
                .derivatives_after_algebraic_settle(self.time, &settled, &self.params)?
        {
            return Ok(derivatives);
        }
        Ok(event_right_limit_state_derivatives(
            &self.runtime,
            &retained,
            self.time,
            &self.states,
            &self.params,
            self.numerics_settle(),
        )?)
    }

    fn apply_event_right_limit(&mut self, instant: f64, right_time: f64) -> Result<(), MeError> {
        // The probe reads one side of the event: the committed post-event
        // states and parameters, a coherent coordinate.
        let event_time = self.time;
        let probe_derivatives =
            if self.advance_state_to_event_right_limit || self.state_time_coincidence.is_some() {
                Some(self.event_probe_derivatives()?)
            } else {
                None
            };
        if let Some(derivatives) = &probe_derivatives {
            advance_states_to_event_probe(&mut self.states, derivatives, event_time, right_time);
        }
        self.time = right_time;
        let mut iteration_y = self.current_solver_y()?;
        // The right limit observes the same event from its entry: the
        // event-entry discrete values below, and the event-entry states here.
        // Only `reinit` moves a state at an event, so this undoes exactly the
        // event-time pass's reinitializations, and the right limit applies them
        // again from the same inputs (MLS 8.3.6): a reinit runs once per event,
        // whether its edge is first seen at the event time or at the right
        // limit. The entry states advance by the same probe as the post-event
        // ones, so without a reinit both coordinates are unchanged.
        if let Some(event_pre_y) = &self.boundary_event_pre_y {
            let entry_states =
                event_pre_y
                    .get(..self.state_count)
                    .ok_or_else(|| MeError::Contract {
                        reason: "event-entry coordinate is shorter than the state vector".into(),
                    })?;
            self.states.copy_from_slice(entry_states);
            if let Some(derivatives) = &probe_derivatives {
                advance_states_to_event_probe(
                    &mut self.states,
                    derivatives,
                    event_time,
                    right_time,
                );
            }
            iteration_y
                .get_mut(..self.state_count)
                .ok_or_else(|| MeError::Contract {
                    reason: "right-limit coordinate is shorter than the state vector".into(),
                })?
                .copy_from_slice(&self.states);
        }
        let event_pre_y = if let Some(event_pre_y) = self.boundary_event_pre_y.clone() {
            event_pre_y
        } else {
            std::rc::Rc::new(self.current_solver_y()?)
        };
        let event_pre_p = self
            .boundary_event_pre_p
            .clone()
            .unwrap_or_else(|| self.params.clone());
        // The right limit observes the same event: it starts again from the
        // event-entry discrete values, not from the values the event-time
        // probe already updated, so a `when` body runs once per event.
        let terminal = self
            .runtime
            .model()
            .problem
            .solve_layout
            .terminal_event_parameter_index
            .and_then(|index| self.params.get(index).copied().map(|value| (index, value)));
        self.parameter_observations.invalidate();
        self.params.clone_from(&event_pre_p);
        if let Some((index, value)) = terminal
            && let Some(slot) = std::rc::Rc::make_mut(&mut self.params).get_mut(index)
        {
            *slot = value;
        }
        self.pending_event_pre_y = Some(event_pre_y);
        self.pending_event_pre_p = Some(event_pre_p);
        let row_filter = if self.state_time_coincidence.is_some() {
            EventUpdateRowFilter::AfterTick
        } else {
            EventUpdateRowFilter::All
        };
        self.apply_discrete_event_updates(
            right_time,
            EventObservation::At(instant),
            row_filter,
            Some(iteration_y),
        )?;
        self.set_post_event_eval_time(Some(right_time));
        Ok(())
    }
}
