use super::ScalarExecutionView;
use crate::{
    EventActionOutcome, EventPreMode, RuntimeEventStop, RuntimeSolveError,
    commit_pre_params_after_event, initial_runtime_event_stop,
    timeline::bounded_event_right_limit_time,
};

use super::{
    EventUpdateRowFilter, ProjectedEventUpdateInput, SeededConditionMemory,
    support::copy_runtime_values,
};

pub struct ProjectedInitialEventInput<'a> {
    pub y: &'a mut [f64],
    pub p: &'a mut [f64],
    pub t_start: f64,
    pub t_end: f64,
    pub tol: f64,
    pub event_pre_y: &'a [f64],
    pub event_pre_p: &'a [f64],
    pub max_iters: usize,
    pub dynamic_event: Option<RuntimeEventStop>,
}

/// The projection that follows a settled initial event.
pub struct ProjectedPostInitialEventInput<'a> {
    pub y: &'a mut [f64],
    pub p: &'a mut [f64],
    pub t: f64,
    pub tol: f64,
    pub max_iters: usize,
    pub row_filter: EventUpdateRowFilter,
}

pub struct ProjectedInitialEventOutcome {
    pub final_t: f64,
    pub observations: Vec<InitialEventObservation>,
    pub action: EventActionOutcome,
}

pub struct InitialEventObservation {
    pub t: f64,
    pub y: Vec<f64>,
    pub p: Vec<f64>,
}

impl InitialEventObservation {
    fn snapshot(t: f64, y: &[f64], p: &[f64]) -> Self {
        Self {
            t,
            y: y.to_vec(),
            p: p.to_vec(),
        }
    }
}

struct InitialEventUpdate<'a> {
    y: &'a mut [f64],
    p: &'a mut [f64],
    t: f64,
    tol: f64,
    event_pre_y: &'a [f64],
    event_pre_p: &'a [f64],
    max_iters: usize,
    initial_event: Option<RuntimeEventStop>,
}

fn initial_event_right_limit(event: RuntimeEventStop, event_t: f64, horizon_t: f64) -> Option<f64> {
    if !event.observe_right_limit || event.pre_mode != EventPreMode::FollowCurrent {
        return None;
    }
    let right_t = bounded_event_right_limit_time(event_t, horizon_t);
    (right_t > event_t).then_some(right_t)
}

/// `snapshot` with every seeded activation buffer replaced by its seed.
fn seeded_condition_memory_snapshot(
    snapshot: &[f64],
    seeded: &[SeededConditionMemory],
) -> Result<Vec<f64>, RuntimeSolveError> {
    let mut values = copy_runtime_values(snapshot, "seeded condition-memory event-entry snapshot")?;
    for entry in seeded {
        let slot = values.get_mut(entry.index).ok_or_else(|| {
            RuntimeSolveError::solve_ir(format!(
                "seeded condition-memory parameter index {} is out of bounds",
                entry.index
            ))
        })?;
        *slot = entry.value;
    }
    Ok(values)
}

fn trace_values_match(left: &[f64], right: &[f64], tol: f64) -> bool {
    left.len() == right.len()
        && left
            .iter()
            .zip(right)
            .all(|(left, right)| trace_value_matches(*left, *right, tol))
}

fn trace_value_matches(left: f64, right: f64, tol: f64) -> bool {
    if left == right {
        return true;
    }
    if !left.is_finite() || !right.is_finite() {
        return false;
    }
    let scale = 1.0_f64.max(left.abs()).max(right.abs());
    (left - right).abs() <= tol.max(1.0e-12) * scale
}

impl ScalarExecutionView<'_> {
    /// Whether `p` holds `initial()` true.
    pub(super) fn initial_event_flag(&self, p: &[f64]) -> bool {
        self.model
            .problem
            .solve_layout
            .initial_event_parameter_index
            .and_then(|index| p.get(index))
            .is_some_and(|value| *value > 0.5)
    }

    pub fn apply_projected_post_initial_event_update<P>(
        &self,
        input: ProjectedPostInitialEventInput<'_>,
        project_algebraics: P,
    ) -> Result<EventActionOutcome, RuntimeSolveError>
    where
        P: FnMut(&mut [f64], &mut [f64]) -> Result<bool, RuntimeSolveError>,
    {
        let ProjectedPostInitialEventInput {
            y,
            p,
            t,
            tol,
            max_iters,
            row_filter,
        } = input;
        let event_pre_y = copy_runtime_values(y, "post-initial event pre y snapshot")?;
        let event_pre_p = copy_runtime_values(p, "post-initial event pre p snapshot")?;
        self.apply_projected_event_update(
            ProjectedEventUpdateInput {
                y,
                p,
                t,
                tol,
                event_pre_y: &event_pre_y,
                event_pre_p: &event_pre_p,
                max_iters,
                row_filter,
                root_relation_overrides: &mut Vec::new(),
            },
            project_algebraics,
        )
    }

    /// The values the initialization projection last read, kept only when its
    /// plan holds discretes.
    ///
    /// MLS §8.6: the initial equations hold together with the equations of a
    /// `when initial()`. The projection before the initial event boundary held
    /// every discrete its rows read at the value it had then; a `when` body
    /// that runs at the boundary, while `initial()` is true, may set one
    /// (`u0 = level`).
    fn initialization_projection_inputs(
        &self,
        p: &[f64],
    ) -> Result<Option<Vec<f64>>, RuntimeSolveError> {
        let holds_discretes = self
            .model
            .problem
            .initialization
            .projection_plan()
            .iterates_discretes;
        holds_discretes
            .then(|| copy_runtime_values(p, "initialization projection inputs"))
            .transpose()
    }

    /// Project the initialization unknowns again when the values they were
    /// last projected from moved while `initial()` is true, so that a
    /// `fixed = false` parameter or a free state an initial equation defines
    /// from such a discrete (`p0 = u0 + ..`) follows it. Returns whether the
    /// projection changed a value.
    fn reproject_after_an_initial_when(
        &self,
        projected_from: &mut Option<Vec<f64>>,
        y: &mut [f64],
        p: &mut [f64],
        t: f64,
        tol: f64,
        max_iters: usize,
    ) -> Result<bool, RuntimeSolveError> {
        let Some(from) = projected_from.as_mut() else {
            return Ok(false);
        };
        if !self.initial_event_flag(p) || !crate::runtime_values_changed(from, p, tol) {
            return Ok(false);
        }
        super::repeated_start::record(&self.model.problem.layout, from, p, tol);
        let before_y = copy_runtime_values(y, "initialization projection y")?;
        from.copy_from_slice(p);
        self.project_initial_variables(y, p, t, tol, max_iters)?;
        let reprojected = crate::runtime_values_changed(&before_y, y, tol)
            || crate::runtime_values_changed(from, p, tol);
        from.copy_from_slice(p);
        Ok(reprojected)
    }

    pub fn apply_projected_initial_event_boundary<P>(
        &self,
        input: ProjectedInitialEventInput<'_>,
        mut project_algebraics: P,
    ) -> Result<ProjectedInitialEventOutcome, RuntimeSolveError>
    where
        P: FnMut(&mut [f64], &mut [f64], f64) -> Result<bool, RuntimeSolveError>,
    {
        let ProjectedInitialEventInput {
            y,
            p,
            t_start,
            t_end,
            tol,
            event_pre_y,
            event_pre_p,
            max_iters,
            dynamic_event,
        } = input;
        // Every backend reaches the first event instant through this boundary,
        // so the MLS §8.3.5.1 activation buffers are seeded here and only here:
        // a solver path that seeded them itself would decide by accident which
        // already-true `when` bodies run at `t_start`.
        let seeded = self.seed_condition_memory_for_initialization(y, p, t_start, tol)?;
        let seeded_event_pre_p;
        let event_pre_p: &[f64] = if seeded.is_empty() {
            event_pre_p
        } else {
            // The caller's event-entry snapshot may predate the settle that gave
            // the seed its values (the rk-like session captures it first). An
            // event action reads its activation buffer from that snapshot, so
            // carry the seed into it rather than letting the two disagree.
            seeded_event_pre_p = seeded_condition_memory_snapshot(event_pre_p, &seeded)?;
            &seeded_event_pre_p
        };
        let initial_event = initial_runtime_event_stop(&self.model.problem, t_start, dynamic_event);
        // MLS §3.7.2: `delay(u, d) = u(time.start)` up to `time.start + d`, so
        // while the initialization problem settles a delay follows its source,
        // and a discrete row reading the delay reads that settled value. Once
        // the start point is committed below, the same refresh reads the
        // committed history, so the first event iteration of the transient
        // analysis sees the initialization value.
        let mut projected_from = self.initialization_projection_inputs(p)?;
        let mut project_algebraics = |y: &mut [f64], p: &mut [f64], t: f64| {
            let reprojected =
                self.reproject_after_an_initial_when(&mut projected_from, y, p, t, tol, max_iters)?;
            let projected = project_algebraics(y, p, t)?;
            Ok(self.refresh_initial_delay_identity(t, y, p, tol)? | projected | reprojected)
        };
        // Modelica assertions and termination equations are active during
        // initialization even when no clock, relation, or scheduled event
        // happens at `t_start`. The event inventory controls which discrete
        // updates activate, never whether the checked action tuple is
        // evaluated. Making this unconditional removes the historical
        // backend-profile choice that could erase a constant-false assertion.
        let action = self.apply_initial_event_update(
            InitialEventUpdate {
                y,
                p,
                t: t_start,
                tol,
                event_pre_y,
                event_pre_p,
                max_iters,
                initial_event,
            },
            &mut project_algebraics,
        )?;
        if action != EventActionOutcome::Continue {
            return Ok(ProjectedInitialEventOutcome {
                final_t: t_start,
                observations: Vec::new(),
                action,
            });
        }
        // The initialization problem is solved here (MLS §8.6), and its
        // solution is `u(time.start)` for every `delay(u, d)` (MLS §3.7.2).
        // The event iteration that follows belongs to the transient analysis,
        // so a source change there is an event jump at `t_start` that the
        // delay transports to `t_start + d`; commit the start point first.
        self.commit_delay_history(t_start, y, p)?;
        let mut observations = Vec::new();
        if initial_event.is_some() {
            observations.push(InitialEventObservation::snapshot(t_start, y, p));
        }
        self.set_initial_event_flag(p, false);
        let Some(event) = initial_event else {
            return self.finish_unscheduled_initial_phase(
                ProjectedPostInitialEventInput {
                    y,
                    p,
                    t: t_start,
                    tol,
                    max_iters,
                    row_filter: EventUpdateRowFilter::All,
                },
                |y, p| project_algebraics(y, p, t_start),
            );
        };
        let right_t = initial_event_right_limit(event, t_start, t_end);
        // `pre(v)` remains frozen at its initialization value throughout the
        // initial event iteration. The post-event projection is the first
        // right-limit evaluation, so advance every lowered pre slot from the
        // converged current value before evaluating that limit. Keeping this
        // transition here makes the ordering identical for every backend.
        commit_pre_params_after_event(&self.model, y, p, tol);
        let post_t = right_t.unwrap_or(t_start);
        // The initial event settles at `t_start`. When `post_t` is still that
        // instant the projection is part of the same event, so rows that follow
        // current values are refreshed against the cleared `initial()` flag.
        // A synthetic right limit is a strictly later time and therefore not an
        // event instant: MLS Appendix B holds every discrete value there, and
        // only the continuous projection may move.
        let post_row_filter = if right_t.is_some() {
            EventUpdateRowFilter::Hold
        } else if event.pre_mode == EventPreMode::EventEntry {
            // A phase-zero periodic schedule ticks at the simulation start,
            // after initialization has settled. MLS §16.5.1 allows a held
            // clock value to activate an unclocked when at this instant, so
            // the tick needs the complete SOLVE-C22 event pass. Pre-read mode
            // does not determine activation; the checked guards do.
            EventUpdateRowFilter::All
        } else {
            EventUpdateRowFilter::FollowCurrentOnly
        };
        let post_action = self.apply_projected_post_initial_event_update(
            ProjectedPostInitialEventInput {
                y,
                p,
                t: post_t,
                tol,
                max_iters,
                row_filter: post_row_filter,
            },
            |y, p| project_algebraics(y, p, post_t),
        )?;
        // The phase-zero clock pass above is the final superdense value of the
        // initial event. Its settled values become `previous()`/`pre()` for
        // the first later event, just like every other completed event.
        commit_pre_params_after_event(&self.model, y, p, tol);
        let post_observation = InitialEventObservation::snapshot(post_t, y, p);
        if !self.initial_event_observations_match_trace(&observations[0], &post_observation, tol)? {
            // This can be a synthetic right-limit point or the second
            // superdense value at `t_start` after `initial()` is cleared. The
            // recorder replaces equal-time points with the latter value.
            observations.push(post_observation);
        }
        Ok(ProjectedInitialEventOutcome {
            final_t: post_t,
            observations,
            action: post_action,
        })
    }

    fn finish_unscheduled_initial_phase<P>(
        &self,
        input: ProjectedPostInitialEventInput<'_>,
        project_algebraics: P,
    ) -> Result<ProjectedInitialEventOutcome, RuntimeSolveError>
    where
        P: FnMut(&mut [f64], &mut [f64]) -> Result<bool, RuntimeSolveError>,
    {
        commit_pre_params_after_event(&self.model, input.y, input.p, input.tol);
        let action = self.apply_projected_post_initial_event_update(
            ProjectedPostInitialEventInput {
                y: &mut *input.y,
                p: &mut *input.p,
                ..input
            },
            project_algebraics,
        )?;
        commit_pre_params_after_event(&self.model, input.y, input.p, input.tol);
        Ok(ProjectedInitialEventOutcome {
            final_t: input.t,
            observations: Vec::new(),
            action,
        })
    }

    fn initial_event_observations_match_trace(
        &self,
        left: &InitialEventObservation,
        right: &InitialEventObservation,
        tol: f64,
    ) -> Result<bool, RuntimeSolveError> {
        let left_values = self.visible_values(&left.y, &left.p, left.t)?;
        let right_values = self.visible_values(&right.y, &right.p, right.t)?;
        Ok(trace_values_match(&left_values, &right_values, tol))
    }

    fn apply_initial_event_update<P>(
        &self,
        input: InitialEventUpdate<'_>,
        project_algebraics: &mut P,
    ) -> Result<EventActionOutcome, RuntimeSolveError>
    where
        P: FnMut(&mut [f64], &mut [f64], f64) -> Result<bool, RuntimeSolveError>,
    {
        let InitialEventUpdate {
            y,
            p,
            t,
            tol,
            event_pre_y,
            event_pre_p,
            max_iters,
            initial_event,
        } = input;
        if let Some(event) = initial_event {
            let row_filter = if event.pre_mode == EventPreMode::EventEntry {
                // A periodic clock at t_start is the first superdense event
                // after initialization. Settle initialization rows now; the
                // EventEntry rows execute exactly once after initial() clears.
                EventUpdateRowFilter::UnownedOnly
            } else {
                EventUpdateRowFilter::All
            };
            return self.apply_projected_event_update(
                ProjectedEventUpdateInput {
                    y,
                    p,
                    t,
                    tol,
                    event_pre_y,
                    event_pre_p,
                    max_iters,
                    row_filter,
                    root_relation_overrides: &mut Vec::new(),
                },
                |y, p| project_algebraics(y, p, t),
            );
        }
        let event_pre_y = copy_runtime_values(y, "initial event pre y snapshot")?;
        let event_pre_p = copy_runtime_values(p, "initial event pre p snapshot")?;
        self.apply_projected_event_update(
            ProjectedEventUpdateInput {
                y,
                p,
                t,
                tol,
                event_pre_y: &event_pre_y,
                event_pre_p: &event_pre_p,
                max_iters,
                row_filter: EventUpdateRowFilter::All,
                root_relation_overrides: &mut Vec::new(),
            },
            |y, p| project_algebraics(y, p, t),
        )
    }
}
