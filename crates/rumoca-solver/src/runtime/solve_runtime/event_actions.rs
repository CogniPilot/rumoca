//! Actions at a settled event, with the history of the passes that activated them.

use super::*;
use crate::runtime::execution_inputs::{ExecutionInputs, Extent};

/// An instant with a right limit is one event (ME-EVENT-009). The first
/// solve supplies the probe state. Only the last solve publishes messages.
#[derive(Clone, Copy)]
pub(crate) enum EventObservation {
    Probe(f64),
    At(f64),
}

impl EventObservation {
    pub(crate) fn instant(self) -> f64 {
        match self {
            Self::Probe(t) | Self::At(t) => t,
        }
    }
}

fn pass_message(action: &solve::SolveEventAction) -> bool {
    action.kind.publishes_output() && action.clock_owner.is_none()
}

#[derive(Clone)]
pub(super) struct PassMessages {
    selection: ActionSelection,
    inputs: Option<(ExecutionInputs, Extent)>,
}

pub(super) fn pass_messages(
    model: &solve::SolveModel,
    conditions: &PreparedScalarProgramBlock,
) -> Result<PassMessages, EvalSolveError> {
    let actions = &model.problem.events.actions;
    let rows = actions
        .iter()
        .enumerate()
        .filter_map(|(row, action)| pass_message(action).then_some(row))
        .collect();
    let selection =
        ActionSelection::new(conditions, rows).map_err(|error| EvalSolveError::Scalarization {
            message: error.to_string(),
            span: None,
        })?;
    let inputs = message_inputs(conditions, actions, selection.rows());
    Ok(PassMessages { selection, inputs })
}

/// The original programs give the complete reads of every condition,
/// conversion and format field. An unproven set needs the full coordinate.
fn message_inputs(
    conditions: &PreparedScalarProgramBlock,
    actions: &[solve::SolveEventAction],
    rows: &[usize],
) -> Option<(ExecutionInputs, Extent)> {
    let mut programs = Vec::new();
    for &row in rows {
        let action = &actions[row];
        let (guard, _) = conditions.row_output_position(row)?;
        programs.push((conditions.block().program(guard)?, action.span));
        if let solve::SolveEventActionKind::Matrix(output) = &action.kind {
            programs.push((output.program().program(0)?, action.span));
        }
        programs.extend(
            action
                .message
                .parts
                .iter()
                .flat_map(compiled_messages::part_programs)
                .map(|(_, program)| (program, action.span)),
        );
    }
    let mut extent = Extent::default();
    let inputs = ExecutionInputs::for_programs(programs, &[], &mut extent)?;
    Some((inputs, extent))
}

/// The first pass supplies the private evaluation buffers. Later passes
/// retain only the slots needed to replay their selected programs there.
struct MessageHistory {
    y: Vec<f64>,
    p: Vec<f64>,
    later: Vec<Vec<f64>>,
}

impl PassMessages {
    fn save(&self, point: RowEvalPoint<'_>) -> Result<Vec<f64>, RuntimeSolveError> {
        if let Some((inputs, extent)) = &self.inputs {
            if !extent.fits(point.y, point.p) {
                return Err(RuntimeSolveError::solve_ir(
                    "event message inputs exceed the pass coordinate",
                ));
            }
            let mut saved = zero_runtime_values(extent.packed, "event message inputs")?;
            inputs.update((point.y, point.p, point.t), point.t.to_bits(), &mut saved);
            return Ok(saved);
        }
        let mut saved = zero_runtime_values(
            point.y.len().saturating_add(point.p.len()),
            "event message coordinate",
        )?;
        let (y, p) = saved.split_at_mut(point.y.len());
        y.copy_from_slice(point.y);
        p.copy_from_slice(point.p);
        Ok(saved)
    }

    fn restore(&self, y: &mut [f64], p: &mut [f64], saved: &[f64]) {
        if let Some((inputs, _)) = &self.inputs {
            inputs.restore(y, p, saved);
        } else {
            let (saved_y, saved_p) = saved.split_at(y.len());
            y.copy_from_slice(saved_y);
            p.copy_from_slice(saved_p);
        }
    }
}

/// Neither guards nor messages are evaluated during event iteration.
/// Clocked calls already have their own tick history.
pub(super) struct EventMessages {
    observation: EventObservation,
    history: Option<MessageHistory>,
}

impl EventMessages {
    pub(super) fn new(observation: EventObservation) -> Self {
        Self {
            observation,
            history: None,
        }
    }

    pub(super) fn retain_pass(
        &mut self,
        runtime: &ScalarExecutionView<'_>,
        point: RowEvalPoint<'_>,
        entry: &[f64],
        filter: EventUpdateRowFilter,
    ) -> Result<(), RuntimeSolveError> {
        let plan = &runtime.scalar.pass_messages;
        if plan.selection.rows().is_empty() {
            return Ok(());
        }
        if let Some(history) = &mut self.history {
            history.later.push(plan.save(point)?);
            return Ok(());
        }
        // Pulse memories follow their clock within the pass. The first
        // edge still sees their value on entry. Later passes see the pulse
        // already held, with ordinary buffers advanced between passes.
        let tick = filter.accepts(crate::EventPreMode::EventEntry, true);
        let params = event_action_params(&runtime.model, point.p, entry, tick.then_some(point.t))?;
        self.history = Some(MessageHistory {
            y: copy_runtime_values(point.y, "event message solver coordinate")?,
            p: match params {
                std::borrow::Cow::Borrowed(p) => {
                    copy_runtime_values(p, "event message parameters")?
                }
                std::borrow::Cow::Owned(p) => p,
            },
            later: Vec::new(),
        });
        Ok(())
    }

    fn uses_settled_point(&self, action: &solve::SolveEventAction) -> bool {
        self.history.is_none() || !pass_message(action)
    }
}

impl ScalarExecutionView<'_> {
    fn publish_messages(
        &self,
        messages: &mut EventMessages,
        settled: RowEvalPoint<'_>,
        values: &mut [f64],
        terminating: bool,
    ) -> Result<(), RuntimeSolveError> {
        let history = messages.history.take();
        if !terminating && matches!(messages.observation, EventObservation::Probe(_)) {
            return Ok(());
        }
        let instant = messages.observation.instant();
        let Some(MessageHistory {
            mut y,
            mut p,
            later,
        }) = history
        else {
            return self.report_model_messages(values, settled, settled, instant);
        };
        let plan = &self.scalar.pass_messages;
        let report = |y: &[f64], p: &[f64], values: &mut [f64]| {
            let point = RowEvalPoint { y, p, t: settled.t };
            self.eval_action_selection(&plan.selection, point, values, self.row_eval_context())?;
            self.report_model_messages(values, settled, point, instant)
        };
        // Clocked calls share source order with the first pass. A later
        // pass at the same instant cannot supply a second tick.
        report(&y, &p, values)?;
        for saved in later {
            plan.restore(&mut y, &mut p, &saved);
            values.fill(0.0);
            report(&y, &p, values)?;
        }
        Ok(())
    }

    /// Every event action's condition at one point, before any action runs or
    /// reports: the values, the parameter view they were read with, and the
    /// event observations that view used.
    fn event_action_values<'v>(
        &'v self,
        y: &[f64],
        p: &'v [f64],
        event_pre_p: &[f64],
        t: f64,
        row_filter: EventUpdateRowFilter,
        selected: &dyn Fn(usize) -> bool,
    ) -> Result<EventActionValues<'v>, RuntimeSolveError> {
        let events = &self.model.problem.events;
        // A clock ticks in the passes that run its rows: a pass settling only
        // unowned rows (the initialization instant before a phase-zero tick,
        // a coincident root's right limit) or a held right limit reads every
        // clock lane, owner and `when` leaf alike, as not ticking.
        let clocks_tick = row_filter.accepts(crate::EventPreMode::EventEntry, true);
        let action_p = event_action_params(&self.model, p, event_pre_p, clocks_tick.then_some(t))?;
        let mut values = vec![0.0; events.actions.len()];
        let observations = self.event_observations();
        let context = RowEvalContext {
            event_observations: Some(&observations),
            ..self.row_eval_context()
        };
        let mut actions = self.scalar.active_actions.borrow_mut();
        actions.pending.clear();
        for (row, action) in events.actions.iter().enumerate() {
            if self.scalar.event_transaction_coverage.event_actions[row] || !selected(row) {
                continue;
            }
            let active = match action.clock_owner {
                Some(owner) => {
                    clocks_tick && self.periodic_clock_active(owner, t, "event action")?
                }
                None => true,
            };
            if active {
                actions.pending.push(row);
            }
        }
        self.eval_action_selection(
            actions.select(&self.scalar.event_action_conditions)?,
            RowEvalPoint { y, p: &action_p, t },
            &mut values,
            context,
        )?;
        self.project_event_transaction_action_values(t, row_filter, &mut values)?;
        Ok(EventActionValues {
            values,
            action_p,
            observations,
        })
    }

    /// The message of the first error-level assertion broken at `(y, p, t)`
    /// among those that read no solver coordinate outside `reads`, read
    /// without running or reporting any action.
    ///
    /// A solve that stops leaves every coordinate it did not reach at its
    /// seed. An assertion confined to the coordinates of the row the solve
    /// stopped on reads exactly the values that row was evaluated with, so
    /// its verdict belongs to that point; any other assertion could be
    /// reading a seed, and is not asked.
    pub(crate) fn assertion_broken_within(
        &self,
        reads: &[std::ops::Range<usize>],
        (y, p, t): (&[f64], &[f64], f64),
    ) -> Result<Option<String>, RuntimeSolveError> {
        let actions = &self.model.problem.events.actions;
        let conditions = &self.scalar.event_action_conditions;
        let confined = |action: usize| {
            matches!(actions[action].kind, solve::SolveEventActionKind::Assert)
                && actions[action].clock_owner.is_none()
                && conditions
                    .block()
                    .output_position(action)
                    .and_then(|(program, _)| conditions.program_y_input_ranges(program))
                    .is_some_and(|ranges| ranges_within(&ranges, reads))
        };
        let EventActionValues {
            values,
            action_p,
            observations,
        } = self.event_action_values(y, p, p, t, EventUpdateRowFilter::UnownedOnly, &confined)?;
        let context = RowEvalContext {
            event_observations: Some(&observations),
            ..self.row_eval_context()
        };
        for (action, value) in values.iter().enumerate() {
            if *value > 0.5 && confined(action) {
                return self
                    .event_action_message(
                        &actions[action],
                        RowEvalPoint { y, p: &action_p, t },
                        context,
                    )
                    .map(Some);
            }
        }
        Ok(None)
    }

    pub fn eval_event_actions(
        &self,
        y: &[f64],
        p: &[f64],
        event_pre_p: &[f64],
        t: f64,
        row_filter: EventUpdateRowFilter,
    ) -> Result<EventActionOutcome, RuntimeSolveError> {
        self.settled_actions(
            RowEvalPoint { y, p, t },
            event_pre_p,
            row_filter,
            &mut EventMessages::new(EventObservation::At(t)),
        )
    }

    pub(super) fn settled_actions(
        &self,
        RowEvalPoint { y, p, t }: RowEvalPoint<'_>,
        event_pre_p: &[f64],
        row_filter: EventUpdateRowFilter,
        messages: &mut EventMessages,
    ) -> Result<EventActionOutcome, RuntimeSolveError> {
        let events = &self.model.problem.events;
        let EventActionValues {
            mut values,
            action_p,
            observations,
        } = self.event_action_values(y, p, event_pre_p, t, row_filter, &|row| {
            messages.uses_settled_point(&events.actions[row])
        })?;
        let context = RowEvalContext {
            event_observations: Some(&observations),
            ..self.row_eval_context()
        };
        let mut request = solve_eval::EventActionRequest::Continue;
        for (value, action) in values.iter().zip(&events.actions) {
            if *value <= 0.5 {
                continue;
            }
            match action.kind {
                solve::SolveEventActionKind::Assert => {
                    request = solve_eval::EventActionRequest::AssertionFailed {
                        message: self.event_action_message(
                            action,
                            RowEvalPoint { y, p: &action_p, t },
                            context,
                        )?,
                    };
                    break;
                }
                solve::SolveEventActionKind::Terminate => {
                    request = solve_eval::EventActionRequest::Terminate {
                        message: self.event_action_message(
                            action,
                            RowEvalPoint { y, p: &action_p, t },
                            context,
                        )?,
                    };
                    break;
                }
                solve::SolveEventActionKind::Warning
                | solve::SolveEventActionKind::Print
                | solve::SolveEventActionKind::Matrix(_) => {}
            }
        }
        if !matches!(
            request,
            solve_eval::EventActionRequest::AssertionFailed { .. }
        ) {
            self.report_violated_warnings(&values, y, &action_p, t, context)?;
            self.publish_messages(
                messages,
                RowEvalPoint { y, p: &action_p, t },
                &mut values,
                matches!(request, solve_eval::EventActionRequest::Terminate { .. }),
            )?;
        }
        match request {
            solve_eval::EventActionRequest::Continue => Ok(EventActionOutcome::Continue),
            solve_eval::EventActionRequest::AssertionFailed { message } => {
                Ok(EventActionOutcome::AssertionFailed { time: t, message })
            }
            solve_eval::EventActionRequest::Terminate { message } => {
                Ok(EventActionOutcome::Terminated { time: t, message })
            }
        }
    }
}

/// Every event action's condition at one point, with the parameter view and
/// event observations they were read with.
struct EventActionValues<'v> {
    values: Vec<f64>,
    action_p: std::borrow::Cow<'v, [f64]>,
    observations: solve_eval::CheckedEventObservationContext<'v>,
}

/// Whether every interval of `ranges` lies inside one interval of `reads`,
/// both sorted and merged as `row_y_input_ranges` returns them.
fn ranges_within(ranges: &[std::ops::Range<usize>], reads: &[std::ops::Range<usize>]) -> bool {
    ranges.iter().all(|range| {
        reads
            .iter()
            .any(|read| read.start <= range.start && range.end <= read.end)
    })
}
