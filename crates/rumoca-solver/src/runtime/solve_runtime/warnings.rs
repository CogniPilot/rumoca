//! Reports of violated warning-level assertions (MLS §8.3.7, SPEC_0008
//! `WX001`).
//!
//! "If the level is AssertionLevel.warning, the current evaluation is not
//! aborted" and "the assert(..) statement shall have no influence on the
//! behavior of the model". A warning action therefore owns no root, never
//! fails an event iteration, and is never evaluated at a trial point of the
//! integrator: it is observed only where the run already stands on an
//! accepted coordinate, at each settled event and at each recorded output
//! point. Each warning site reports once, at the first time it is observed
//! violated; later violations of the same site are not repeated.
//!
//! A model message (`Modelica.Utilities.Streams.print` to the terminal,
//! SPEC_0008 `WX002`) is reported through the same log at every settled
//! event that activates it.

use super::*;
use crate::{MODEL_MESSAGE_CODE, SimDiagnostic, WARNING_ASSERTION_CODE};

/// Which unclocked error-level assertions one observation checks.
#[derive(Clone, Copy, PartialEq, Eq)]
enum AssertionScope {
    /// None: a warning-only observation.
    None,
    /// Every one: a recorded output point.
    OutputPoint,
    /// Those whose condition may change between events: an accepted step.
    AcceptedStep,
}

/// The warning sites reported so far and their diagnostics, in order.
#[derive(Clone, Default)]
pub(super) struct WarningLog {
    reported: BTreeSet<usize>,
    diagnostics: Vec<SimDiagnostic>,
}

impl WarningLog {
    pub(super) fn diagnostics(&self) -> Vec<SimDiagnostic> {
        self.diagnostics.clone()
    }

    pub(super) fn diagnostics_since(&self, first: usize) -> (Vec<SimDiagnostic>, usize) {
        let count = self.diagnostics.len();
        (self.diagnostics[first.min(count)..].to_vec(), count)
    }
}

impl ScalarExecutionView<'_> {
    /// Report every violated, not yet reported warning action among
    /// `values`, the evaluated action conditions at `(y, p, t)`.
    pub(super) fn report_violated_warnings(
        &self,
        values: &[f64],
        y: &[f64],
        p: &[f64],
        t: f64,
        context: RowEvalContext<'_>,
    ) -> Result<(), RuntimeSolveError> {
        let actions = &self.model.problem.events.actions;
        let mut pending = Vec::new();
        let log = self.warning_log.borrow();
        for (row, (action, value)) in actions.iter().zip(values).enumerate() {
            if action.kind != solve::SolveEventActionKind::Warning
                || *value <= 0.5
                || log.reported.contains(&row)
            {
                continue;
            }
            let message = self.event_action_message(action, RowEvalPoint { y, p, t }, context)?;
            pending.push((
                row,
                SimDiagnostic {
                    code: WARNING_ASSERTION_CODE,
                    time: t,
                    message,
                    span: action.span,
                    origin: action.origin.clone(),
                },
            ));
        }
        drop(log);
        let mut log = self.warning_log.borrow_mut();
        for (row, diagnostic) in pending {
            log.reported.insert(row);
            log.diagnostics.push(diagnostic);
        }
        Ok(())
    }

    /// Report the message of every model-message action whose condition is
    /// true among `values`, at one settled event. Unlike a warning, a
    /// message is reported at every activation (MLS 3.7 §12.9: each call of
    /// `ModelicaInternal_print` writes a line).
    pub(super) fn report_model_messages(
        &self,
        values: &[f64],
        y: &[f64],
        p: &[f64],
        t: f64,
    ) -> Result<(), RuntimeSolveError> {
        let actions = &self.model.problem.events.actions;
        let mut log = self.warning_log.borrow_mut();
        for (action, value) in actions.iter().zip(values) {
            if action.kind != solve::SolveEventActionKind::Print || *value <= 0.5 {
                continue;
            }
            let message = self.event_action_message(
                action,
                RowEvalPoint { y, p, t },
                self.row_eval_context(),
            )?;
            log.diagnostics.push(SimDiagnostic {
                code: MODEL_MESSAGE_CODE,
                time: t,
                message,
                span: action.span,
                origin: action.origin.clone(),
            });
        }
        Ok(())
    }

    /// Observe the unclocked warning actions at one accepted output point.
    ///
    /// Only sites not yet reported are evaluated. Clock-owned warnings are
    /// observed at their clock ticks, which are events.
    pub fn observe_warnings(&self, y: &[f64], p: &[f64], t: f64) -> Result<(), RuntimeSolveError> {
        self.observe_unclocked_actions(y, p, t, true, AssertionScope::None, None)
            .map(|_| ())
    }

    /// Observe the unclocked warning and error-level assertions at one
    /// accepted output point.
    ///
    /// An assert "is an equation" that holds "during continuous integration
    /// and at event instants" (MLS §8.3.7, §8.4). A relation outside
    /// `noEvent` keeps its value from the last event between events and owns
    /// a root, so its violation is found at the crossing. A relation inside
    /// `noEvent` is taken literally and owns no root (MLS §8.5), so an
    /// error-level assert whose condition changes there is checked here and
    /// at each accepted integrator step (`check_error_assertions`); its
    /// violation aborts the run as it would at an event.
    pub(super) fn observe_assertions(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        owned_checks: Option<OwnedParameterChecks<'_>>,
    ) -> Result<EventActionOutcome, RuntimeSolveError> {
        self.observe_unclocked_actions(y, p, t, true, AssertionScope::OutputPoint, owned_checks)
    }

    /// Check, at one accepted integrator step, the unclocked error-level
    /// assertions whose condition may change between events, without
    /// reporting warnings, which stay with the output points.
    ///
    /// A condition that reads only parameters and constants cannot change
    /// between events (`accepted_step_assertions`), so the accepted step
    /// cannot find a violation the output points and events do not.
    pub fn check_error_assertions(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
    ) -> Result<EventActionOutcome, RuntimeSolveError> {
        self.observe_unclocked_actions(y, p, t, false, AssertionScope::AcceptedStep, None)
    }

    /// Whether an accepted step has an unclocked error-level assertion to
    /// check, so a step can skip observing its coordinate when none is.
    pub fn has_unclocked_error_assertions(&self) -> bool {
        self.model
            .problem
            .events
            .actions
            .iter()
            .enumerate()
            .any(|(row, action)| self.accepted_step_assertion(row, action))
    }

    fn accepted_step_assertion(&self, row: usize, action: &solve::SolveEventAction) -> bool {
        self.unclocked_action(row, action, solve::SolveEventActionKind::Assert)
            && self
                .scalar
                .accepted_step_assertions
                .get(row)
                .copied()
                .unwrap_or(true)
    }

    fn unclocked_action(
        &self,
        row: usize,
        action: &solve::SolveEventAction,
        kind: solve::SolveEventActionKind,
    ) -> bool {
        action.kind == kind
            && action.clock_owner.is_none()
            && !self.scalar.event_transaction_coverage.event_actions[row]
    }

    fn observed_assertion(
        &self,
        row: usize,
        action: &solve::SolveEventAction,
        scope: AssertionScope,
    ) -> bool {
        match scope {
            AssertionScope::None => false,
            AssertionScope::OutputPoint => {
                self.unclocked_action(row, action, solve::SolveEventActionKind::Assert)
            }
            AssertionScope::AcceptedStep => self.accepted_step_assertion(row, action),
        }
    }

    fn observe_unclocked_actions(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        warnings: bool,
        errors: AssertionScope,
        owned_checks: Option<OwnedParameterChecks<'_>>,
    ) -> Result<EventActionOutcome, RuntimeSolveError> {
        let events = &self.model.problem.events;
        let rows = {
            let log = self.warning_log.borrow();
            events
                .actions
                .iter()
                .enumerate()
                .filter(|(row, action)| {
                    (warnings
                        && self.unclocked_action(
                            *row,
                            action,
                            solve::SolveEventActionKind::Warning,
                        )
                        && !log.reported.contains(row))
                        || self.observed_assertion(*row, action, errors)
                })
                .map(|(row, _)| row)
                .collect::<Vec<_>>()
        };
        if rows.is_empty() {
            return Ok(EventActionOutcome::Continue);
        }
        let mut action_p = copy_runtime_values(p, "warning observation parameters")?;
        write_clock_activation_params(&self.model, &mut action_p, t);
        let mut values = vec![0.0; events.actions.len()];
        let observations = self.event_observations();
        let context = RowEvalContext {
            event_observations: Some(&observations),
            ..self.row_eval_context()
        };
        self.eval_selected_outputs_with_context(
            SpecializedRows {
                block: &self.scalar.event_action_conditions,
                cache: &self.scalar.compiled_event_action_rows,
                failed: &self.scalar.failed_event_action_rows,
            },
            &rows,
            RowEvalPoint { y, p: &action_p, t },
            &mut values,
            context,
            owned_checks,
        )?;
        for &row in &rows {
            let action = &events.actions[row];
            if action.kind == solve::SolveEventActionKind::Assert && values[row] > 0.5 {
                let message = self.event_action_message(
                    action,
                    RowEvalPoint { y, p: &action_p, t },
                    context,
                )?;
                return Ok(EventActionOutcome::AssertionFailed { time: t, message });
            }
        }
        self.report_violated_warnings(&values, y, &action_p, t, context)?;
        Ok(EventActionOutcome::Continue)
    }
}
