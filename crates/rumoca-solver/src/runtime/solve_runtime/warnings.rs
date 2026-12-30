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
//! event that activates it. Matrix outputs use the same accepted observations
//! and retain only the latest value under each simulation-local label.

use std::borrow::Cow;

use super::*;
use crate::{
    MODEL_MESSAGE_CODE, SimDiagnostic, WARNING_ASSERTION_CODE,
    runtime::solve_events::event_clock_parameters,
};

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

/// Report a warning once per site, messages in order, and the latest matrix per label.
#[derive(Clone, Default)]
pub(super) struct EventReports {
    reported: BTreeSet<usize>,
    diagnostics: Vec<SimDiagnostic>,
    pub(super) matrices: crate::SimMatrixOutputs,
    /// The actions each kind of observation evaluates, formed for the
    /// current `reported` set.
    observed: Vec<((bool, AssertionScope), Rc<ActionSelection>)>,
}

impl EventReports {
    /// Record the first violation of warning site `row`. The observed
    /// actions no longer evaluate it, so every kind is formed again.
    fn report(&mut self, row: usize, diagnostic: SimDiagnostic) {
        self.reported.insert(row);
        self.diagnostics.push(diagnostic);
        self.observed.clear();
    }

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
        let log = self.event_reports.borrow();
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
        let mut log = self.event_reports.borrow_mut();
        for (row, diagnostic) in pending {
            log.report(row, diagnostic);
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
        settled: RowEvalPoint<'_>,
        pass: RowEvalPoint<'_>,
        instant: f64,
    ) -> Result<(), RuntimeSolveError> {
        let actions = &self.model.problem.events.actions;
        let mut log = self.event_reports.borrow_mut();
        for (row, (action, value)) in actions.iter().zip(values).enumerate() {
            if !action.kind.publishes_output() || *value <= 0.5 {
                continue;
            }
            let point = if action.clock_owner.is_some() {
                settled
            } else {
                pass
            };
            if let solve::SolveEventActionKind::Matrix(output) = &action.kind {
                let matrix = self.evaluate_matrix(row, output, point, instant)?;
                log.matrices.insert(output.label().to_owned(), matrix);
            }
            if action.message.parts.is_empty()
                && matches!(action.kind, solve::SolveEventActionKind::Matrix(_))
            {
                continue;
            }
            let message = self.event_action_message(action, point, self.row_eval_context())?;
            log.diagnostics.push(SimDiagnostic {
                code: MODEL_MESSAGE_CODE,
                time: instant,
                message,
                span: action.span,
                origin: action.origin.clone(),
            });
        }
        Ok(())
    }

    fn evaluate_matrix(
        &self,
        row: usize,
        output: &solve::SolveMatrixOutput,
        point: RowEvalPoint<'_>,
        time: f64,
    ) -> Result<crate::SimMatrixOutput, RuntimeSolveError> {
        let program = output.program();
        let mut values = zero_runtime_values(program.output_count(), "event matrix output")?;
        match &self.scalar.expressions {
            PreparedExpressions::Compiled(code) => code.messages.matrix(row)?.call(
                point.y,
                point.p,
                point.t,
                self.model.external_tables.as_slice(),
                &mut values,
            )?,
            PreparedExpressions::Reference => solve_eval::eval_scalar_program_block_with_context(
                program,
                point.y,
                point.p,
                point.t,
                self.row_eval_context(),
                &mut values,
            )?,
        }
        Ok(crate::SimMatrixOutput {
            name: output.name().to_owned(),
            shape: output.shape(),
            time,
            values: values.into(),
        })
    }

    /// Observe the unclocked warning actions at one accepted output point.
    ///
    /// Only sites not yet reported are evaluated. Clock-owned warnings are
    /// observed at their clock ticks, which are events.
    pub fn observe_warnings(&self, y: &[f64], p: &[f64], t: f64) -> Result<(), RuntimeSolveError> {
        self.observe_unclocked_actions(y, p, t, true, AssertionScope::None)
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
    ) -> Result<EventActionOutcome, RuntimeSolveError> {
        self.observe_unclocked_actions(y, p, t, true, AssertionScope::OutputPoint)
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
        self.observe_unclocked_actions(y, p, t, false, AssertionScope::AcceptedStep)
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
    ) -> Result<EventActionOutcome, RuntimeSolveError> {
        let events = &self.model.problem.events;
        let observed = self.observed_actions(warnings, errors)?;
        if observed.rows().is_empty() {
            return Ok(EventActionOutcome::Continue);
        }
        let action_p = event_clock_parameters(&self.model, Cow::Borrowed(p), Some(t))?;
        let mut values = vec![0.0; events.actions.len()];
        let observations = self.event_observations();
        let context = RowEvalContext {
            event_observations: Some(&observations),
            ..self.row_eval_context()
        };
        let point = RowEvalPoint { y, p: &action_p, t };
        self.eval_action_selection(&observed, point, &mut values, context)?;
        for &row in observed.rows() {
            let action = &events.actions[row];
            if action.kind == solve::SolveEventActionKind::Assert && values[row] > 0.5 {
                let message = self.event_action_message(action, point, context)?;
                return Ok(EventActionOutcome::AssertionFailed { time: t, message });
            }
        }
        self.report_violated_warnings(&values, y, &action_p, t, context)?;
        Ok(EventActionOutcome::Continue)
    }

    /// The actions an observation of this kind evaluates: the unclocked
    /// warnings not yet reported when `warnings`, and the error-level
    /// assertions `errors` names.
    fn observed_actions(
        &self,
        warnings: bool,
        errors: AssertionScope,
    ) -> Result<Rc<ActionSelection>, RuntimeSolveError> {
        let key = (warnings, errors);
        if let Some((_, observed)) = self
            .event_reports
            .borrow()
            .observed
            .iter()
            .find(|(kind, _)| *kind == key)
        {
            return Ok(Rc::clone(observed));
        }
        let rows = {
            let log = self.event_reports.borrow();
            self.model
                .problem
                .events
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
                .collect()
        };
        let observed = Rc::new(ActionSelection::new(
            &self.scalar.event_action_conditions,
            rows,
        )?);
        self.event_reports
            .borrow_mut()
            .observed
            .push((key, Rc::clone(&observed)));
        Ok(observed)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A warning site leaves the observed actions at its first report, so
    /// no later observation evaluates its condition again.
    #[test]
    fn a_reported_warning_site_leaves_every_observed_kind() {
        let runtime =
            SolveRuntime::new_fixture(&super::super::tests::scalar_dispatch::warning_model())
                .expect("valid runtime should prepare");
        let view = runtime.scalar_execution().expect("scalar runtime");
        let rows = |scope| {
            view.observed_actions(true, scope)
                .expect("observed")
                .rows()
                .to_vec()
        };
        assert_eq!(rows(AssertionScope::None), [0]);
        assert_eq!(rows(AssertionScope::OutputPoint), [0]);

        runtime
            .observe_warnings(&[], &[], 0.5)
            .expect("the warning site is observed");
        assert!(rows(AssertionScope::None).is_empty());
        assert!(
            rows(AssertionScope::OutputPoint).is_empty(),
            "a report drops every kind formed before it"
        );
        assert_eq!(runtime.diagnostics().len(), 1);
    }
}
