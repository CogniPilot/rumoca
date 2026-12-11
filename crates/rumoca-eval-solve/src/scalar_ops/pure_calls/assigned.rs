//! Assigned states of a function body in scalar expansion.
//!
//! A local of a function that is assigned along the way is an assigned state:
//! present with a payload, or absent. Here its presence is an element like
//! any other, and every presence this module accepts is known at expansion
//! time, so the state forms emit no scalar operation: a present state is its
//! payload, and a read of an absent state refuses the expansion instead of
//! yielding a value the function never assigned.

use super::*;
use solve::{SolveAssignedConditional, SolveAssignedStateId, SolveAssignedStateOperation};

/// One assigned state: `payload` is the assigned value when present.
#[derive(Clone)]
pub(super) struct Assigned {
    payload: Option<Val>,
}

impl Assigned {
    fn matches(&self, value_type: &solve::SolveValueType) -> bool {
        self.payload
            .as_ref()
            .is_none_or(|payload| payload.matches(value_type))
    }
}

impl Frame<'_> {
    pub(super) fn read_assigned(&self, state: SolveAssignedStateId) -> Option<&Assigned> {
        self.assigned.get(state.index())?.as_ref()
    }

    pub(super) fn reads_assigned(&self, states: &[SolveAssignedStateId]) -> Option<Vec<Assigned>> {
        states
            .iter()
            .map(|state| self.read_assigned(*state).cloned())
            .collect()
    }

    /// Write a state once; a second write of the same state is refused.
    pub(super) fn write_assigned(
        &mut self,
        state: SolveAssignedStateId,
        value: Assigned,
    ) -> Option<()> {
        let expected = self.program.assigned_state_types().get(state.index())?;
        let destination = self.assigned.get_mut(state.index())?;
        if destination.is_some() || !value.matches(expected) {
            return None;
        }
        *destination = Some(value);
        Some(())
    }

    /// Bind the body's state inputs, each checked against its declared type.
    pub(super) fn bind_state_inputs(&mut self, states: Vec<Assigned>) -> Option<()> {
        let declared = self.program.assigned_state_inputs();
        if states.len() != declared.len()
            || states
                .iter()
                .zip(declared)
                .any(|(state, value_type)| !state.matches(value_type))
        {
            return None;
        }
        self.state_inputs = states;
        Some(())
    }

    /// The body's state outputs; every declared output must have been stored.
    pub(super) fn take_state_outputs(&mut self) -> Option<Vec<Assigned>> {
        std::mem::take(&mut self.state_outputs)
            .into_iter()
            .collect()
    }
}

impl Inliner<'_> {
    pub(super) fn assigned_state(
        &mut self,
        frame: &mut Frame<'_>,
        operation: &SolveAssignedStateOperation,
    ) -> Option<()> {
        match operation {
            SolveAssignedStateOperation::Absent { destination, .. } => {
                frame.write_assigned(*destination, Assigned { payload: None })
            }
            SolveAssignedStateOperation::Present {
                destination,
                source,
            } => {
                let payload = Some(frame.read(*source)?.clone());
                frame.write_assigned(*destination, Assigned { payload })
            }
            SolveAssignedStateOperation::Input { destination, input } => {
                let state = frame.state_inputs.get(*input)?.clone();
                frame.write_assigned(*destination, state)
            }
            SolveAssignedStateOperation::Output { output, source } => {
                let state = frame.read_assigned(*source)?.clone();
                let destination = frame.state_outputs.get_mut(*output)?;
                if destination.is_some() {
                    return None;
                }
                *destination = Some(state);
                Some(())
            }
            SolveAssignedStateOperation::IsPresent {
                destination,
                source,
            } => {
                let present = frame.read_assigned(*source)?.payload.is_some();
                frame.write(*destination, vec![boolean(present)])
            }
            SolveAssignedStateOperation::AllPresent {
                destination,
                sources,
            } => {
                let present = frame
                    .reads_assigned(sources)?
                    .iter()
                    .all(|state| state.payload.is_some());
                frame.write(*destination, vec![boolean(present)])
            }
            // The read of an absent state refuses the expansion: the scalar
            // program has no assertion to report it through.
            SolveAssignedStateOperation::ProjectChecked {
                destination,
                source,
                ..
            } => {
                let payload = frame.read_assigned(*source)?.payload.clone()?;
                frame.write_val(*destination, payload)
            }
        }
    }

    /// A branch that assigns states. With its condition known at expansion
    /// time only the selected arm is expanded; a run-time condition is
    /// refused.
    pub(super) fn assigned_conditional(
        &mut self,
        frame: &mut Frame<'_>,
        program: &SolveAssignedConditional,
    ) -> Option<()> {
        let selected = match frame.read(program.condition())?.one()? {
            Elem::Const(SolveValueKind::Boolean(true)) => program.if_true(),
            Elem::Const(SolveValueKind::Boolean(false)) => program.if_false(),
            Elem::Const(_) | Elem::Reg(_) => return None,
        };
        let captures = frame.reads(program.captures())?;
        let states = frame.reads_assigned(program.state_captures())?;
        let (values, states) = self.region_with_states(selected, captures, states)?;
        if values.len() != program.destinations().len()
            || states.len() != program.state_destinations().len()
        {
            return None;
        }
        for (destination, value) in program.destinations().iter().zip(values) {
            frame.write_val(*destination, value)?;
        }
        for (destination, state) in program.state_destinations().iter().zip(states) {
            frame.write_assigned(*destination, state)?;
        }
        Some(())
    }
}

const fn boolean(value: bool) -> Elem {
    Elem::Const(SolveValueKind::Boolean(value))
}
