//! Assigned states of a function body in scalar expansion.
//!
//! A local of a function that is assigned along the way is an assigned state:
//! present with a payload, or absent. Here its presence is an element like
//! any other. While it is known at expansion time the state forms emit no
//! scalar operation: a present state is its payload. A branch on a run-time
//! condition whose arms disagree leaves a presence known only at run time
//! (see `conditional`). A read of a state known absent refuses the expansion
//! instead of yielding a value the function never assigned; a read under a
//! run-time presence happens only in an owner whose assertions are published.

use super::*;
use solve::{SolveAssignedConditional, SolveAssignedStateId, SolveAssignedStateOperation};

/// One assigned state.
#[derive(Clone)]
pub(super) struct Assigned {
    /// A Boolean element: known at expansion time, or a run-time register.
    presence: Elem,
    /// The assigned value; `None` exactly when the state is known absent.
    /// Under a run-time presence it holds the type's neutral value where the
    /// state is absent.
    payload: Option<Val>,
}

impl Assigned {
    pub(super) const fn absent() -> Self {
        Self {
            presence: boolean(false),
            payload: None,
        }
    }

    pub(super) const fn present(payload: Val) -> Self {
        Self {
            presence: boolean(true),
            payload: Some(payload),
        }
    }

    pub(super) const fn at_run_time(presence: Elem, payload: Val) -> Self {
        Self {
            presence,
            payload: Some(payload),
        }
    }

    /// The presence when it is known at expansion time.
    pub(super) const fn known_presence(&self) -> Option<bool> {
        match self.presence {
            Elem::Const(SolveValueKind::Boolean(value)) => Some(value),
            Elem::Const(_) | Elem::Reg(_) => None,
        }
    }

    /// The presence, then the payload's elements: the order a branch
    /// captures them in.
    pub(super) fn elements(&self) -> impl Iterator<Item = Elem> + '_ {
        let payload = self.payload.iter().flat_map(|value| value.elems.iter());
        std::iter::once(self.presence).chain(payload.copied())
    }

    /// This state as an arm of a run-time branch sees it.
    pub(super) fn captured(&self, arm: &mut Inliner<'_>, index: &mut usize) -> Option<Self> {
        let presence = arm.region_capture_element(self.presence, index)?;
        let payload = match &self.payload {
            Some(value) => Some(arm.region_capture(value, index)?),
            None => None,
        };
        Some(Self { presence, payload })
    }

    /// Store this state as an output of a run-time branch's arm: its
    /// presence, then its payload, neutral when absent.
    pub(super) fn store(
        &self,
        arm: &mut Inliner<'_>,
        payload: &solve::SolveValueType,
    ) -> Option<()> {
        if !self.matches(payload) {
            return None;
        }
        arm.store_elements(&[self.presence])?;
        match &self.payload {
            Some(value) => arm.store_elements(&value.elems),
            None => {
                let neutral = identity_element(payload.element_type(), false);
                arm.store_elements(&vec![neutral; payload.scalar_count() as usize])
            }
        }
    }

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
                frame.write_assigned(*destination, Assigned::absent())
            }
            SolveAssignedStateOperation::Present {
                destination,
                source,
            } => {
                let payload = frame.read(*source)?.clone();
                frame.write_assigned(*destination, Assigned::present(payload))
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
                let presence = frame.read_assigned(*source)?.presence;
                frame.write(*destination, vec![presence])
            }
            SolveAssignedStateOperation::AllPresent {
                destination,
                sources,
            } => {
                let mut all = boolean(true);
                for state in frame.reads_assigned(sources)? {
                    all = self.binary(BinaryOp::And, all, state.presence)?;
                }
                frame.write(*destination, vec![all])
            }
            // A state known absent has no payload: reading it fails on every
            // evaluation, and refuses the expansion. Under a run-time presence
            // the payload is neutral where the state is absent, and the
            // assertion the builder placed before this read publishes that
            // absence: an owner with a checked read is inlined only with its
            // predicates published (`publishes`).
            SolveAssignedStateOperation::ProjectChecked {
                destination,
                source,
                ..
            } => {
                let state = frame.read_assigned(*source)?;
                if self.require_true_assertions
                    && !matches!(state.presence, Elem::Const(SolveValueKind::Boolean(true)))
                {
                    return None;
                }
                let payload = state.payload.clone()?;
                frame.write_val(*destination, payload)
            }
        }
    }

    /// A branch that assigns states. With its condition known at expansion
    /// time only the selected arm is expanded; on a run-time condition both
    /// arms become regions of one selected operation.
    pub(super) fn assigned_conditional(
        &mut self,
        frame: &mut Frame<'_>,
        program: &SolveAssignedConditional,
    ) -> Option<()> {
        let condition = frame.read(program.condition())?.one()?;
        let captures = frame.reads(program.captures())?;
        let states = frame.reads_assigned(program.state_captures())?;
        let (values, states) = match condition {
            Elem::Const(SolveValueKind::Boolean(value)) => {
                let selected = if value {
                    program.if_true()
                } else {
                    program.if_false()
                };
                self.region_with_states(selected, captures, states)?
            }
            Elem::Const(_) => return None,
            Elem::Reg(condition) => self.selected_assigned_regions(
                condition,
                (captures, states),
                program.if_true(),
                program.if_false(),
            )?,
        };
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
