//! Assertions an expression trace cannot decide.
//!
//! Every other proof refuses an assertion it cannot show true. An
//! expression trace instead records it, in program order, with its
//! predicate translated to the traced root through each call's forwarding,
//! so a printed leaf can check it exactly where the owner would.

use rumoca_ir_solve::{SolveAssertionForwarding, SolveAssertionLevel};
use serde::Serialize;

use super::{Cell, Trace};

/// One assertion the printed leaf checks before continuing.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub(in crate::packed_substitution) struct DeferredAssertion {
    pub(in crate::packed_substitution) condition: Cell,
    /// Undecided tests the owner took to reach the assertion; it is
    /// evaluated only when each holds with its recorded value.
    pub(in crate::packed_substitution) guards: Vec<(Cell, bool)>,
    /// The traced root owner's predicate output.
    pub(in crate::packed_substitution) predicate: usize,
    /// An error stops the owner after the observer accepts it.
    pub(in crate::packed_substitution) error: bool,
}

/// Assertions recorded by an expression trace, and the predicate
/// forwarding of every call entered below its root.
#[derive(Debug, Default)]
pub(in crate::packed_substitution) struct DeferredAssertions {
    pub(in crate::packed_substitution) recorded: Vec<DeferredAssertion>,
    forwarding: Vec<Vec<(usize, usize)>>,
}

impl DeferredAssertions {
    /// The root predicate a callee's predicate reaches, if every call on
    /// the way forwards it; an unforwarded predicate fails the observer.
    fn root_predicate(&self, mut predicate: usize) -> Option<usize> {
        for bindings in self.forwarding.iter().rev() {
            predicate = bindings.iter().find(|&&(child, _)| child == predicate)?.1;
        }
        Some(predicate)
    }
}

impl Trace<'_> {
    /// How many assertions are deferred so far.
    pub(in crate::packed_substitution) fn deferred_len(&self) -> usize {
        self.deferred
            .as_ref()
            .map_or(0, |deferred| deferred.recorded.len())
    }

    pub(in crate::packed_substitution) fn defers_assertions(&self) -> bool {
        self.deferred.is_some()
    }

    pub(super) fn enter_forwarding(&mut self, bindings: &[SolveAssertionForwarding]) {
        if let Some(deferred) = &mut self.deferred {
            deferred.forwarding.push(
                bindings
                    .iter()
                    .map(|binding| (binding.child_predicate(), binding.parent_predicate()))
                    .collect(),
            );
        }
    }

    pub(super) fn leave_forwarding(&mut self) {
        if let Some(deferred) = &mut self.deferred {
            deferred.forwarding.pop();
        }
    }

    /// Record an undecided assertion with the undecided tests that reach it.
    pub(super) fn defer_assertion(&mut self, condition: Cell, predicate: usize) -> Option<()> {
        let guards = self.assumptions.clone();
        let owner = self.table.owner(*self.active.last()?)?;
        let level = owner.outputs().get(predicate)?.assertion_level()?;
        let deferred = self.deferred.as_mut()?;
        let predicate = deferred.root_predicate(predicate)?;
        deferred.recorded.push(DeferredAssertion {
            condition,
            guards,
            predicate,
            error: level == SolveAssertionLevel::Error,
        });
        Some(())
    }
}
