//! The fact slots a materialization proof reads.
//!
//! [`RecordingFacts`] is the walk's only access to [`DifferentiationFacts`]:
//! the facts sit in a private field, so the walk can read them only through
//! [`FactSlots`], and every slot it is handed is recorded in the innermost
//! open [`ReadFrame`]. A frame's reads are therefore complete by construction.

use std::cell::RefCell;

use super::super::{AlgebraicFacts, DifferentiationFacts, ExplicitDerivativeDefinition, FactSlots};
use super::WitnessKey;

/// One fact slot a proof consulted.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(in crate::dae_transform) enum FactRead {
    /// Any fact of this algebraic: its auxiliary block, component definition,
    /// zero pin, equality anchor or definition.
    Algebraic(u32),
    /// The explicit derivative definition of this state.
    Derivative(u32),
}

/// What one proof read: the fact slots it consulted itself and the witnesses
/// it reused, including those cut while still in progress. Through the
/// in-progress cuts the witnesses' reads form a graph that can be cyclic.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct ProofReads {
    pub(super) facts: Box<[FactRead]>,
    pub(super) witnesses: Box<[WitnessKey]>,
}

#[derive(Default)]
struct ReadFrame {
    facts: Vec<FactRead>,
    witnesses: Vec<WitnessKey>,
}

impl ReadFrame {
    fn finish(mut self) -> ProofReads {
        self.facts.sort_unstable();
        self.facts.dedup();
        self.witnesses.sort_unstable();
        self.witnesses.dedup();
        ProofReads {
            facts: self.facts.into(),
            witnesses: self.witnesses.into(),
        }
    }
}

pub(in crate::dae_transform) struct RecordingFacts<'facts> {
    facts: &'facts DifferentiationFacts,
    frames: RefCell<Vec<ReadFrame>>,
}

impl<'facts> RecordingFacts<'facts> {
    pub(super) const fn new(facts: &'facts DifferentiationFacts) -> Self {
        Self {
            facts,
            frames: RefCell::new(Vec::new()),
        }
    }

    /// Open a frame for a proof; reads go to the innermost open frame.
    pub(super) fn open(&self) {
        self.frames.borrow_mut().push(ReadFrame::default());
    }

    /// Close the innermost frame and return what its proof read.
    pub(super) fn close(&self) -> ProofReads {
        self.frames
            .borrow_mut()
            .pop()
            .expect("a proof closes only the frame it opened")
            .finish()
    }

    /// The innermost proof reused `witness`.
    pub(super) fn reused(&self, witness: WitnessKey) {
        if let Some(frame) = self.frames.borrow_mut().last_mut() {
            frame.witnesses.push(witness);
        }
    }

    fn read(&self, read: FactRead) {
        if let Some(frame) = self.frames.borrow_mut().last_mut() {
            frame.facts.push(read);
        }
    }

    /// The facts of `algebraic`, for as long as the facts are borrowed.
    pub(super) fn algebraic_slot(&self, algebraic: u32) -> AlgebraicFacts<'facts> {
        self.read(FactRead::Algebraic(algebraic));
        self.facts.algebraic_facts(algebraic)
    }
}

impl FactSlots for RecordingFacts<'_> {
    fn algebraic(&self, algebraic: u32) -> AlgebraicFacts<'_> {
        self.algebraic_slot(algebraic)
    }

    fn derivative_definition(&self, state: u32) -> Option<ExplicitDerivativeDefinition> {
        self.read(FactRead::Derivative(state));
        self.facts.derivative_definition(state)
    }
}
