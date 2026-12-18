//! The dependency facts of one owner, derived from its checked body on first
//! read.
//!
//! One walk of an owner's body issues both facts
//! ([`dependency::Execution`]): the input dependencies of each output leaf
//! and the inputs its execution reads. Many exports read neither, and the walk
//! is the most expensive step of building the table, so an owner added from
//! its body keeps what the walk needs (the body, its interface counts and the
//! owners it calls) and walks it on first read. Clones of the owner and the
//! sites it issues share one cell, so the walk runs at most once.
//!
//! The walk refuses a body only when composing its coordinate relations
//! overflows. The facts are then the whole-input ones
//! ([`dependency::Execution::covering`]): every input of every output leaf,
//! and every input read. They cover what the walk would issue, so every reader
//! stays correct; only exactness is lost.

use super::dependency::{self, Execution};
use super::execution_reads::ExecutionReads;
use super::{SolvePureCallOwner, SolvePureCallTableView, TypedProgram};
use crate::SolveCallDependency;
use std::sync::{Arc, OnceLock};

/// The facts of one owner: derived already, or derived on first read.
pub(in crate::typed_program) enum CallFacts {
    Derived(Execution),
    Deferred {
        derived: OnceLock<Execution>,
        walk: Walk,
    },
}

/// What the walk of one body reads.
pub(in crate::typed_program) struct Walk {
    body: Arc<TypedProgram>,
    input_count: usize,
    output_count: usize,
    /// The owners the body calls, nested regions included, ordered by id.
    callees: Box<[SolvePureCallOwner]>,
}

impl CallFacts {
    /// Facts derived already: by a recursive group's fixed point, or for a
    /// directional form.
    pub(in crate::typed_program) fn derived(execution: Execution) -> Self {
        Self::Derived(execution)
    }

    /// The facts of `body`, derived on first read against the owners it
    /// calls among `prior`, the owners issued before it.
    pub(in crate::typed_program) fn deferred(
        body: Arc<TypedProgram>,
        input_count: usize,
        output_count: usize,
        prior: &[SolvePureCallOwner],
    ) -> Self {
        let mut called = Vec::new();
        super::recursion::visit_calls(&body, &mut |owner| called.push(owner.index() as usize));
        called.sort_unstable();
        called.dedup();
        let callees: Vec<_> = called
            .into_iter()
            .filter_map(|index| prior.get(index).cloned())
            .collect();
        Self::Deferred {
            derived: OnceLock::new(),
            walk: Walk {
                body,
                input_count,
                output_count,
                callees: callees.into(),
            },
        }
    }

    fn execution(&self) -> &Execution {
        match self {
            Self::Derived(execution) => execution,
            Self::Deferred { derived, walk } => derived.get_or_init(|| {
                dependency::derive_with_execution(
                    &walk.body,
                    walk.input_count,
                    walk.output_count,
                    SolvePureCallTableView::callees(&walk.callees),
                )
                .unwrap_or_else(|_| Execution::covering(walk.input_count, walk.output_count))
            }),
        }
    }

    pub(in crate::typed_program) fn dependencies(&self) -> &[Box<[SolveCallDependency]>] {
        &self.execution().dependencies
    }

    pub(in crate::typed_program) fn execution_reads(&self) -> &ExecutionReads {
        &self.execution().execution_reads
    }

    /// Whether the walk has run.
    #[cfg(test)]
    pub(in crate::typed_program) fn is_derived(&self) -> bool {
        match self {
            Self::Derived(_) => true,
            Self::Deferred { derived, .. } => derived.get().is_some(),
        }
    }
}

// Equality compares the derived facts, so it derives both sides: a deferred
// owner is walked on its first comparison. Compare only where facts are read
// anyway (wire replay, site matching), never in a loop that should stay cheap.
impl PartialEq for CallFacts {
    fn eq(&self, other: &Self) -> bool {
        self.execution() == other.execution()
    }
}

impl Eq for CallFacts {}

impl std::fmt::Debug for CallFacts {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Derived(execution) => execution.fmt(f),
            Self::Deferred { derived, .. } => match derived.get() {
                Some(execution) => execution.fmt(f),
                None => f.write_str("CallFacts(not derived)"),
            },
        }
    }
}

/// The facts an owner interface lends a walk: an issued owner's cell, or the
/// facts a recursive group or a directional form holds directly.
#[derive(Clone, Copy)]
pub(in crate::typed_program) enum FactsRef<'owner> {
    Cell(&'owner CallFacts),
    Held {
        dependencies: &'owner [Box<[SolveCallDependency]>],
        execution_reads: &'owner ExecutionReads,
    },
}

impl<'owner> FactsRef<'owner> {
    pub(in crate::typed_program) fn dependencies(self) -> &'owner [Box<[SolveCallDependency]>] {
        match self {
            Self::Cell(facts) => facts.dependencies(),
            Self::Held { dependencies, .. } => dependencies,
        }
    }

    pub(in crate::typed_program) fn execution_reads(self) -> &'owner ExecutionReads {
        match self {
            Self::Cell(facts) => facts.execution_reads(),
            Self::Held {
                execution_reads, ..
            } => execution_reads,
        }
    }
}

impl std::fmt::Debug for FactsRef<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("FactsRef")
    }
}

impl PartialEq for FactsRef<'_> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Cell(left), Self::Cell(right)) if std::ptr::eq(*left, *right) => true,
            _ => {
                self.dependencies() == other.dependencies()
                    && self.execution_reads() == other.execution_reads()
            }
        }
    }
}

impl Eq for FactsRef<'_> {}

/// Facts shared by an owner and its sites.
pub(in crate::typed_program) type SharedFacts = Arc<CallFacts>;
