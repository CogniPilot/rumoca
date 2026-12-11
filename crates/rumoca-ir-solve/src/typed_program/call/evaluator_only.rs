//! Operations of a typed function body that have no straight-line form.
//!
//! The typed evaluator carries out every operation. A consumer that prints or
//! expands a body as straight-line code over registers has no form for the
//! ones named here, so it asks before it starts and refuses at the function's
//! own source span.

use super::SolvePureCallTable;
use super::recursion::visit_programs;
use crate::typed_program::program::{SolveOperation, TypedProgram};
use rumoca_core::Span;

impl SolveOperation {
    /// The operation's name when only the typed evaluator carries it out, and
    /// `None` when it has a straight-line form over registers.
    ///
    /// Every kind is listed, so a new kind is classified here before the
    /// crate compiles.
    #[must_use]
    pub const fn evaluator_only(&self) -> Option<&'static str> {
        match self {
            // A local assigned along the way, kept as ordered state.
            Self::AssignedState { .. } => Some("AssignedState"),
            // A branch that assigns such locals.
            Self::AssignedConditional { .. } => Some("AssignedConditional"),
            // A Real-domain guard with no result register.
            Self::CheckFinite { .. } => Some("CheckFinite"),
            // A compiler-defined foreign body.
            Self::Native { .. } => Some("Native"),
            Self::CheckAssertion { .. }
            | Self::Constant { .. }
            | Self::Load { .. }
            | Self::Store { .. }
            | Self::Unary { .. }
            | Self::Binary { .. }
            | Self::Compare { .. }
            | Self::Convert { .. }
            | Self::Select { .. }
            | Self::Conditional { .. }
            | Self::Map { .. }
            | Self::Fold { .. }
            | Self::Scale { .. }
            | Self::BroadcastBinary { .. }
            | Self::Transpose { .. }
            | Self::MatrixMultiply { .. }
            | Self::Cross { .. }
            | Self::Reduce { .. }
            | Self::Identity { .. }
            | Self::Diagonal { .. }
            | Self::Concatenate { .. }
            | Self::Fill { .. }
            | Self::ConstructAggregate { .. }
            | Self::ProjectElement { .. }
            | Self::ProjectElementDynamic { .. }
            | Self::ProjectSlice { .. }
            | Self::ProjectView { .. }
            | Self::SelectElement { .. }
            | Self::UpdateElement { .. }
            | Self::UpdateSlice { .. }
            | Self::UpdateView { .. }
            | Self::Call { .. }
            | Self::LinearSolve { .. } => None,
        }
    }
}

impl SolvePureCallTable {
    /// The first owner, in table order, whose body or a region nested in it
    /// holds an evaluator-only operation: that operation's name and the
    /// owner's source span. `None` when every body is free of them.
    #[must_use]
    pub fn first_evaluator_only_operation(&self) -> Option<(&'static str, Span)> {
        self.owners().iter().find_map(|owner| {
            let mut found = None;
            visit_programs(owner.body(), &mut |program| {
                found = found.or_else(|| first_in(program));
            });
            found.map(|name| (name, owner.provenance()))
        })
    }
}

fn first_in(program: &TypedProgram) -> Option<&'static str> {
    program
        .operations()
        .iter()
        .find_map(|issued| issued.operation().evaluator_only())
}
