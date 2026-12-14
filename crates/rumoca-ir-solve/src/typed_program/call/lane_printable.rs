//! Which operations of a typed function body the typed lane printer prints.
//!
//! The cuda-ode target prints each function body into its lane kernel. Its
//! printer has no form for the kinds refused here, so its gate asks before
//! rendering and refuses at the function's own source span. Other consumers
//! (the scalar expansion, the FMI C printer) state their own kinds themselves.

use super::SolvePureCallTable;
use super::recursion::visit_programs;
use crate::typed_program::program::{SolveOperation, TypedProgram};
use rumoca_core::Span;

impl SolveOperation {
    /// `Ok` when the typed lane printer has a form for this operation, and
    /// otherwise the operation's name.
    ///
    /// Every kind is listed, so a new kind is classified here before the
    /// crate compiles.
    pub const fn typed_lane_printable(&self) -> Result<(), &'static str> {
        match self {
            // A local assigned along the way, kept as ordered state.
            Self::AssignedState { .. } => Err("AssignedState"),
            // A branch that assigns such locals.
            Self::AssignedConditional { .. } => Err("AssignedConditional"),
            // A Real-domain guard with no result register.
            Self::CheckFinite { .. } => Err("CheckFinite"),
            // A compiler-defined foreign body.
            Self::Native { .. } => Err("Native"),
            Self::RuntimeTensor { .. } => Err("RuntimeTensor"),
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
            | Self::LinearSolve { .. } => Ok(()),
        }
    }
}

impl SolvePureCallTable {
    /// The first owner, in table order, whose body or a region nested in it
    /// holds an operation the typed lane printer cannot print: that
    /// operation's name and the owner's source span. `None` when the printer
    /// can print every body.
    #[must_use]
    pub fn first_operation_no_lane_prints(&self) -> Option<(&'static str, Span)> {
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
        .find_map(|issued| issued.operation().typed_lane_printable().err())
}
