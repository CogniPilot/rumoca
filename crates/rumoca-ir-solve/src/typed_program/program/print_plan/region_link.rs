//! How a printer reaches the nested regions of one structured operation.
//!
//! A nested region belongs to the one operation that holds it, so its printed
//! body has exactly one call site: placing that body at the call duplicates no
//! code and leaves the result unchanged. The choice is made here, once for
//! every printer; a printer only spells it.

use serde::Serialize;

use super::super::{SolveAssertionMessage, SolveOperation as Op};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
pub(super) struct RegionLink {
    /// Each nested region has this operation as its only call site, so a
    /// printer places the region's body inline at the call.
    inline: bool,
}

impl RegionLink {
    pub(super) fn of(operation: &Op) -> Option<Self> {
        match operation {
            Op::AssignedConditional { .. }
            | Op::Conditional { .. }
            | Op::Map { .. }
            | Op::Fold { .. }
            | Op::CheckAssertion {
                message: SolveAssertionMessage::Captures { .. },
                ..
            } => Some(Self { inline: true }),
            _ => None,
        }
    }
}
