//! Registers an operation of the body takes as a whole value.
//!
//! A printer whose registers are values, owned arrays as the Rust ODE target
//! prints them, gives such a register its own value where it is loaded and
//! can borrow every other register in place. The taking operations are:
//! - an update (`UpdateElement`, `UpdateSlice`, `UpdateView`), which takes
//!   its aggregate;
//! - a `Store`, which takes its source;
//! - a `Select`, which takes both arms;
//! - a `Fold`, which takes its initial carries;
//! - a `Conditional`, which takes its captures.
//!
//! The fact concerns cost only. A printer that borrows a register this list
//! names must copy it where it is taken; it can never read a wrong value.

use super::super::{SolveOperation, SolveSpannedOperation};

/// The registers some operation of `operations` takes whole, ascending and
/// without repeats.
pub(super) fn of(operations: &[SolveSpannedOperation]) -> Vec<usize> {
    let mut taken = operations
        .iter()
        .flat_map(|issued| taken_by(issued.operation()))
        .collect::<Vec<_>>();
    taken.sort_unstable();
    taken.dedup();
    taken
}

fn taken_by(operation: &SolveOperation) -> Vec<usize> {
    match operation {
        SolveOperation::UpdateElement { aggregate, .. }
        | SolveOperation::UpdateSlice { aggregate, .. }
        | SolveOperation::UpdateView { aggregate, .. } => vec![aggregate.index()],
        SolveOperation::Store { source, .. } => vec![source.index()],
        SolveOperation::Select {
            if_true, if_false, ..
        } => vec![if_true.index(), if_false.index()],
        SolveOperation::Fold { initial, .. } => {
            initial.iter().map(|register| register.index()).collect()
        }
        SolveOperation::Conditional { captures, .. } => {
            captures.iter().map(|register| register.index()).collect()
        }
        _ => Vec::new(),
    }
}
