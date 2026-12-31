//! The compact body of a function fold and its optional `while` predicate.

use rumoca_core::StructuredIndexDomain;
use serde::{Deserialize, Serialize};

use super::{
    LinearOp, ScalarProgramRegisterError, ScalarProgramRegisterFlow, deserialize_trimmed,
    fold_output_count, trimmed,
};

/// Compact checked body of a DAE function fold.
///
/// `update` describes exactly one symbolic domain iteration. It reads the
/// current tuple through `LoadFoldCarried`, reads binder coordinates through
/// `LoadFoldIndex`, reads lexically enclosing loop values through
/// `LoadFoldCapture`, and stores exactly `carried_count` next values. Execution
/// owns domain traversal; no compiler phase enumerates the points.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct FunctionFoldProgram {
    pub domain: StructuredIndexDomain,
    pub carried_count: usize,
    pub capture_count: usize,
    pub register_count: usize,
    #[serde(deserialize_with = "deserialize_trimmed")]
    pub update: Vec<LinearOp>,
    /// A bounded `while` fold's predicate (MLS §11.2.3), evaluated on the
    /// carried tuple and captures before each pass; the first false value
    /// ends the fold with that tuple. It reads no binder.
    #[serde(default)]
    pub continuation: Option<FoldContinuation>,
}

/// The checked predicate region of a bounded `while` fold: exactly one
/// stored output, read as a Boolean (nonzero continues).
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct FoldContinuation {
    pub register_count: usize,
    #[serde(deserialize_with = "deserialize_trimmed")]
    pub ops: Vec<LinearOp>,
}

impl FunctionFoldProgram {
    pub fn checked(
        domain: StructuredIndexDomain,
        carried_count: usize,
        capture_count: usize,
        update: Vec<LinearOp>,
    ) -> Result<Self, ScalarProgramRegisterError> {
        let register_count = ScalarProgramRegisterFlow::derive_inner(
            &update,
            Some((carried_count, domain.binders.len(), capture_count)),
            None,
        )?
        .register_count();
        let output_count = fold_output_count(&update, 0)?;
        if output_count != carried_count {
            return Err(ScalarProgramRegisterError::InvalidFunctionFold {
                op_index: 0,
                reason: "update output count does not match carried tuple",
            });
        }
        Ok(Self {
            domain,
            carried_count,
            capture_count,
            register_count,
            update: trimmed(update),
            continuation: None,
        })
    }

    /// Make this fold end at the first pass whose `ops` predicate is false.
    /// The region reads the carried tuple and captures only, never a binder,
    /// and stores exactly one value.
    pub fn with_continuation(
        mut self,
        ops: Vec<LinearOp>,
    ) -> Result<Self, ScalarProgramRegisterError> {
        let register_count =
            continuation_register_count(&ops, self.carried_count, self.capture_count)?;
        self.continuation = Some(FoldContinuation {
            register_count,
            ops: trimmed(ops),
        });
        Ok(self)
    }

    /// Every op region of the fold: the update, then the continuation.
    pub fn regions(&self) -> impl Iterator<Item = &[LinearOp]> {
        std::iter::once(self.update.as_slice()).chain(
            self.continuation
                .as_ref()
                .map(|continuation| continuation.ops.as_slice()),
        )
    }
}

/// The register count of a continuation region over a fold's carried tuple
/// and captures; a binder read or any output count but one is refused.
fn continuation_register_count(
    ops: &[LinearOp],
    carried_count: usize,
    capture_count: usize,
) -> Result<usize, ScalarProgramRegisterError> {
    let flow = ScalarProgramRegisterFlow::derive_inner(
        ops,
        Some((carried_count, 0, capture_count)),
        None,
    )?;
    if fold_output_count(ops, 0)? != 1 {
        return Err(ScalarProgramRegisterError::InvalidFunctionFold {
            op_index: 0,
            reason: "a fold continuation stores exactly one predicate",
        });
    }
    Ok(flow.register_count())
}
