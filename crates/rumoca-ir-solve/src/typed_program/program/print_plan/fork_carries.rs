//! Where the passes of a fold Solve proved independent (SPEC_0040
//! SOLVE-C104) leave their carries. A target that forks through workspace
//! frames forks any proven fold; a target whose registers are values forks
//! one only when this fact gives the carries a shape, and otherwise runs the
//! passes in order for the reason it gives.
use serde::Serialize;

use std::collections::BTreeSet;

use super::super::{SolveOperation, SolveScalarType, TypedProgram};
use super::SolvePassCells;
use crate::SolveRealFormat;

/// What every carry of a fold does within one pass.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum SolveForkCarries {
    /// Every carry leaves a pass as one contiguous span written by one
    /// update and read by nothing else in the pass, so each pass can return
    /// its spans and the spans be written in pass order after the join. The
    /// fold has no early exit.
    ContiguousSpanWrites,
    /// Every carry is a binary64 array the pass edits in place along its
    /// checked trace (a Direct fold edit's, or the one sparse updates or a
    /// sparse branch keep beside their edit; its registers keep the carry's
    /// storage), so the passes can share each carry's cells. An early exit,
    /// which a proven fold's passes leave invariant, is tested once.
    InPlaceTraces {
        /// The registers of the transition that hold carry cells.
        cells: SolvePassCells,
    },
}

/// Why a fold's carries have no [`SolveForkCarries`] shape.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(tag = "reason", rename_all = "snake_case")]
pub enum SolveSerialFold {
    /// The operation is not a fold.
    NotAFold,
    /// The fold has more than one binder.
    SeveralBinders,
    /// The fold captures assigned state.
    StateCaptures,
    /// Carry `carry` is a scalar or no pass edits it.
    UneditedCarry { carry: usize },
    /// Carry `carry` is not one contiguous span write, and either is not a
    /// binary64 array or has no in-place trace.
    NoCarryShape { carry: usize },
    /// Operation `operation` of the transition uses a carry's cells
    /// other than as a read of cells, a step of the carry's in-place trace,
    /// or its output.
    CellUse { operation: usize },
}

impl std::fmt::Display for SolveSerialFold {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::NotAFold => write!(f, "not a fold"),
            Self::SeveralBinders => write!(f, "the fold has more than one binder"),
            Self::StateCaptures => write!(f, "the fold captures assigned state"),
            Self::UneditedCarry { carry } => {
                write!(f, "carry {carry} is a scalar or no pass edits it")
            }
            Self::NoCarryShape { carry } => write!(
                f,
                "carry {carry} is neither one contiguous span write nor a binary64 array \
                 edited in place along a checked trace"
            ),
            Self::CellUse { operation } => write!(
                f,
                "transition operation {operation} uses a carry's cells other than as a cell \
                 read, an in-place update or the carry's output"
            ),
        }
    }
}

impl TypedProgram {
    /// What every carry of the fold at `operation` does within one pass, or
    /// why it has no such shape.
    ///
    /// # Errors
    /// The [`SolveSerialFold`] reason the fold's carries have no shape.
    pub fn fork_carries(&self, operation: usize) -> Result<SolveForkCarries, SolveSerialFold> {
        let Some(SolveOperation::Fold {
            domain,
            initial,
            state_captures,
            continuation,
            transition,
            ..
        }) = self
            .operations()
            .get(operation)
            .map(|spanned| spanned.operation())
        else {
            return Err(SolveSerialFold::NotAFold);
        };
        if domain.binders.len() != 1 {
            return Err(SolveSerialFold::SeveralBinders);
        }
        if !state_captures.is_empty() {
            return Err(SolveSerialFold::StateCaptures);
        }
        let edits = self.print_plan().fold_edits.get(&operation);
        // An edit names each carry with more than one scalar that a pass
        // edits, so a carry without one fits neither shape.
        let edit = |carry: usize| {
            edits
                .and_then(|edits| edits.iter().find(|edit| edit.output() == carry))
                .ok_or(SolveSerialFold::UneditedCarry { carry })
        };
        let carries = (0..initial.len())
            .map(edit)
            .collect::<Result<Vec<_>, _>>()?;
        if continuation.is_none() && carries.iter().all(|edit| edit.is_one_contiguous_write()) {
            return Ok(SolveForkCarries::ContiguousSpanWrites);
        }
        for (carry, (edit, register)) in carries.iter().zip(initial.iter()).enumerate() {
            let binary64 = matches!(
                self.register_types()[register.index()].element_type(),
                SolveScalarType::Real {
                    format: SolveRealFormat::Binary64
                }
            );
            if !binary64 || !edit.has_in_place_trace() {
                return Err(SolveSerialFold::NoCarryShape { carry });
            }
        }
        let arguments: BTreeSet<_> = (0..initial.len()).collect();
        SolvePassCells::of(transition.body(), &arguments, &carries)
            .map(|cells| SolveForkCarries::InPlaceTraces { cells })
            .map_err(|operation| SolveSerialFold::CellUse { operation })
    }
}
