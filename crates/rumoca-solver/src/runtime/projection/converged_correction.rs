//! The correction a certified block applies once both its residual and its
//! Newton correction meet tolerance: a dense block adds it to its unknowns, a
//! torn block keeps its undamped step (`tearing::causal_correction_converged`).
//!
//! Settling such a block without its correction hides every change of the
//! block's inputs that keeps the residual inside the tolerance band: the
//! coordinates stay at the warm start, so the refresh shows no sensitivity
//! at all to a change below `tol` times the row scale. One Newton step from a
//! converged point is the first-order sensitivity `-J^{-1} F` (SPEC_0044
//! ME-PROJ-001).
//!
//! A correction applies only above its floor
//! (`projection_policy::CONVERGED_CORRECTION_FLOOR`): one at the roundoff level
//! never vanishes exactly, and a later block recovering its coordinates from
//! the moving ones would change at every sweep. Applied, it marks no change:
//! within tolerance it invalidates no other block of a simultaneous plan.

use rumoca_eval_solve::projection_policy::CONVERGED_CORRECTION_FLOOR;
use rumoca_ir_solve as solve;

use super::scaling::converged_above_floor;
use super::{BlockTrial, ProjectionBlockUpdate, RuntimeSolveError, TrialMotion};

/// Only a correction that meets tolerance in every coordinate can settle a block.
pub(super) struct ConvergedCorrection<'a> {
    delta: &'a [f64],
    significant: bool,
}

impl<'a> ConvergedCorrection<'a> {
    pub(super) fn check(delta: &'a [f64], scales: &[f64], tol: f64) -> Option<Self> {
        let significant = converged_above_floor(delta, scales, tol, CONVERGED_CORRECTION_FLOOR)?;
        Some(Self { delta, significant })
    }

    /// Whether a coordinate of the correction exceeds its floor.
    pub(super) fn significant(&self) -> bool {
        self.significant
    }

    /// Settle `block`, adding the correction to its unknowns in `y` when it
    /// is significant; the block changed only when an earlier stage of this
    /// call moved it (`changed`).
    pub(super) fn apply(
        self,
        y: &mut [f64],
        block: &solve::AlgebraicProjectionBlock,
        changed: bool,
    ) -> Result<ProjectionBlockUpdate, RuntimeSolveError> {
        if self.significant() {
            let mut trial = BlockTrial::new(y, &block.y_indices, "algebraic")?;
            if matches!(
                trial.propose(1.0, self.delta)?,
                TrialMotion::NonFinite { .. }
            ) {
                return Ok(ProjectionBlockUpdate {
                    changed,
                    settled: false,
                });
            }
            trial.commit();
        }
        Ok(ProjectionBlockUpdate {
            changed,
            settled: true,
        })
    }
}
