//! Saving and restoring a block's coordinates around a trial step, and the
//! step-size rules of its backtracking line search.

use super::RuntimeSolveError;
use crate::numerics::scaling as kernels;

/// A complete, finite point is available for evaluation only after a move.
pub(super) enum TrialMotion<'a> {
    NonFinite {
        at_resolution: bool,
    },
    Unchanged,
    Moved {
        point: &'a [f64],
        at_resolution: bool,
    },
}

/// A projection can write only its own coordinates. Evaluators see the
/// whole trial point read-only. Every exit restores the saved bits unless
/// the caller consumes the trial to accept the point.
pub(super) struct BlockTrial<'a> {
    y: &'a mut [f64],
    indices: &'a [usize],
    saved: Saved,
}

const INLINE_COORDINATES: usize = 4;

enum Saved {
    Inline {
        values: [f64; INLINE_COORDINATES],
        len: usize,
    },
    Heap(Vec<f64>),
    Committed,
}

impl Saved {
    fn values(&self) -> &[f64] {
        match self {
            Self::Inline { values, len } => &values[..*len],
            Self::Heap(values) => values,
            Self::Committed => &[],
        }
    }
}

impl<'a> BlockTrial<'a> {
    pub(super) fn new(
        y: &'a mut [f64],
        indices: &'a [usize],
        stage: &str,
    ) -> Result<Self, RuntimeSolveError> {
        let read = |&index: &usize| {
            y.get(index).copied().ok_or_else(|| {
                RuntimeSolveError::solve_ir(format!(
                    "{stage} projection references y index {index}, but the model has only {} variables",
                    y.len()
                ))
            })
        };
        let saved = if indices.len() <= INLINE_COORDINATES {
            let mut values = [0.0; INLINE_COORDINATES];
            for (value, index) in values.iter_mut().zip(indices) {
                *value = read(index)?;
            }
            Saved::Inline {
                values,
                len: indices.len(),
            }
        } else {
            let mut values = Vec::with_capacity(indices.len());
            for index in indices {
                values.push(read(index)?);
            }
            Saved::Heap(values)
        };
        Ok(Self { y, indices, saved })
    }

    pub(super) fn state(&self) -> &[f64] {
        self.y
    }

    pub(super) fn origin(&self) -> &[f64] {
        self.saved.values()
    }

    pub(super) fn set(&mut self, column: usize, value: f64) {
        self.y[self.indices[column]] = value;
    }

    pub(super) fn propose(
        &mut self,
        alpha: f64,
        delta: &[f64],
    ) -> Result<TrialMotion<'_>, RuntimeSolveError> {
        propose_from_saved(self.y, self.indices, self.saved.values(), alpha, delta)
    }

    pub(super) fn commit(mut self) {
        self.saved = Saved::Committed;
    }
}

impl Drop for BlockTrial<'_> {
    fn drop(&mut self) {
        restore_block_values(self.y, self.indices, self.saved.values());
    }
}

/// Recompute every coordinate from the immutable snapshot taken at these
/// indices. A torn solve can use the tear prefix of its existing snapshot.
#[inline]
pub(super) fn propose_from_saved<'a>(
    y: &'a mut [f64],
    indices: &[usize],
    saved: &[f64],
    alpha: f64,
    delta: &[f64],
) -> Result<TrialMotion<'a>, RuntimeSolveError> {
    if indices.len() != delta.len() || indices.len() != saved.len() {
        return Err(RuntimeSolveError::solve_ir(format!(
            "projection has {} saved values and {} corrections for {} coordinates",
            saved.len(),
            delta.len(),
            indices.len()
        )));
    }
    let mut moved = false;
    let mut at_resolution = true;
    for ((&index, &origin), &step) in indices.iter().zip(saved).zip(delta) {
        let (candidate, valid, changed) = trial_coordinate(origin, alpha, step);
        if !valid {
            restore_block_values(y, indices, saved);
            return Ok(TrialMotion::NonFinite { at_resolution });
        }
        moved |= changed;
        at_resolution &= algebraic_step_at_resolution(origin, candidate);
        y[index] = candidate;
    }
    if moved {
        Ok(TrialMotion::Moved {
            point: y,
            at_resolution,
        })
    } else {
        Ok(TrialMotion::Unchanged)
    }
}

pub(in crate::runtime) fn trial_coordinate(
    origin: f64,
    alpha: f64,
    correction: f64,
) -> (f64, bool, bool) {
    kernels::array_trial(origin, alpha, correction).expect("scalar trial coordinate")
}

/// Whether to retain the trial and whether the residual already meets tolerance.
pub(in crate::runtime) fn trial_progress(
    before: f64,
    after: f64,
    tolerance: f64,
    at_resolution: bool,
) -> (bool, bool) {
    kernels::array_progress(before, after, tolerance, at_resolution).expect("scalar line search")
}

pub(in crate::runtime) fn halve(alpha: f64) -> f64 {
    kernels::array_halve(alpha).expect("scalar step fraction")
}

/// Restore the selected coordinates in block order.
pub(super) fn restore_block_values(y: &mut [f64], indices: &[usize], values: &[f64]) {
    for (&index, &value) in indices.iter().zip(values) {
        if let Some(slot) = y.get_mut(index) {
            *slot = value;
        }
    }
}

/// Whether `y` differs from the saved coordinates.
pub(super) fn block_values_changed(y: &[f64], indices: &[usize], values: &[f64]) -> bool {
    for (&index, &value) in indices.iter().zip(values) {
        if y.get(index) != Some(&value) {
            return true;
        }
    }
    false
}

pub(super) fn algebraic_step_at_resolution(current: f64, candidate: f64) -> bool {
    candidate == current || candidate == current.next_up() || candidate == current.next_down()
}

/// Return the next halved step while at least one correction remains larger
/// than its variable's declared solver accuracy.
///
/// Once every correction is within its scaled tolerance, every later halving is
/// smaller still. The block cannot make a solution-significant state update on
/// this direction, so the caller returns it unsettled to the existing retry or
/// typed failure path instead of searching down to floating-point underflow.
pub(super) fn next_scaled_backtrack(
    current_alpha: f64,
    delta: &[f64],
    variable_scales: &[f64],
    tolerance: f64,
) -> Option<f64> {
    let (next, retry) = kernels::array_backtrack(
        delta.len(),
        current_alpha,
        delta,
        variable_scales,
        tolerance,
    )?;
    retry.then_some(next)
}
