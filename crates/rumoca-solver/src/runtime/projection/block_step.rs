//! Saving and restoring a block's coordinates around a trial step, and the
//! step-size rules of its backtracking line search.

use super::{RuntimeSolveError, scaled_tolerance};

/// A projection can write only its own coordinates. Evaluators see the
/// whole trial point read-only. Every exit restores the saved bits unless
/// the caller consumes the trial to accept the point.
pub(super) struct BlockTrial<'a> {
    y: &'a mut [f64],
    indices: &'a [usize],
    saved: Saved,
}

enum Saved {
    Single([f64; 1]),
    Multiple(Vec<f64>),
    Committed,
}

impl Saved {
    fn values(&self) -> &[f64] {
        match self {
            Self::Single(values) => values,
            Self::Multiple(values) => values,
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
        let saved = match indices {
            [index] => Saved::Single([read(index)?]),
            _ => {
                let mut values = Vec::with_capacity(indices.len());
                for index in indices {
                    values.push(read(index)?);
                }
                Saved::Multiple(values)
            }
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

    pub(super) fn commit(mut self) {
        self.saved = Saved::Committed;
    }
}

impl Drop for BlockTrial<'_> {
    fn drop(&mut self) {
        restore_block_values(self.y, self.indices, self.saved.values());
    }
}

/// The values of `indices` in `y`; an index outside `y` holds NaN and is never
/// restored.
pub(super) fn block_values(y: &[f64], indices: &[usize]) -> Vec<f64> {
    indices
        .iter()
        .map(|&index| y.get(index).copied().unwrap_or(f64::NAN))
        .collect()
}

/// Restore the values [`block_values`] saved.
pub(super) fn restore_block_values(y: &mut [f64], indices: &[usize], values: &[f64]) {
    for (&index, &value) in indices.iter().zip(values) {
        if let Some(slot) = y.get_mut(index) {
            *slot = value;
        }
    }
}

/// Whether `y` differs from the values [`block_values`] saved.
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
    let next_alpha = current_alpha * 0.5;
    if !(next_alpha > 0.0 && next_alpha < current_alpha) || delta.len() != variable_scales.len() {
        return None;
    }
    delta
        .iter()
        .copied()
        .zip(variable_scales.iter().copied())
        .any(|(correction, scale)| {
            (next_alpha * correction).abs() > scaled_tolerance(tolerance, scale)
        })
        .then_some(next_alpha)
}
