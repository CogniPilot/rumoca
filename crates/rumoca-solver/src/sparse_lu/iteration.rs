//! LU of the iteration matrix `I - h J` with or without a structural pattern.
//!
//! The structure is the state-Jacobian pattern plus the diagonal, fixed for the
//! life of one `initialize`, so `rumoca_solver`'s pattern-keyed LU computes the
//! symbolic factorization once and refactors numerically only when `I - h J`
//! changes (a Jacobian refresh or a new step).

use super::{SparseLuSystem, panels};
use rumoca_eval_solve::linalg::{DenseLu, DenseMatrix};

fn shifted(row: usize, column: usize, step: f64, value: f64) -> f64 {
    panels::array_shifted_entry(row == column, step, value).expect("scalar shifted coefficient")
}

/// Dense workspace for components that supply no structural pattern.
#[derive(Default)]
pub struct DenseIterationLu {
    factors: Option<(usize, DenseLu)>,
}

impl DenseIterationLu {
    /// Factor a shifted, row-major Jacobian without constructing another copy.
    pub fn factor(&mut self, jacobian: &[f64], width: usize, step: f64) -> bool {
        if width.checked_mul(width) != Some(jacobian.len()) {
            self.factors = None;
            return false;
        }
        let entry = |row, column| shifted(row, column, step, jacobian[row * width + column]);
        if let Some((n, lu)) = &mut self.factors
            && *n == width
        {
            return lu.refactor_with(entry);
        }
        let lu = DenseMatrix::from_fn(width, width, entry).lu();
        let valid = lu.is_invertible();
        self.factors = Some((width, lu));
        valid
    }

    /// A failed attempt invalidates all previous factors.
    pub fn solve_into(&self, rhs: &[f64], out: &mut [f64]) {
        out.copy_from_slice(rhs);
        if !self
            .factors
            .as_ref()
            .is_some_and(|(_, lu)| lu.solve_mut(out))
        {
            out.fill(f64::NAN);
        }
    }
}

/// Sparse factors of a shifted Jacobian, reusable across numerical trials.
pub struct SparseIterationLu {
    system: SparseLuSystem,
    /// Jacobian entry of each stored value of `system`; zero on a structural
    /// diagonal that is not in the pattern.
    jacobian: Box<[f64]>,
    /// Storage index of each pattern entry, per state column, in the pattern's
    /// row order.
    slots: Box<[Box<[usize]>]>,
    factored: bool,
}

impl SparseIterationLu {
    /// Prepare `I - h J` for `pattern` (structural rows of each state column).
    /// `None` when the structure is rejected; the caller keeps the dense LU.
    #[must_use]
    pub fn new(width: usize, pattern: &[Vec<usize>]) -> Option<Self> {
        if width == 0 || pattern.len() != width || pattern.iter().flatten().any(|row| *row >= width)
        {
            return None;
        }
        let entries = pattern
            .iter()
            .enumerate()
            .flat_map(|(column, rows)| rows.iter().map(move |&row| (row, column)));
        let diagonal = (0..width).map(|index| (index, index));
        let system = SparseLuSystem::new(width, entries.chain(diagonal))?;
        let slots = pattern
            .iter()
            .enumerate()
            .map(|(column, rows)| {
                rows.iter()
                    .map(|&row| system.position(row, column))
                    .collect::<Option<Box<[usize]>>>()
            })
            .collect::<Option<Box<[_]>>>()?;
        Some(Self {
            jacobian: vec![0.0; system.coordinates().len()].into_boxed_slice(),
            system,
            slots,
            factored: false,
        })
    }

    /// The assembled Jacobian before the identity shift. Each stored
    /// (row, column, value) appears once, including structural diagonal zeros.
    pub fn jacobian_entries(&self) -> impl Iterator<Item = (usize, usize, f64)> + '_ {
        self.system
            .coordinates()
            .iter()
            .zip(&self.jacobian)
            .map(|(&(row, column), &value)| (row, column, value))
    }

    /// Clear the Jacobian before a refresh.
    pub fn clear(&mut self) {
        self.jacobian.fill(0.0);
        self.factored = false;
    }

    /// Write the structural rows of one Jacobian column from a directional
    /// derivative, as `scatter_column` does for the dense matrix.
    pub fn scatter_column(&mut self, state_column: usize, derivative: &[f64]) {
        let coordinates = self.system.coordinates();
        for &slot in &self.slots[state_column] {
            self.jacobian[slot] = derivative[coordinates[slot].0];
        }
        self.factored = false;
    }

    /// Factor `I - h J`. Returns `false` when the numeric factorization fails.
    pub fn factor(&mut self, step: f64) -> bool {
        let jacobian = &self.jacobian;
        self.system
            .fill(|index, row, column| shifted(row, column, step, jacobian[index]));
        self.factored = self.system.refactor_if_changed();
        self.factored
    }

    /// Solve `(I - h J) x = rhs` with the last successful factors; every entry
    /// of `out` is NaN when there are none.
    pub fn solve_into(&mut self, rhs: &[f64], out: &mut [f64]) {
        out.copy_from_slice(rhs);
        if !(self.factored && self.system.solve_in_place(out)) {
            out.fill(f64::NAN);
        }
    }

    /// Numeric factorizations attempted, excluding exact cache hits.
    #[must_use]
    pub fn factorizations(&self) -> u64 {
        self.system.factorizations
    }

    /// Stored entries of `I - h J`: the pattern plus the diagonal.
    #[must_use]
    pub fn stored_entries(&self) -> usize {
        self.system.coordinates().len()
    }
}
