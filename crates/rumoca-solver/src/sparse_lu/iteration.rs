//! LU of the iteration matrix `I - h J` with or without a structural pattern.
//!
//! The structural pattern and scatter map survive every Jacobian refresh.
//! A compact view may be shared by products and solves between refreshes.

#[cfg(test)]
mod tests;

use super::{BandFactors, Factors, SparseLuSystem, panels, symbolic::Pattern};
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

struct FrozenJacobian {
    // Modelica coordinates are one based. A full view can borrow the
    // structural values until a scatter or clear invalidates the view.
    rows: Box<[i64]>,
    columns: Box<[i64]>,
    compact: Option<Box<[f64]>>,
    band: Option<SparseLuSystem>,
}

impl FrozenJacobian {
    // A subsequence of the validated dense CSC coordinates, including the
    // whole diagonal. Never change the ordering used for partial pivoting.
    fn band(n: usize, coordinates: Vec<(usize, usize)>) -> Option<SparseLuSystem> {
        let band = BandFactors::try_new(Pattern::in_order(n, &coordinates)).ok()?;
        band.preserves_order()
            .then(|| SparseLuSystem::with_factors(n, coordinates, Factors::Band(Box::new(band))))
    }
}

/// Sparse factors of a shifted Jacobian, reusable across numerical trials.
pub struct SparseIterationLu {
    system: SparseLuSystem,
    /// Jacobian entry of each stored value of `system`; zero on a structural
    /// diagonal that is not in the pattern.
    jacobian: Box<[f64]>,
    /// A full column already has the derivative vector's order.
    slots: Option<Box<[Box<[usize]>]>>,
    active: Option<FrozenJacobian>,
    factorizations: u64,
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
        let diagonal = pattern
            .iter()
            .enumerate()
            .filter_map(|(i, rows)| (!rows.contains(&i)).then_some((i, i)));
        let system = SparseLuSystem::new(width, entries.chain(diagonal))?;
        // Test the original structural rows, not the coordinates augmented
        // with the identity. A missing diagonal can belong to another seed.
        let slots = if pattern.iter().all(|rows| rows.iter().copied().eq(0..width)) {
            None
        } else {
            Some(Self::scatter_slots(&system, pattern)?)
        };
        Some(Self {
            jacobian: vec![0.0; system.coordinates().len()].into_boxed_slice(),
            system,
            slots,
            active: None,
            factorizations: 0,
            factored: false,
        })
    }

    fn scatter_slots(
        system: &SparseLuSystem,
        pattern: &[Vec<usize>],
    ) -> Option<Box<[Box<[usize]>]>> {
        pattern
            .iter()
            .enumerate()
            .map(|(column, rows)| {
                rows.iter()
                    .map(|&row| system.position(row, column))
                    .collect::<Option<Box<[usize]>>>()
            })
            .collect()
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

    /// Freeze an assembled Jacobian before factorization. Retain the diagonal
    /// for the identity shift. Compact only when each product can skip at
    /// least half the slots. A subsequent write invalidates both views.
    pub(crate) fn prepare_repeated_solve(&mut self) {
        if self.active.is_some() || self.factored {
            return;
        }
        let entries = || {
            self.jacobian_entries()
                .filter(|&(i, j, a)| i == j || a != 0.0)
        };
        let count = entries().count();
        let compact = count <= self.stored_entries() / 2;
        let capacity = if compact {
            count
        } else {
            self.stored_entries()
        };
        let mut rows = Vec::with_capacity(capacity);
        let mut columns = Vec::with_capacity(capacity);
        let mut values = compact.then(|| Vec::with_capacity(capacity));
        for (i, j, a) in self.jacobian_entries() {
            if compact && i != j && a == 0.0 {
                continue;
            }
            if let Some(storage) = &mut values {
                storage.push(a);
            }
            rows.push(i as i64 + 1);
            columns.push(j as i64 + 1);
        }
        let band = if compact && matches!(self.system.factors, Factors::Dense(_)) {
            FrozenJacobian::band(
                self.system.dimension,
                entries().map(|(i, j, _)| (i, j)).collect(),
            )
        } else {
            None
        };
        self.active = Some(FrozenJacobian {
            rows: rows.into_boxed_slice(),
            columns: columns.into_boxed_slice(),
            compact: values.map(Vec::into_boxed_slice),
            band,
        });
    }

    /// Matched one-based coordinates and numerical values for Modelica calls.
    pub(crate) fn modelica_entries(&self) -> Option<(&[i64], &[i64], &[f64])> {
        let active = self.active.as_ref()?;
        Some((
            &active.rows,
            &active.columns,
            active.compact.as_deref().unwrap_or(&self.jacobian),
        ))
    }

    /// Clear the Jacobian before a refresh.
    pub fn clear(&mut self) {
        self.jacobian.fill(0.0);
        self.active = None;
        self.factored = false;
    }

    /// Write the structural rows of one Jacobian column from a directional
    /// derivative, as `scatter_column` does for the dense matrix.
    pub fn scatter_column(&mut self, state_column: usize, derivative: &[f64]) {
        if let Some(slots) = &self.slots {
            let coordinates = self.system.coordinates();
            for &slot in &slots[state_column] {
                self.jacobian[slot] = derivative[coordinates[slot].0];
            }
        } else {
            let n = self.system.dimension;
            let start = n * state_column;
            self.jacobian[start..start + n].copy_from_slice(&derivative[..n]);
        }
        self.active = None;
        self.factored = false;
    }

    /// Factor `I - h J`. Returns `false` when the numeric factorization fails.
    pub fn factor(&mut self, step: f64) -> bool {
        let system = match &mut self.active {
            Some(FrozenJacobian {
                compact: Some(entries),
                band: Some(band),
                ..
            }) => {
                band.fill(|index, row, column| shifted(row, column, step, entries[index]));
                band
            }
            _ => {
                self.system
                    .fill(|index, row, column| shifted(row, column, step, self.jacobian[index]));
                &mut self.system
            }
        };
        let before = system.factorizations;
        self.factored = system.refactor_if_changed();
        self.factorizations += system.factorizations - before;
        self.factored
    }

    /// Solve `(I - h J) x = rhs` with the last successful factors; every entry
    /// of `out` is NaN when there are none.
    pub fn solve_into(&mut self, rhs: &[f64], out: &mut [f64]) {
        out.copy_from_slice(rhs);
        if !self.solve_in_place(out) {
            out.fill(f64::NAN);
        }
    }

    /// Use an already populated work vector for the current factorization.
    pub fn solve_in_place(&self, out: &mut [f64]) -> bool {
        let system = self
            .active
            .as_ref()
            .and_then(|a| a.band.as_ref())
            .unwrap_or(&self.system);
        self.factored && system.solve_in_place(out)
    }

    /// Numeric factorizations attempted, excluding exact cache hits.
    #[must_use]
    pub fn factorizations(&self) -> u64 {
        self.factorizations
    }

    /// Stored entries of `I - h J`: the pattern plus the diagonal.
    #[must_use]
    pub fn stored_entries(&self) -> usize {
        self.system.coordinates().len()
    }
}
