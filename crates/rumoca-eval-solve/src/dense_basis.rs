//! Bounded numerical linear algebra for coordinate proposals, not rank proofs.

#[cfg(test)]
mod tests;

use nalgebra::{DMatrix, DVector};

/// Column policy supplied by the semantic owner. Higher priorities remain free
/// when a lower-priority regular dependent basis exists.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ColumnChoice {
    Dependent,
    Eligible(u8),
    Independent,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DenseBasisError {
    Shape,
    NonFinite,
    Decomposition,
    Rank,
}

/// Reciprocal conditioning of a set of dependent columns measured against the
/// full stage's pivot scale, paired with the singular threshold the rank test
/// rejects.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct DependentConditioning {
    /// The smallest column-pivoted pivot of the dependent columns divided by
    /// the largest column-pivoted pivot of the whole stage. It falls to zero as
    /// a dependent reconstruction column collapses relative to the stage.
    pub rcond: f64,
    /// `max(rows, cols) * EPSILON`: the relative pivot boundary
    /// [`DenseStageMatrix::independent_columns`] applies. An `rcond` at or below
    /// this is the rank loss the column-pivoted QR test rejects.
    pub singular_threshold: f64,
}

/// Finite numerical payload, materialized only at the evaluation boundary.
pub struct DenseStageMatrix(DMatrix<f64>);

impl DenseStageMatrix {
    pub fn new(rows: usize, columns: usize, values: &[f64]) -> Result<Self, DenseBasisError> {
        if rows.checked_mul(columns) != Some(values.len()) {
            return Err(DenseBasisError::Shape);
        }
        if !values.iter().all(|x| x.is_finite()) {
            return Err(DenseBasisError::NonFinite);
        }
        Ok(Self(DMatrix::from_row_slice(rows, columns, values)))
    }

    /// Minimum-norm linear correction. Singular trial points are permitted here;
    /// they never constitute a successfully selected coordinate basis.
    pub fn correction(&self, residual: &[f64]) -> Result<Vec<f64>, DenseBasisError> {
        if residual.len() != self.0.nrows() {
            return Err(DenseBasisError::Shape);
        }
        if !residual.iter().all(|x| x.is_finite()) {
            return Err(DenseBasisError::NonFinite);
        }
        if self.0.nrows() == 0 || self.0.ncols() == 0 {
            return Ok(vec![0.; self.0.ncols()]);
        }
        let step = self.minimum_norm_solve(residual)?;
        if !step.iter().all(|x| x.is_finite()) {
            return Err(DenseBasisError::NonFinite);
        }
        Ok(step.as_slice().to_vec())
    }

    /// `-pinv(A) * residual` from a thin SVD, truncating singular values at or
    /// below [`Self::threshold`] of the largest. faer runs sequentially here
    /// (no parallel backend is enabled), so the result is deterministic.
    #[cfg(kani)]
    fn minimum_norm_solve(&self, residual: &[f64]) -> Result<DVector<f64>, DenseBasisError> {
        // Kani cannot build faer (global assembly in pulp); the proof build
        // keeps the nalgebra pseudo-inverse this step replaced.
        let svd = nalgebra::linalg::SVD::try_new(self.0.clone(), true, true, f64::EPSILON, 4096)
            .ok_or(DenseBasisError::Decomposition)?;
        let threshold = self.threshold(svd.singular_values.amax());
        svd.solve(&(-DVector::from_column_slice(residual)), threshold)
            .map_err(|_| DenseBasisError::Decomposition)
    }

    #[cfg(not(kani))]
    fn minimum_norm_solve(&self, residual: &[f64]) -> Result<DVector<f64>, DenseBasisError> {
        let (rows, columns) = self.0.shape();
        let matrix = faer::Mat::<f64>::from_fn(rows, columns, |r, c| self.0[(r, c)]);
        let svd = matrix
            .thin_svd()
            .map_err(|_| DenseBasisError::Decomposition)?;
        let (u, s, v) = (svd.U(), svd.S().column_vector(), svd.V());
        let largest = (0..s.nrows()).map(|k| s[k].abs()).fold(0.0, f64::max);
        let threshold = self.threshold(largest);
        let mut step = DVector::zeros(columns);
        for k in 0..s.nrows() {
            if s[k] <= threshold {
                continue;
            }
            let projection: f64 = (0..rows).map(|r| u[(r, k)] * -residual[r]).sum();
            let weight = projection / s[k];
            for c in 0..columns {
                step[c] += v[(c, k)] * weight;
            }
        }
        Ok(step)
    }

    /// Choose a complete dependent basis and return its independent complement.
    /// Reorthogonalized pivoting respects required columns and preference groups.
    pub fn independent_columns(
        &self,
        choices: &[ColumnChoice],
    ) -> Result<Vec<usize>, DenseBasisError> {
        if choices.len() != self.0.ncols() || self.0.nrows() > choices.len() {
            return Err(DenseBasisError::Shape);
        }
        let mut basis = Basis::default();
        let mut selected = vec![false; choices.len()];
        let scale = (0..self.0.ncols())
            .map(|c| self.0.column(c).norm())
            .fold(0., f64::max);
        let threshold = self.threshold(scale);
        for (column, choice) in choices.iter().enumerate() {
            if *choice == ColumnChoice::Dependent {
                let vector = Remainder::of(self.0.column(column).into_owned()).against(&basis);
                basis.append(vector, threshold)?;
                selected[column] = true;
            }
        }
        let priorities = choices
            .iter()
            .filter_map(|c| match c {
                ColumnChoice::Eligible(priority) => Some(*priority),
                _ => None,
            })
            .collect::<std::collections::BTreeSet<_>>();
        for priority in priorities {
            self.select_group(choices, priority, threshold, &mut basis, &mut selected)?;
        }
        if basis.directions.len() != self.0.nrows() {
            return Err(DenseBasisError::Rank);
        }
        let dependent = (0..choices.len())
            .filter(|&c| selected[c])
            .collect::<Vec<_>>();
        if !dependent.is_empty() {
            let matrix = DMatrix::from_fn(self.0.nrows(), dependent.len(), |r, c| {
                self.0[(r, dependent[c])]
            });
            if !self.is_full_column_rank(matrix) {
                return Err(DenseBasisError::Rank);
            }
        }
        Ok((0..choices.len()).filter(|&c| !selected[c]).collect())
    }

    fn select_group(
        &self,
        choices: &[ColumnChoice],
        priority: u8,
        threshold: f64,
        basis: &mut Basis,
        selected: &mut [bool],
    ) -> Result<(), DenseBasisError> {
        let mut remaining = choices
            .iter()
            .enumerate()
            .filter(|&(column, choice)| {
                !selected[column] && *choice == ColumnChoice::Eligible(priority)
            })
            .map(|(column, _)| {
                let vector = Remainder::of(self.0.column(column).into_owned()).against(basis);
                (column, vector.vector.norm(), vector)
            })
            .collect::<Vec<_>>();
        while basis.directions.len() < self.0.nrows() {
            let Some((index, norm)) = largest_remainder(&remaining) else {
                break;
            };
            if norm <= threshold {
                break;
            }
            let (column, _, vector) = remaining.swap_remove(index);
            basis.append(vector.against(basis), threshold)?;
            selected[column] = true;
            let (direction, support) = basis.last();
            for (_, norm, vector) in &mut remaining {
                vector.subtract_direction(direction, support, norm);
            }
        }
        Ok(())
    }

    /// Confirm a square dependent block spans its own column count. Column-pivoted
    /// QR is rank revealing: the pivot ordering places the pivot magnitudes on the
    /// diagonal in descending order, so the leading entry is the block's largest
    /// and sets the scale. The block is full rank exactly when every pivot clears
    /// the leading-pivot-scaled threshold, the same acceptance the spectral-norm
    /// rank test applied, without computing a full singular value decomposition.
    fn is_full_column_rank(&self, matrix: DMatrix<f64>) -> bool {
        let columns = matrix.ncols();
        let r = matrix.col_piv_qr().r();
        let threshold = self.threshold(r[(0, 0)].abs());
        (0..columns).all(|index| r[(index, index)].abs() > threshold)
    }

    /// Reciprocal conditioning of the `dependent` columns of this stage,
    /// measured against the whole stage's pivot scale. The stage's
    /// column-pivoted QR sets the scale: its leading pivot `r[(0, 0)]` is the
    /// largest column magnitude across every column, dependent and independent.
    /// The dependent submatrix has its own column-pivoted QR whose smallest
    /// diagonal pivot is the reconstruction's weakest direction. Their ratio
    /// estimates `1/cond` in the same relative pivot scale
    /// `is_full_column_rank` applies, so `rcond <= singular_threshold`
    /// is exactly the rank loss the acceptance rejects. Measuring the dependent
    /// pivot against the full stage rather than the submatrix's own leading
    /// pivot is what lets a single-column reconstruction chart register as
    /// folding: a lone dependent column that collapses toward zero has a
    /// unit within-block ratio but a vanishing ratio against the stage.
    pub fn dependent_conditioning(
        &self,
        dependent: &[usize],
    ) -> Result<DependentConditioning, DenseBasisError> {
        if self.0.nrows() == 0 || self.0.ncols() == 0 {
            return Err(DenseBasisError::Shape);
        }
        if dependent.is_empty() || dependent.len() > self.0.ncols() {
            return Err(DenseBasisError::Shape);
        }
        let mut seen = vec![false; self.0.ncols()];
        for &column in dependent {
            let slot = seen.get_mut(column).ok_or(DenseBasisError::Shape)?;
            if std::mem::replace(slot, true) {
                return Err(DenseBasisError::Shape);
            }
        }
        let stage_scale = self.0.clone().col_piv_qr().r()[(0, 0)].abs();
        let block = DMatrix::from_fn(self.0.nrows(), dependent.len(), |r, c| {
            self.0[(r, dependent[c])]
        });
        let pivots = block.nrows().min(block.ncols());
        let block_r = block.col_piv_qr().r();
        let smallest = (0..pivots)
            .map(|index| block_r[(index, index)].abs())
            .fold(f64::INFINITY, f64::min);
        let rcond = if stage_scale > 0.0 && smallest.is_finite() {
            smallest / stage_scale
        } else {
            0.0
        };
        Ok(DependentConditioning {
            rcond,
            singular_threshold: self.threshold(1.0),
        })
    }

    fn threshold(&self, scale: f64) -> f64 {
        self.0.nrows().max(self.0.ncols()) as f64 * f64::EPSILON * scale
    }
}

fn largest_remainder(remaining: &[(usize, f64, Remainder)]) -> Option<(usize, f64)> {
    let mut best = None;
    for (index, &(_, norm, _)) in remaining.iter().enumerate() {
        if best.is_none_or(|(_, previous)| norm > previous) {
            best = Some((index, norm));
        }
    }
    best
}

/// The rows a vector may be nonzero in: a superset of its nonzero entries.
/// Two vectors with disjoint supports have an exactly zero dot product, so
/// orthogonalizing one against the other changes nothing and is skipped.
#[derive(Clone, Default)]
struct Support(Vec<u64>);

impl Support {
    fn of(vector: &DVector<f64>) -> Self {
        let mut words = vec![0; vector.len().div_ceil(64)];
        for (row, value) in vector.iter().enumerate() {
            if *value != 0. {
                words[row / 64] |= 1 << (row % 64);
            }
        }
        Self(words)
    }

    fn meets(&self, other: &Self) -> bool {
        self.0.iter().zip(&other.0).any(|(a, b)| a & b != 0)
    }

    fn absorb(&mut self, other: &Self) {
        for (a, b) in self.0.iter_mut().zip(&other.0) {
            *a |= b;
        }
    }
}

/// An orthonormal basis with each direction's support.
#[derive(Default)]
struct Basis {
    directions: Vec<DVector<f64>>,
    supports: Vec<Support>,
}

impl Basis {
    fn last(&self) -> (&DVector<f64>, &Support) {
        (
            self.directions.last().expect("appended basis direction"),
            self.supports.last().expect("appended basis support"),
        )
    }

    fn append(&mut self, vector: Remainder, threshold: f64) -> Result<(), DenseBasisError> {
        let norm = vector.vector.norm();
        if !norm.is_finite() {
            return Err(DenseBasisError::NonFinite);
        }
        if norm <= threshold {
            return Err(DenseBasisError::Rank);
        }
        self.directions.push(vector.vector / norm);
        self.supports.push(vector.support);
        Ok(())
    }
}

/// A vector being orthogonalized, with its support.
struct Remainder {
    vector: DVector<f64>,
    support: Support,
}

impl Remainder {
    fn of(vector: DVector<f64>) -> Self {
        let support = Support::of(&vector);
        Self { vector, support }
    }

    /// Twice-iterated Gram-Schmidt against every direction of `basis`.
    fn against(mut self, basis: &Basis) -> Self {
        for _ in 0..2 {
            for (direction, support) in basis.directions.iter().zip(&basis.supports) {
                self.project_out(direction, support);
            }
        }
        self
    }

    /// Remove `direction` twice, refreshing `norm` when the vector can change.
    fn subtract_direction(&mut self, direction: &DVector<f64>, support: &Support, norm: &mut f64) {
        if self.project_out(direction, support) {
            self.project_out(direction, support);
            *norm = self.vector.norm();
        }
    }

    /// One Gram-Schmidt step against `direction`, skipped when the supports
    /// are disjoint, where the dot product is exactly zero.
    fn project_out(&mut self, direction: &DVector<f64>, support: &Support) -> bool {
        if !self.support.meets(support) {
            return false;
        }
        self.vector
            .axpy(-direction.dot(&self.vector), direction, 1.);
        self.support.absorb(support);
        true
    }
}
