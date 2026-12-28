//! Bounded numerical linear algebra for coordinate proposals, not rank proofs.

#[cfg(test)]
mod tests;
mod wide_registers;

pub use wide_registers::with_wide_registers;

use nalgebra::{DMatrix, DVector};

use crate::typed_program::ROUNDING_UNIT;

/// Half the digits of `Binary64` (2⁻²⁶). A row or a column this small beside
/// the matrix is low.
const HALF_PRECISION: f64 = 1.0 / (1_u64 << 26) as f64;

/// Remainders within this share of the largest are equal choices. It is far
/// above the rounding of a remainder, so rounding never decides between them,
/// and it costs nothing: any of them is as safe a pivot as the largest.
const EQUAL_REMAINDERS: f64 = 1e-6;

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
pub struct DenseStageMatrix {
    values: DMatrix<f64>,
    /// The factor each row is raised by in the correction and in the choice of
    /// columns: a power of two, and one for every row but a proven low one.
    raised: Vec<f64>,
    /// The part of the rank threshold each column is held to: a power of two,
    /// and one for every column but a proven low one.
    shares: Vec<f64>,
}

impl DenseStageMatrix {
    pub fn new(rows: usize, columns: usize, values: &[f64]) -> Result<Self, DenseBasisError> {
        if rows.checked_mul(columns) != Some(values.len()) {
            return Err(DenseBasisError::Shape);
        }
        if !values.iter().all(|x| x.is_finite()) {
            return Err(DenseBasisError::NonFinite);
        }
        Ok(Self {
            values: DMatrix::from_row_slice(rows, columns, values),
            raised: vec![1.0; rows],
            shares: vec![1.0; columns],
        })
    }

    /// Whether every entry of some row or column is small beside the matrix.
    /// The rank threshold follows the largest column, so it can swallow such a
    /// line whether it is a small term or the rounding left where terms cancel;
    /// [`Self::weigh`] tells them apart.
    pub fn has_low_lines(&self) -> bool {
        let whole = largest_column(&self.values);
        self.values.row_iter().any(|row| is_low(row.amax(), whole))
            || self
                .values
                .column_iter()
                .any(|column| is_low(column.norm(), whole))
    }

    /// Judge each low row and each low column by its own size instead of the
    /// matrix's, as far as `errors` allows: a bound on the rounding error of
    /// each entry, row by row, infinite where none is proven.
    ///
    /// The own size of a line is its entries or their error in rounding units,
    /// whichever is larger. A row is raised until that is at the size of the
    /// matrix, and a column is held to the part of the threshold that is due to
    /// it. What cancellation left therefore stays below its threshold, and a
    /// line with no proven bound is judged by the matrix.
    pub fn weigh(&mut self, errors: &[f64]) -> Result<(), DenseBasisError> {
        let (rows, columns) = self.values.shape();
        if errors.len() != rows * columns {
            return Err(DenseBasisError::Shape);
        }
        let mut units = DMatrix::from_row_slice(rows, columns, errors) / ROUNDING_UNIT;
        let whole = largest_column(&self.values);
        for row in 0..rows {
            let size = self.values.row(row).amax();
            let own = size.max(units.row(row).amax());
            if is_low(size, whole) && own < whole {
                self.raised[row] = (whole / own).log2().floor().exp2();
                units.row_mut(row).scale_mut(self.raised[row]);
            }
        }
        let weighed = self.raised_values();
        let whole = largest_column(&weighed);
        for (column, share) in self.shares.iter_mut().enumerate() {
            let size = weighed.column(column).norm();
            let own = size.max(units.column(column).norm());
            if is_low(size, whole) && own < whole {
                *share = (own / whole).log2().ceil().exp2();
            }
        }
        Ok(())
    }

    /// The matrix with its low rows raised.
    fn raised_values(&self) -> DMatrix<f64> {
        let mut values = self.values.clone();
        for (mut row, factor) in values.row_iter_mut().zip(&self.raised) {
            row *= *factor;
        }
        values
    }

    /// Minimum-norm linear correction. Singular trial points are permitted here;
    /// they never constitute a successfully selected coordinate basis.
    pub fn correction(&self, residual: &[f64]) -> Result<Vec<f64>, DenseBasisError> {
        if residual.len() != self.values.nrows() {
            return Err(DenseBasisError::Shape);
        }
        if !residual.iter().all(|x| x.is_finite()) {
            return Err(DenseBasisError::NonFinite);
        }
        if self.values.nrows() == 0 || self.values.ncols() == 0 {
            return Ok(vec![0.; self.values.ncols()]);
        }
        let weighed = residual
            .iter()
            .zip(&self.raised)
            .map(|(residual, factor)| residual * factor)
            .collect::<Vec<_>>();
        let step = minimum_norm_solve(&self.raised_values(), &weighed)?;
        if !step.iter().all(|x| x.is_finite()) {
            return Err(DenseBasisError::NonFinite);
        }
        Ok(step.as_slice().to_vec())
    }

    /// The columns left independent once a regular dependent basis is chosen
    /// from the others, or a rank error when none exists.
    ///
    /// Columns are ranked once. Those the whole matrix counts as nonzero come
    /// first; the low ones that [`Self::weigh`] proved nonzero complete a basis
    /// only where nothing else does. A small coefficient may owe its size to
    /// the point the level is at, as beside a turning point, and is then a poor
    /// choice next to a larger one.
    pub fn independent_columns(
        &self,
        choices: &[ColumnChoice],
    ) -> Result<Vec<usize>, DenseBasisError> {
        if choices.len() != self.values.ncols() || self.values.nrows() > choices.len() {
            return Err(DenseBasisError::Shape);
        }
        let mut chosen = Vec::new();
        let regular = Ranking::by_whole(self.values.clone()).complete(choices, &mut chosen)?
            || self.is_weighed()
                && Ranking::by_shares(self.raised_values(), &self.shares)
                    .complete(choices, &mut chosen)?;
        if !regular {
            return Err(DenseBasisError::Rank);
        }
        let mut free = vec![true; choices.len()];
        for column in chosen {
            free[column] = false;
        }
        Ok((0..choices.len()).filter(|&column| free[column]).collect())
    }

    fn is_weighed(&self) -> bool {
        self.raised
            .iter()
            .chain(&self.shares)
            .any(|&own| own != 1.0)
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
        if self.values.nrows() == 0 || self.values.ncols() == 0 {
            return Err(DenseBasisError::Shape);
        }
        if dependent.is_empty() || dependent.len() > self.values.ncols() {
            return Err(DenseBasisError::Shape);
        }
        let mut seen = vec![false; self.values.ncols()];
        for &column in dependent {
            let slot = seen.get_mut(column).ok_or(DenseBasisError::Shape)?;
            if std::mem::replace(slot, true) {
                return Err(DenseBasisError::Shape);
            }
        }
        let stage_scale = self.values.clone().col_piv_qr().r()[(0, 0)].abs();
        let block = DMatrix::from_fn(self.values.nrows(), dependent.len(), |r, c| {
            self.values[(r, dependent[c])]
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
            singular_threshold: threshold(&self.values, 1.0),
        })
    }
}

/// The norm of the largest column.
fn largest_column(values: &DMatrix<f64>) -> f64 {
    values.column_iter().map(|c| c.norm()).fold(0.0, f64::max)
}

/// What counts as zero in a matrix of the shape of `values` and size `scale`.
fn threshold(values: &DMatrix<f64>, scale: f64) -> f64 {
    values.nrows().max(values.ncols()) as f64 * f64::EPSILON * scale
}

/// `-pinv(A) * residual` from a thin SVD, truncating singular values at or
/// below [`threshold`] of the largest. faer runs sequentially here
/// (no parallel backend is enabled), so the result is deterministic.
#[cfg(kani)]
fn minimum_norm_solve(
    values: &DMatrix<f64>,
    residual: &[f64],
) -> Result<DVector<f64>, DenseBasisError> {
    // Kani cannot build faer (global assembly in pulp); the proof build
    // keeps the nalgebra pseudo-inverse this step replaced.
    let svd = nalgebra::linalg::SVD::try_new(values.clone(), true, true, f64::EPSILON, 4096)
        .ok_or(DenseBasisError::Decomposition)?;
    let least = threshold(values, svd.singular_values.amax());
    svd.solve(&(-DVector::from_column_slice(residual)), least)
        .map_err(|_| DenseBasisError::Decomposition)
}

#[cfg(not(kani))]
fn minimum_norm_solve(
    values: &DMatrix<f64>,
    residual: &[f64],
) -> Result<DVector<f64>, DenseBasisError> {
    let (rows, columns) = values.shape();
    let matrix = faer::Mat::<f64>::from_fn(rows, columns, |r, c| values[(r, c)]);
    let svd =
        with_wide_registers(|| matrix.thin_svd()).map_err(|_| DenseBasisError::Decomposition)?;
    let (u, s, v) = (svd.U(), svd.S().column_vector(), svd.V());
    let largest = (0..s.nrows()).map(|k| s[k].abs()).fold(0.0, f64::max);
    let least = threshold(values, largest);
    let mut step = DVector::zeros(columns);
    for k in 0..s.nrows() {
        if s[k] <= least {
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

/// One way of telling a nonzero column remainder from rounding.
struct Ranking {
    values: DMatrix<f64>,
    /// What a remainder of each column has to exceed.
    limits: Vec<f64>,
    /// The size each column is brought to in the final rank check.
    shares: Vec<f64>,
}

impl Ranking {
    /// Every column is held to the size of the whole matrix.
    fn by_whole(values: DMatrix<f64>) -> Self {
        let shares = vec![1.0; values.ncols()];
        Self::by_shares(values, &shares)
    }

    /// Every column is held to its share of that size.
    fn by_shares(values: DMatrix<f64>, shares: &[f64]) -> Self {
        let whole = threshold(&values, largest_column(&values));
        Self {
            limits: shares.iter().map(|share| whole * share).collect(),
            shares: shares.to_vec(),
            values,
        }
    }

    /// Extend `chosen`, in the order of choice, by reorthogonalized pivoting:
    /// the required columns, then each preference group. Returns whether it is
    /// now a regular basis that holds every required column.
    fn complete(
        &self,
        choices: &[ColumnChoice],
        chosen: &mut Vec<usize>,
    ) -> Result<bool, DenseBasisError> {
        let mut basis = Basis::default();
        for &column in chosen.iter() {
            if !basis.append(self.remainder(column, &basis), self.limits[column])? {
                return Ok(false);
            }
        }
        for (column, choice) in choices.iter().enumerate() {
            if *choice != ColumnChoice::Dependent || chosen.contains(&column) {
                continue;
            }
            if !basis.append(self.remainder(column, &basis), self.limits[column])? {
                return Ok(false);
            }
            chosen.push(column);
        }
        let priorities = choices
            .iter()
            .filter_map(|c| match c {
                ColumnChoice::Eligible(priority) => Some(*priority),
                _ => None,
            })
            .collect::<std::collections::BTreeSet<_>>();
        for priority in priorities {
            self.choose_group(choices, priority, &mut basis, chosen)?;
        }
        Ok(chosen.len() == self.values.nrows() && self.is_full_column_rank(chosen))
    }

    fn remainder(&self, column: usize, basis: &Basis) -> Remainder {
        Remainder::of(self.values.column(column).into_owned()).against(basis)
    }

    fn choose_group(
        &self,
        choices: &[ColumnChoice],
        priority: u8,
        basis: &mut Basis,
        chosen: &mut Vec<usize>,
    ) -> Result<(), DenseBasisError> {
        let mut remaining = choices
            .iter()
            .enumerate()
            .filter(|&(column, choice)| {
                *choice == ColumnChoice::Eligible(priority) && !chosen.contains(&column)
            })
            .map(|(column, _)| {
                let vector = self.remainder(column, basis);
                (column, vector.vector.norm(), vector)
            })
            .collect::<Vec<_>>();
        while chosen.len() < self.values.nrows() {
            let Some(index) = largest_remainder(&remaining, &self.limits) else {
                break;
            };
            let (column, _, vector) = remaining.swap_remove(index);
            if !basis.append(vector.against(basis), self.limits[column])? {
                continue;
            }
            chosen.push(column);
            let (direction, support) = basis.last();
            for (_, norm, vector) in &mut remaining {
                vector.subtract_direction(direction, support, norm);
            }
        }
        Ok(())
    }

    /// Confirm the chosen columns span their own count. Column-pivoted QR is
    /// rank revealing: the pivot ordering places the pivot magnitudes on the
    /// diagonal in descending order, so the leading entry is the block's largest
    /// and sets the scale. The block is full rank exactly when every pivot clears
    /// the leading-pivot-scaled threshold, the same acceptance the spectral-norm
    /// rank test applied, without computing a full singular value decomposition.
    fn is_full_column_rank(&self, chosen: &[usize]) -> bool {
        if chosen.is_empty() {
            return true;
        }
        let mut chosen = chosen.to_vec();
        chosen.sort_unstable();
        let block = DMatrix::from_fn(self.values.nrows(), chosen.len(), |r, c| {
            self.values[(r, chosen[c])] / self.shares[chosen[c]]
        });
        let least = |r: &DMatrix<f64>| threshold(&block, r[(0, 0)].abs());
        let r = block.clone().col_piv_qr().r();
        (0..chosen.len()).all(|index| r[(index, index)].abs() > least(&r))
    }
}

/// Whether a line of a matrix whose largest column is `whole` is low. A zero
/// line has no size to be judged by.
fn is_low(size: f64, whole: f64) -> bool {
    0.0 < size && size <= HALF_PRECISION * whole
}

/// The position of the largest remainder above the limit of its column. Of
/// equal ones ([`EQUAL_REMAINDERS`]) the last column is taken. Columns are in
/// declaration order and a taken column is reconstructed, so among equal
/// choices the value declared first stays a state.
fn largest_remainder(remaining: &[(usize, f64, Remainder)], limits: &[f64]) -> Option<usize> {
    let above = || {
        remaining
            .iter()
            .enumerate()
            .map(|(index, &(column, norm, _))| (index, column, norm))
            .filter(|&(_, column, norm)| norm > limits[column])
    };
    let largest = above().map(|(_, _, norm)| norm).fold(0.0, f64::max);
    above()
        .filter(|&(_, _, norm)| norm >= largest * (1.0 - EQUAL_REMAINDERS))
        .max_by_key(|&(_, column, _)| column)
        .map(|(index, _, _)| index)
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

    /// Append the direction of `vector`, unless it is within `limit` of zero.
    fn append(&mut self, vector: Remainder, limit: f64) -> Result<bool, DenseBasisError> {
        let norm = vector.vector.norm();
        if !norm.is_finite() {
            return Err(DenseBasisError::NonFinite);
        }
        if norm <= limit {
            return Ok(false);
        }
        self.directions.push(vector.vector / norm);
        self.supports.push(vector.support);
        Ok(true)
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
