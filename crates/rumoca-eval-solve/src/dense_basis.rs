//! Bounded numerical linear algebra for coordinate proposals, not rank proofs.

#[cfg(test)]
mod tests;
use crate::linalg::{DenseMatrix, ThinSvd, arrays, qr_pivots};
use crate::typed_program::ROUNDING_UNIT;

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
    values: DenseMatrix,
    /// The factor each row is raised by in the correction and in the choice of
    /// columns: a power of two, and one for every row but a proven low one.
    raised: Vec<f64>,
    /// The part of the rank threshold each column is held to: a power of two,
    /// and one for every column but a proven low one.
    shares: Vec<f64>,
    /// Present only when the current evidence supports scaling.
    weighted: Option<DenseMatrix>,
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
            values: DenseMatrix::from_row_slice(rows, columns, values),
            raised: vec![1.0; rows],
            shares: vec![1.0; columns],
            weighted: None,
        })
    }

    /// Whether every entry of some row or column is small beside the matrix.
    /// The rank threshold follows the largest column, so it can swallow such a
    /// line whether it is a small term or the rounding left where terms cancel;
    /// [`Self::weigh`] tells them apart.
    pub fn has_low_lines(&self) -> bool {
        arrays::array_has_low_lines(self.values.shape(), self.values.as_slice())
            .expect("stage matrix has a checked shape")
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
        let mut weighted = DenseMatrix::from_row_slice(rows, columns, errors);
        let changed = arrays::array_weights(
            self.values.shape(),
            self.values.as_slice(),
            weighted.as_mut_slice(),
            ROUNDING_UNIT,
            &mut self.raised,
            &mut self.shares,
        )
        .ok_or(DenseBasisError::Shape)?;
        self.weighted = changed.then_some(weighted);
        Ok(())
    }

    fn raised_values(&self) -> DenseMatrix {
        self.weighted.as_ref().unwrap_or(&self.values).clone()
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
        let mut weighed = residual.to_vec();
        arrays::array_correction_rhs(weighed.len(), &mut weighed, &self.raised)
            .ok_or(DenseBasisError::Shape)?;
        let svd = ThinSvd::new(self.raised_values()).ok_or(DenseBasisError::Decomposition)?;
        let least = arrays::array_correction_cutoff(
            self.values.shape(),
            self.values.as_slice(),
            svd.singular_values(),
            f64::EPSILON,
        )
        .ok_or(DenseBasisError::Shape)?;
        let step = svd
            .solve(&weighed, least)
            .ok_or(DenseBasisError::Decomposition)?;
        if !step.iter().all(|x| x.is_finite()) {
            return Err(DenseBasisError::NonFinite);
        }
        Ok(step)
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
        let policy = choices
            .iter()
            .map(|choice| match *choice {
                ColumnChoice::Dependent => -1,
                ColumnChoice::Independent => 0,
                ColumnChoice::Eligible(group) => i64::from(group) + 1,
            })
            .collect::<Vec<_>>();
        let weighted = self.weighted.as_ref().unwrap_or(&self.values);
        let mut free = vec![false; choices.len()];
        let (finite, accepted) = arrays::array_independent(
            self.values.shape(),
            self.values.as_slice(),
            weighted.as_slice(),
            &self.shares,
            &policy,
            self.is_weighed(),
            &mut free,
        )
        .ok_or(DenseBasisError::Shape)?;
        if !finite {
            return Err(DenseBasisError::NonFinite);
        }
        if !accepted {
            return Err(DenseBasisError::Rank);
        }
        Ok((0..choices.len()).filter(|&column| free[column]).collect())
    }

    fn is_weighed(&self) -> bool {
        self.weighted.is_some()
    }

    /// Reciprocal conditioning of the `dependent` columns of this stage,
    /// measured against the whole stage's pivot scale. The stage's
    /// column-pivoted QR sets the scale: its leading pivot `r[(0, 0)]` is the
    /// largest column magnitude across every column, dependent and independent.
    /// The dependent submatrix has its own column-pivoted QR whose smallest
    /// diagonal pivot is the reconstruction's weakest direction. Their ratio
    /// estimates `1/cond` in the same relative pivot scale
    /// `ColumnBasis.fullRank` applies, so `rcond <= singular_threshold`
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
        let block = DenseMatrix::from_fn(self.values.nrows(), dependent.len(), |r, c| {
            self.values[(r, dependent[c])]
        });
        let pivots = qr_pivots(block);
        let (rcond, singular_threshold) = arrays::array_conditioning(
            (self.values.nrows(), self.values.ncols(), pivots.len()),
            self.values.as_slice(),
            &pivots,
            f64::EPSILON,
        )
        .ok_or(DenseBasisError::Shape)?;
        Ok(DependentConditioning {
            rcond,
            singular_threshold,
        })
    }
}
