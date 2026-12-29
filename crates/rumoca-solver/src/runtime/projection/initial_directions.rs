//! A batch of projection directions and the matching scatter into block entries.

use super::{RuntimeSolveError, solve};

pub(crate) type InitialProductSink<'a> =
    dyn FnMut(usize, &[f64]) -> Result<(), RuntimeSolveError> + 'a;

/// A block may combine seeds only when its total derivative has an issued
/// coloring. Arbitrary sensitivity requests always use unit directions.
#[derive(Clone, Copy)]
pub(crate) struct InitialDirections<'a> {
    indices: &'a [usize],
    rows: Option<&'a [usize]>,
    structure: Option<&'a solve::ColoredJacobianStructure>,
}

impl<'a> InitialDirections<'a> {
    pub(crate) fn units(indices: &'a [usize]) -> Self {
        Self {
            indices,
            rows: None,
            structure: None,
        }
    }

    pub(super) fn for_block(
        block: &'a solve::AlgebraicProjectionBlock,
        structure: Option<&'a solve::ColoredJacobianStructure>,
    ) -> Self {
        let indices = &block.y_indices;
        Self {
            indices,
            rows: Some(&block.rows),
            structure,
        }
    }

    pub(crate) fn rows(self) -> Option<&'a [usize]> {
        self.rows
    }

    pub(crate) fn is_empty(self) -> bool {
        self.indices.is_empty()
    }

    /// How many products the batch evaluates.
    pub(crate) fn count(self) -> usize {
        self.structure
            .map_or(self.indices.len(), |s| s.coloring().groups().len())
    }

    /// Enumerate the same columns for seeding and for scattering a product.
    fn columns(self, direction: usize) -> impl Iterator<Item = usize> + 'a {
        let group = self.structure.map(|s| &s.coloring().groups()[direction]);
        group
            .into_iter()
            .flat_map(|columns| columns.iter().map(|&c| c as usize))
            .chain(group.is_none().then_some(direction))
    }

    pub(crate) fn evaluate(
        self,
        (seed_len, out_len): (usize, usize),
        mut eval: impl FnMut(&[f64], &mut [f64]) -> Result<(), RuntimeSolveError>,
        sink: &mut InitialProductSink<'_>,
    ) -> Result<(), RuntimeSolveError> {
        if let Some(index) = self.indices.iter().find(|&&index| index >= seed_len) {
            return Err(RuntimeSolveError::solve_ir(format!(
                "initial projection Jacobian references y index {index}, but the model has only {seed_len} variables"
            )));
        }
        let mut seed = vec![0.0; seed_len];
        let mut jvp = vec![0.0; out_len];
        for direction in 0..self.count() {
            for column in self.columns(direction) {
                seed[self.indices[column]] = 1.0;
            }
            eval(&seed, &mut jvp)?;
            for column in self.columns(direction) {
                seed[self.indices[column]] = 0.0;
            }
            sink(direction, &jvp)?;
        }
        Ok(())
    }

    /// Only a single column in one group can contribute to a given row.
    pub(super) fn for_each_entry(
        self,
        direction: usize,
        mut record: impl FnMut(usize, usize) -> Result<(), RuntimeSolveError>,
    ) -> Result<(), RuntimeSolveError> {
        let Some(structure) = self.structure else {
            for row in 0..self.rows.unwrap_or_default().len() {
                record(row, direction)?;
            }
            return Ok(());
        };
        for column in self.columns(direction) {
            for &row in &structure.column_rows()[column] {
                record(row, column)?;
            }
        }
        Ok(())
    }
}
