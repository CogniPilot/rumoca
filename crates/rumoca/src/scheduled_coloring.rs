// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Bounded forward seed and recovery geometry for a checked scalar JVP.
//! A caller must independently establish the derivative, numerical and effect
//! contract, including values for unplaced cells, before admitting execution.

mod schedule;
#[cfg(test)]
mod tests;

use rumoca_ir_solve::{
    BinaryOp, ColoredStructuralPattern, LinearOp, ScalarProgramBlock, StructuralPattern,
    StructuralPatternError,
};
pub use schedule::ForwardRun;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RecoveryError {
    Shape,
    Budget,
    Unsupported,
    MissingSource,
    Pattern(StructuralPatternError),
    SeedPartition,
    Overlap,
    Empty,
}

/// Place the result of one color at one logical Jacobian coordinate.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Placement {
    pub color: u32,
    pub row: u32,
    pub column: u32,
}

/// The issued groups and their unique row owners, kept with the source.
/// No detached group or sparse wire record can construct this product.
#[derive(Debug)]
pub struct ForwardRecovery<'a> {
    source: &'a ScalarProgramBlock,
    owner: ColoredStructuralPattern,
    scatter: Vec<Placement>,
}

impl<'a> ForwardRecovery<'a> {
    /// Bound the complete logical output extent before deriving the pattern.
    /// The caller supplies the seed domain, including any unused columns.
    pub fn derive(
        source: &'a ScalarProgramBlock,
        rows: u32,
        columns: u32,
        max_entries: usize,
    ) -> Result<Self, RecoveryError> {
        let (m, n) = (rows as usize, columns as usize);
        if m == 0 || n == 0 || m != source.output_count() {
            return Err(RecoveryError::Shape);
        }
        if m.checked_mul(n)
            .is_none_or(|size| size > max_entries || size > isize::MAX as usize / 64)
        {
            return Err(RecoveryError::Budget);
        }
        for op in source.programs().iter().flatten() {
            match op {
                LinearOp::LoadSeed { index, .. } if *index < n => {}
                LinearOp::Const { value, .. } if value.is_finite() => {}
                LinearOp::Binary {
                    op: BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul,
                    ..
                }
                | LinearOp::StoreOutput { .. } => {}
                _ => return Err(RecoveryError::Unsupported),
            }
        }
        let span = source
            .first_source_span()
            .ok_or(RecoveryError::MissingSource)?;
        let owner = StructuralPattern::derive_from_scalar_jvp(source, m, n, span)
            .map_err(RecoveryError::Pattern)?
            .with_column_coloring();
        let scatter = placements(owner.pattern(), owner.coloring().groups())?;
        Ok(Self {
            source,
            owner,
            scatter,
        })
    }

    pub fn source(&self) -> &'a ScalarProgramBlock {
        self.source
    }

    pub fn belongs_to(&self, source: &ScalarProgramBlock) -> bool {
        self.source.shares_program_owner(source)
    }

    pub fn owner(&self) -> &ColoredStructuralPattern {
        &self.owner
    }

    pub fn groups(&self) -> &[Box<[u32]>] {
        self.owner.coloring().groups()
    }

    pub fn scatter(&self) -> &[Placement] {
        &self.scatter
    }

    pub fn sweeps(&self) -> u32 {
        // Every group owns at least one distinct column of a u32 extent.
        self.groups().len() as u32
    }

    pub fn is_compressed(&self) -> bool {
        self.sweeps() < self.owner.pattern().columns()
    }
}

// Invert only the authority's partition. Do not choose colors or infer edges.
fn placements(
    pattern: &StructuralPattern,
    groups: &[Box<[u32]>],
) -> Result<Vec<Placement>, RecoveryError> {
    let mut colors = vec![None; pattern.columns() as usize];
    for (color, group) in groups.iter().enumerate() {
        if group.is_empty() {
            return Err(RecoveryError::SeedPartition);
        }
        for &column in group {
            let entry = colors
                .get_mut(column as usize)
                .ok_or(RecoveryError::SeedPartition)?;
            if entry.replace(color as u32).is_some() {
                return Err(RecoveryError::SeedPartition);
            }
        }
    }
    if colors.iter().any(Option::is_none) {
        return Err(RecoveryError::SeedPartition);
    }
    let mut last_row = vec![None; groups.len()];
    let mut scatter = Vec::new();
    for (row, column) in pattern.nonzero_coordinates() {
        let color = colors[column].ok_or(RecoveryError::SeedPartition)?;
        if last_row[color as usize].replace(row) == Some(row) {
            return Err(RecoveryError::Overlap);
        }
        scatter.push(Placement {
            color,
            row: row as u32,
            column: column as u32,
        });
    }
    if scatter.is_empty() {
        return Err(RecoveryError::Empty);
    }
    scatter.sort_unstable_by_key(|p| (p.color, p.row));
    Ok(scatter)
}
