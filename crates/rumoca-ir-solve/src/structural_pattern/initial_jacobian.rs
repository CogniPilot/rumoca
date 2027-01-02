//! Structural support of an initialization projection on the settled view.

use std::collections::{BTreeMap, BTreeSet};

use super::{
    PatternDerivation, PatternProvenance, StructuralPattern, StructuralPatternError,
    checked_projection_axis, dependency_error, derive_scalar_jvp_row_dependencies,
};
use crate::{InitializationProjectionBlock, ScalarSlot, SolveArtifacts, SolveProblem};

type Error = StructuralPatternError;

impl StructuralPattern {
    /// Restrict the initialization residual to its projection blocks, carrying
    /// each seed through updates and simultaneous algebraic solves first.
    ///
    /// The stored residual JVP reads the coordinates *after* settlement. Each
    /// update can carry the seeds of its inputs to its target. A coupled solve
    /// can carry any seed read by any of its rows to every solved coordinate.
    /// Closing over those edges covers every pass of the linearized fixed
    /// point. Keeping direct reads also covers evaluation without settlement.
    pub fn initial_projections(
        &self,
        problem: &SolveProblem,
        artifacts: &SolveArtifacts,
    ) -> Result<Vec<Self>, Error> {
        let blocks = &problem.initialization.projection_plan().blocks;
        if blocks.is_empty() {
            return Ok(Vec::new());
        }
        let layout = SeedLayout {
            solver: problem.solver_scalar_count(),
            columns: self.columns() as usize,
            span: self.provenance().span(),
        };
        let definitions = Definitions::derive(problem, artifacts, layout)?;
        blocks
            .iter()
            .map(|block| {
                self.initial_projection(block, layout, definitions.as_ref())
                    .map(|pattern| {
                        pattern.with_initialization_authority(self, problem, artifacts, block)
                    })
            })
            .collect()
    }

    fn initial_projection(
        &self,
        block: &InitializationProjectionBlock,
        layout: SeedLayout,
        definitions: Option<&Definitions>,
    ) -> Result<Self, Error> {
        let columns = block
            .unknowns
            .iter()
            .map(|&slot| layout.column(slot))
            .collect::<Result<Vec<_>, _>>()?;
        let rows = checked_projection_axis(&block.rows, self.rows(), "row", Some(layout.span))?;
        let Some(definitions) = definitions else {
            // No JVP was issued for an update. This cannot authorize a sparse
            // solve or coloring even if the stored residual alone is sparse.
            let provenance =
                PatternProvenance::derived(PatternDerivation::ConservativeFull, layout.span)?;
            return Self::full(rows.len(), columns.len(), provenance);
        };
        if definitions.inputs.is_empty() {
            return self.project(&block.rows, &columns);
        }
        let dependencies = rows
            .iter()
            .map(|&row| {
                let read = definitions.dependencies(self, row as usize);
                columns
                    .iter()
                    .enumerate()
                    .filter_map(|(local, column)| read.contains(column).then_some(local))
                    .collect()
            })
            .collect::<Vec<_>>();
        Self::from_checked_row_dependencies(
            rows.len(),
            columns.len(),
            &dependencies,
            self.provenance(),
        )
    }
}

#[derive(Clone, Copy)]
struct SeedLayout {
    solver: usize,
    columns: usize,
    span: rumoca_core::Span,
}

impl SeedLayout {
    fn block_inputs(self, block_rows: &[usize], rows: &[Vec<usize>]) -> Result<Vec<usize>, Error> {
        let mut inputs = BTreeSet::new();
        for &row in block_rows {
            let reads = rows.get(row).ok_or_else(|| {
                dependency_error(
                    format!("algebraic projection row {row} has no initialization tangent"),
                    Some(self.span),
                )
            })?;
            inputs.extend(reads.iter().copied());
        }
        Ok(inputs.into_iter().collect())
    }

    fn column(self, slot: ScalarSlot) -> Result<usize, Error> {
        let column = match slot {
            ScalarSlot::Y { index, .. } if index < self.solver => Some(index),
            ScalarSlot::P { index, .. } => self.solver.checked_add(index),
            _ => None,
        };
        column.filter(|&index| index < self.columns).ok_or_else(|| {
            dependency_error(
                format!("initial projection slot {slot:?} is outside the seed layout"),
                Some(self.span),
            )
        })
    }
}

/// One input list per definition, shared by all coordinates of a coupled
/// block. A coordinate can be written by both an update and a refresh.
#[derive(Default)]
struct Definitions {
    writers: BTreeMap<usize, Vec<usize>>,
    inputs: Vec<Vec<usize>>,
}

impl Definitions {
    fn derive(
        problem: &SolveProblem,
        artifacts: &SolveArtifacts,
        layout: SeedLayout,
    ) -> Result<Option<Self>, Error> {
        let mut definitions = Self::default();
        let targets = problem.initialization.update_targets();
        if !targets.is_empty() {
            let Some(updates) = &artifacts.initialization.update_jacobian_v else {
                return Ok(None);
            };
            let rows = derive_scalar_jvp_row_dependencies(
                updates,
                targets.len(),
                layout.columns,
                layout.span,
            )?;
            for (&target, reads) in targets.iter().zip(rows) {
                definitions.add([layout.column(target)?], reads);
            }
        }
        let plan = &problem.continuous.algebraic_projection_plan;
        if plan.blocks.is_empty() {
            return Ok(Some(definitions));
        }
        let implicit = &artifacts.continuous.implicit_jacobian_v_scalar;
        let rows = derive_scalar_jvp_row_dependencies(
            implicit,
            implicit.output_count(),
            layout.columns,
            layout.span,
        )?;
        for block in plan.blocks.scalar_blocks() {
            let inputs = layout.block_inputs(&block.rows, &rows)?;
            let targets = block
                .y_indices
                .iter()
                .map(|&index| layout.column(crate::scalar_slot_y(index)))
                .collect::<Result<Vec<_>, _>>()?;
            definitions.add(targets, inputs);
        }
        Ok(Some(definitions))
    }

    fn add(&mut self, targets: impl IntoIterator<Item = usize>, inputs: Vec<usize>) {
        for target in targets {
            self.writers
                .entry(target)
                .or_default()
                .push(self.inputs.len());
        }
        self.inputs.push(inputs);
    }

    /// Expand only reachable definitions, once each, even in a cycle.
    fn dependencies(&self, residual: &StructuralPattern, row: usize) -> BTreeSet<usize> {
        let mut pending = Vec::new();
        residual.visit_row_columns(row, &mut |column| pending.push(column));
        let mut seen = BTreeSet::new();
        let mut expanded = BTreeSet::new();
        while let Some(column) = pending.pop() {
            if !seen.insert(column) {
                continue;
            }
            let writers = self.writers.get(&column).into_iter().flatten().copied();
            for writer in writers.filter(|&writer| expanded.insert(writer)) {
                pending.extend_from_slice(&self.inputs[writer]);
            }
        }
        seen
    }
}
