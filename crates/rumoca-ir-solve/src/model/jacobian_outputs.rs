//! Construction-owned logical output projections of residual and JVP programs.

use crate::linear_op::program_effects;
mod projection_application;
mod projection_kernel;
mod seed_domain;

#[cfg(test)]
mod fused_residual_tests;
#[cfg(test)]
mod split_residual_tests;
#[cfg(test)]
mod tests;

use std::collections::BTreeMap;

use super::*;
use projection_application::ProjectionJacobianSource;

pub use projection_application::{ProjectionJacobianApplication, ProjectionJacobianColor};
pub use projection_kernel::ProjectionKernelSource;
pub use seed_domain::ProjectionJacobianSeedDomain;

/// The programs of an algebraic block's residual selection that no block
/// residual split divides over the block's unknowns, for one fused residual
/// entry over them. The entry writes every output of these programs, program
/// after program, so program `i`'s outputs start at `bases()[i]`. The other
/// programs of the residual selection keep their own evaluation.
#[derive(Clone, Debug)]
pub struct FusedResidualSelection {
    selection: ProjectionOutputSelection,
    bases: Box<[usize]>,
    output_count: usize,
    primal_source: ScalarProgramBlock,
}

impl FusedResidualSelection {
    /// The unsplit programs of `residual` over `unknowns`, read from
    /// `primal`; `None` when fewer than two remain, when `residual` names a
    /// program twice, or when a program's issued output count disagrees with
    /// `primal`.
    fn derive(
        residual: &ProjectionOutputSelection,
        primal: &ScalarProgramBlock,
        unknowns: &[usize],
    ) -> Option<Self> {
        let mut seen = std::collections::BTreeSet::new();
        let mut programs = Vec::new();
        for entry in &residual.programs {
            let ops = primal.program(entry.program)?;
            if !seen.insert(entry.program)
                || ScalarProgramBlock::program_output_count(ops) != entry.output_count
            {
                return None;
            }
            if BlockResidualSplit::derive(ops, unknowns).is_none() {
                programs.push(entry.clone());
            }
        }
        if programs.len() < 2 {
            return None;
        }
        let mut bases = Vec::with_capacity(programs.len());
        let mut output_count = 0;
        for program in &programs {
            bases.push(output_count);
            output_count += program.output_count;
        }
        Some(Self {
            selection: ProjectionOutputSelection {
                output_len: residual.output_len,
                programs,
            },
            bases: bases.into_boxed_slice(),
            output_count,
            primal_source: primal.clone(),
        })
    }

    /// The fused programs with their placements, in residual selection order.
    pub const fn selection(&self) -> &ProjectionOutputSelection {
        &self.selection
    }

    /// Where each fused program's outputs start in the entry's outputs.
    pub fn bases(&self) -> &[usize] {
        &self.bases
    }

    /// Every output the fused entry writes.
    pub const fn output_count(&self) -> usize {
        self.output_count
    }

    /// The canonical primal programs the selection was derived from; a
    /// runtime evaluating other programs must not use it.
    pub const fn primal_source(&self) -> &ScalarProgramBlock {
        &self.primal_source
    }
}

/// The programs of an algebraic block's residual selection that a block
/// residual split divides over the block's unknowns, in selection order, for
/// one committing sweep of their dependent parts: entry `i` is the block's
/// split ordinal `i`. Issued only when these programs and the fused selection
/// together are the whole residual selection, so the sweep and the fused entry
/// answer every program in selection order between them.
#[derive(Clone, Debug)]
pub struct SplitResidualSelection {
    selection: ProjectionOutputSelection,
    primal_source: ScalarProgramBlock,
}

impl SplitResidualSelection {
    /// The split programs of `residual` over `unknowns`, read from `primal`;
    /// `None` when fewer than two remain, when `residual` names a program
    /// twice, when a program's issued output count disagrees with `primal`, or
    /// when an unsplit program is not one of `fused`'s.
    fn derive(
        residual: &ProjectionOutputSelection,
        fused: Option<&FusedResidualSelection>,
        primal: &ScalarProgramBlock,
        unknowns: &[usize],
    ) -> Option<Self> {
        let mut seen = std::collections::BTreeSet::new();
        let mut fused_programs = fused
            .map(|fused| fused.selection.programs.as_slice())
            .unwrap_or_default()
            .iter()
            .map(|entry| entry.program)
            .peekable();
        let mut programs = Vec::new();
        for entry in &residual.programs {
            let ops = primal.program(entry.program)?;
            if !seen.insert(entry.program)
                || ScalarProgramBlock::program_output_count(ops) != entry.output_count
            {
                return None;
            }
            if BlockResidualSplit::derive(ops, unknowns).is_some() {
                programs.push(entry.clone());
            } else {
                fused_programs.next_if_eq(&entry.program)?;
            }
        }
        if programs.len() < 2 || fused_programs.next().is_some() {
            return None;
        }
        Some(Self {
            selection: ProjectionOutputSelection {
                output_len: residual.output_len,
                programs,
            },
            primal_source: primal.clone(),
        })
    }

    /// The split programs with their placements, in residual selection order.
    pub const fn selection(&self) -> &ProjectionOutputSelection {
        &self.selection
    }

    /// The canonical primal programs the selection was derived from; a
    /// runtime evaluating other programs must not use it.
    pub const fn primal_source(&self) -> &ScalarProgramBlock {
        &self.primal_source
    }
}

/// One invocation of an existing tensor/scalar program and its selected outputs.
#[derive(Clone, Debug)]
pub struct ProjectionProgramOutputs {
    program: usize,
    output_count: usize,
    placements: Vec<(usize, usize)>,
}

impl ProjectionProgramOutputs {
    pub const fn program(&self) -> usize {
        self.program
    }

    pub const fn output_count(&self) -> usize {
        self.output_count
    }

    /// Pairs of program-local output offset and destination buffer offset.
    pub fn placements(&self) -> &[(usize, usize)] {
        &self.placements
    }
}

/// Exact ordered source-program invocations for one projection evaluation.
#[derive(Clone, Debug)]
pub struct ProjectionOutputSelection {
    output_len: usize,
    programs: Vec<ProjectionProgramOutputs>,
}

impl ProjectionOutputSelection {
    pub const fn output_len(&self) -> usize {
        self.output_len
    }

    pub fn programs(&self) -> &[ProjectionProgramOutputs] {
        &self.programs
    }
}

/// The same logical row projection in both canonical AD seed spaces.
#[derive(Clone, Debug)]
pub struct ProjectionJacobianOutputs {
    solver_y: Option<ProjectionOutputSelection>,
    solver_y_and_parameters: Option<ProjectionOutputSelection>,
}

impl ProjectionJacobianOutputs {
    pub const fn solver_y(&self) -> Option<&ProjectionOutputSelection> {
        self.solver_y.as_ref()
    }

    pub const fn solver_y_and_parameters(&self) -> Option<&ProjectionOutputSelection> {
        self.solver_y_and_parameters.as_ref()
    }
}

/// Capability that the exact retained directional sources cover every edge
/// used by the block's coloring. No detached relation can mint it directly.
#[derive(Clone, Debug)]
pub(super) struct DirectionalCoverage {
    source: ScalarProgramBlock,
    full: Option<ScalarProgramBlock>,
    rows: Box<[usize]>,
    columns: Box<[usize]>,
}
impl DirectionalCoverage {
    fn issue(
        source: &ScalarProgramBlock,
        full: Option<&ScalarProgramBlock>,
        block: &AlgebraicProjectionBlock,
    ) -> Self {
        Self {
            source: source.clone(),
            full: full.cloned(),
            rows: block.rows.as_slice().into(),
            columns: block.y_indices.as_slice().into(),
        }
    }
    pub(super) fn matches(
        &self,
        source: Option<&ScalarProgramBlock>,
        full: Option<&ScalarProgramBlock>,
        block: &AlgebraicProjectionBlock,
    ) -> bool {
        self.rows.as_ref() == block.rows.as_slice()
            && self.columns.as_ref() == block.y_indices.as_slice()
            && source.is_none_or(|source| self.source.shares_program_owner(source))
            && match (&self.full, full) {
                (Some(a), Some(b)) => a.shares_program_owner(b),
                (None, None) => true,
                _ => false,
            }
    }
}

impl ContinuousStructuralArtifacts {
    /// Install only a specialization derived from this exact issued application.
    pub fn bind_algebraic_jacobian_application(
        &mut self,
        application: ProjectionJacobianApplication,
    ) -> Result<(), &'static str> {
        let structure = self
            .algebraic_projection
            .get_mut(application.block_index())
            .ok_or("projection specialization block is outside the issued plan")?;
        let original = structure
            .structure
            .jacobian_application
            .as_ref()
            .ok_or("projection specialization has no canonical application")?;
        if !original
            .canonical_source()
            .shares_program_owner(application.canonical_source())
            || original.rows() != application.rows()
            || original.y_indices() != application.y_indices()
        {
            return Err("projection specialization belongs to a different source or block");
        }
        structure.structure.jacobian_application = Some(Box::new(application));
        Ok(())
    }

    /// Bind the retained state constraints to their exact directional outputs.
    pub fn with_manifold_output_evaluations(
        mut self,
        plan: &AlgebraicProjectionPlan,
        directional: &ScalarProgramBlock,
    ) -> Self {
        let outputs = ProgramOutputCatalog::new(directional);
        let coverage = projection_application::ProjectionSeedCoverage::new(directional);
        for (structure, block) in self
            .manifold_projection
            .iter_mut()
            .zip(plan.blocks.scalar_blocks())
        {
            structure.structure.directional_coverage = None;
            if !coverage.covers(structure.pattern(), block) {
                structure.structure.output_evaluations = Box::default();
                continue;
            }
            structure.structure.directional_coverage =
                Some(DirectionalCoverage::issue(directional, None, block));
            structure.structure.output_evaluations = color_rows(structure, block)
                .into_iter()
                .map(|rows| ProjectionJacobianOutputs {
                    solver_y: outputs.selection(&rows, block.rows.len()),
                    solver_y_and_parameters: None,
                })
                .collect();
        }
        self
    }

    /// Bind output projections before evaluator preparation. No programs are
    /// cloned or rewritten; source output identities determine every placement.
    pub fn with_algebraic_output_evaluations(
        mut self,
        plan: &AlgebraicProjectionPlan,
        primal: &ScalarProgramBlock,
        solver_y: &ScalarProgramBlock,
        full: &ScalarProgramBlock,
    ) -> Self {
        let primal_outputs = ProgramOutputCatalog::new(primal);
        let y_outputs = ProgramOutputCatalog::new(solver_y);
        let full_outputs = ProgramOutputCatalog::new(full);
        let y_coverage = projection_application::ProjectionSeedCoverage::new(solver_y);
        let full_coverage = projection_application::ProjectionSeedCoverage::new(full);
        self.algebraic_jacobian_source = Some(solver_y.clone());
        let application_source = self
            .algebraic_projection
            .first()
            .and_then(|_| ProjectionJacobianSource::derive(solver_y));
        for (index, (structure, block)) in self
            .algebraic_projection
            .iter_mut()
            .zip(plan.blocks.scalar_blocks())
            .enumerate()
        {
            // A raw relation from a foreign source cannot issue an execution
            // application, even if its shape and coloring are self-consistent.
            // The exact scalar owner takes the proof fast path; materialized
            // sources get one compact seed dependency proof per source.
            structure.structure.directional_coverage = None;
            if !y_coverage.covers(structure.pattern(), block)
                || !full_coverage.covers(structure.pattern(), block)
            {
                structure.structure.output_evaluations = Box::default();
                structure.structure.jacobian_application = None;
                structure.structure.affine_elimination = None;
                structure.structure.linearization_repeatable = false;
                continue;
            }
            structure.structure.directional_coverage =
                Some(DirectionalCoverage::issue(solver_y, Some(full), block));
            structure.structure.linearization_repeatable = structure.pattern().rows() as usize
                == block.rows.len()
                && structure.pattern().columns() as usize == block.y_indices.len()
                && [&primal_outputs, &y_outputs, &full_outputs]
                    .iter()
                    .all(|catalog| catalog.covers_repeatable_rows(&block.rows));
            let residual_rows = block_output_rows(&block.rows);
            structure.structure.residual_output_evaluation =
                primal_outputs.shared_selection(&residual_rows, block.rows.len());
            structure.structure.fused_residual_evaluation = structure
                .structure
                .residual_output_evaluation
                .as_ref()
                .and_then(|residual| {
                    FusedResidualSelection::derive(residual, primal, &block.y_indices)
                })
                .map(Box::new);
            structure.structure.split_residual_evaluation = structure
                .structure
                .residual_output_evaluation
                .as_ref()
                .and_then(|residual| {
                    SplitResidualSelection::derive(
                        residual,
                        structure.structure.fused_residual_evaluation.as_deref(),
                        primal,
                        &block.y_indices,
                    )
                })
                .map(Box::new);
            structure.structure.output_evaluations =
                color_output_evaluations(structure, block, &y_outputs, &full_outputs);
            structure.structure.jacobian_application = application_source
                .as_ref()
                .and_then(|source| {
                    ProjectionJacobianApplication::derive(
                        index, structure, block, source, &y_outputs,
                    )
                })
                .map(Box::new);
            structure.structure.affine_elimination =
                AffineEliminationLayout::derive(block, structure.pattern()).map(Box::new);
        }
        self
    }
}

fn block_output_rows(rows: &[usize]) -> Vec<(usize, usize)> {
    rows.iter().copied().zip(0..).collect()
}

fn color_output_evaluations(
    structure: &ColoredJacobianStructure,
    block: &AlgebraicProjectionBlock,
    y_outputs: &ProgramOutputCatalog,
    full_outputs: &ProgramOutputCatalog,
) -> Box<[ProjectionJacobianOutputs]> {
    color_rows(structure, block)
        .into_iter()
        .map(|rows| ProjectionJacobianOutputs {
            solver_y: y_outputs.shared_selection(&rows, block.rows.len()),
            solver_y_and_parameters: full_outputs.shared_selection(&rows, block.rows.len()),
        })
        .collect()
}

fn color_rows(
    structure: &ColoredJacobianStructure,
    block: &AlgebraicProjectionBlock,
) -> Vec<Vec<(usize, usize)>> {
    if structure.pattern().rows() as usize != block.rows.len()
        || structure.pattern().columns() as usize != block.y_indices.len()
    {
        return Vec::new();
    }
    let column_rows = structure.column_rows();
    structure
        .coloring()
        .groups()
        .iter()
        .map(|group| {
            group
                .iter()
                .flat_map(|&column| column_rows[column as usize].iter().copied())
                .map(|row| (block.rows[row], row))
                .collect()
        })
        .collect()
}

/// A program, the offset of one of its outputs, and its output count.
pub(crate) type ProgramOutput = (usize, usize, usize);

/// Who produces one logical output row.
#[derive(Clone, Copy)]
enum RowOwner {
    /// No program output is bound to the row.
    Unbound,
    /// The row is bound twice, or by a program whose repetition has an
    /// effect, so no selection may reuse it.
    Unusable,
    /// Exactly one repeatable program output is bound to the row.
    Output(ProgramOutput),
}

/// The repeatable output of each logical row, indexed by the row.
pub(crate) struct ProgramOutputCatalog(Vec<RowOwner>);

impl ProgramOutputCatalog {
    pub(crate) fn output(&self, row: usize) -> Option<ProgramOutput> {
        match self.0.get(row) {
            Some(RowOwner::Output(output)) => Some(*output),
            Some(RowOwner::Unbound | RowOwner::Unusable) | None => None,
        }
    }

    fn covers_repeatable_rows(&self, rows: &[usize]) -> bool {
        rows.iter().all(|&row| self.output(row).is_some())
    }

    fn new(block: &ScalarProgramBlock) -> Self {
        Self::with_effect_check(block, program_effects::program_is_repeatable)
    }

    pub(crate) fn with_effect_check(
        block: &ScalarProgramBlock,
        admissible: fn(&[LinearOp]) -> bool,
    ) -> Self {
        let repeatable = block
            .programs()
            .iter()
            .map(|ops| admissible(ops))
            .collect::<Vec<_>>();
        let rows = block
            .output_bindings()
            .map(|binding| binding.logical_index + 1)
            .max()
            .unwrap_or(0);
        let mut owners = vec![RowOwner::Unbound; rows];
        for binding in block.output_bindings() {
            let owner = &mut owners[binding.logical_index];
            *owner = match owner {
                RowOwner::Unbound if repeatable[binding.program] => {
                    RowOwner::Output((binding.program, binding.offset, binding.output_count))
                }
                RowOwner::Unbound | RowOwner::Unusable | RowOwner::Output(_) => RowOwner::Unusable,
            };
        }
        Self(owners)
    }

    fn selection(
        &self,
        rows: &[(usize, usize)],
        output_len: usize,
    ) -> Option<ProjectionOutputSelection> {
        let mut positions = BTreeMap::new();
        let mut programs = Vec::<ProjectionProgramOutputs>::new();
        // Rows of one program arrive together, so the previous program's
        // position answers most lookups.
        let mut last: Option<(usize, usize)> = None;
        for &(source, target) in rows {
            let (program, offset, output_count) = self.output(source)?;
            let position = match last {
                Some((previous, position)) if previous == program => position,
                _ => *positions.entry(program).or_insert_with(|| {
                    programs.push(ProjectionProgramOutputs {
                        program,
                        output_count,
                        placements: Vec::new(),
                    });
                    programs.len() - 1
                }),
            };
            last = Some((program, position));
            programs[position].placements.push((offset, target));
        }
        Some(ProjectionOutputSelection {
            output_len,
            programs,
        })
    }

    fn shared_selection(
        &self,
        rows: &[(usize, usize)],
        output_len: usize,
    ) -> Option<ProjectionOutputSelection> {
        self.selection(rows, output_len)
            .filter(|selection| selection.programs.iter().any(|p| p.placements.len() > 1))
    }
}
