use super::*;
use std::sync::Arc;

#[cfg(test)]
thread_local! {
    pub(super) static INVARIANCE_PROOF_OPERATIONS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// The actual directional source's seed support, shared by every block that
/// uses it. A source-bound projection needs no rewalk. Otherwise this proof
/// is constructed lazily once, with compact interval inventories per output.
pub(super) struct ProjectionSeedCoverage<'a> {
    source: &'a ScalarProgramBlock,
    rows:
        std::sync::OnceLock<Option<std::collections::BTreeMap<usize, Arc<crate::IndexIntervals>>>>,
}
impl<'a> ProjectionSeedCoverage<'a> {
    pub(super) fn new(source: &'a ScalarProgramBlock) -> Self {
        Self {
            source,
            rows: Default::default(),
        }
    }
    pub(super) fn covers(
        &self,
        pattern: &crate::StructuralPattern,
        block: &AlgebraicProjectionBlock,
    ) -> bool {
        if pattern.rows() as usize != block.rows.len()
            || pattern.columns() as usize != block.y_indices.len()
        {
            return false;
        }
        if pattern.owns_projected_scalar(self.source, &block.rows, &block.y_indices) {
            return true;
        }
        let dependencies = self.rows.get_or_init(|| {
            let mut rows = std::collections::BTreeMap::new();
            let mut ordinal = 0;
            for (index, program) in self.source.programs().iter().enumerate() {
                let deps = crate::StructuralPattern::derive_output_seed_dependency_ranges(
                    program,
                    self.source.program_span(index),
                )
                .ok()?;
                for dependency in deps {
                    let row = self.source.output_index_at(ordinal)?;
                    if rows.insert(row, dependency).is_some() {
                        return None;
                    }
                    ordinal += 1;
                }
            }
            (ordinal == self.source.stored_output_count()).then_some(rows)
        });
        let Some(dependencies) = dependencies else {
            return false;
        };
        let columns = block
            .y_indices
            .iter()
            .copied()
            .enumerate()
            .map(|(local, global)| (global, local))
            .collect::<std::collections::BTreeMap<_, _>>();
        if columns.len() != block.y_indices.len() {
            return false;
        }
        block
            .rows
            .iter()
            .enumerate()
            .all(|(local_row, global_row)| {
                dependencies.get(global_row).is_some_and(|row| {
                    row.intervals().all(|interval| {
                        columns.range(interval).all(|(_, local_column)| {
                            pattern.contains(local_row as u32, *local_column as u32)
                        })
                    })
                })
            })
    }
}

pub(super) struct ProjectionJacobianSource<'source> {
    source: &'source ScalarProgramBlock,
    invariant_operations: Arc<[Box<[bool]>]>,
}

impl<'source> ProjectionJacobianSource<'source> {
    pub(super) fn derive(source: &'source ScalarProgramBlock) -> Option<Self> {
        Some(Self {
            source,
            invariant_operations: derive_invariant_operations(source)?.into(),
        })
    }
}

/// Complete colored forward application bound to one immutable source owner.
#[derive(Clone, Debug)]
pub struct ProjectionJacobianApplication {
    block_index: usize,
    rows: Box<[usize]>,
    y_indices: Box<[usize]>,
    output_len: usize,
    source: ScalarProgramBlock,
    canonical_source: ScalarProgramBlock,
    primal_source: Option<ScalarProgramBlock>,
    colors: Box<[ProjectionJacobianColor]>,
    invariant_operations: Arc<[Box<[bool]>]>,
    /// The compact storage order of the block pattern every placement
    /// addresses.
    compact: Arc<crate::CompactPatternLayout>,
}

#[derive(Clone, Debug)]
pub struct ProjectionJacobianColor {
    seed_indices: Box<[usize]>,
    outputs: ProjectionOutputSelection,
}

impl ProjectionJacobianColor {
    pub fn seed_indices(&self) -> &[usize] {
        &self.seed_indices
    }

    pub const fn outputs(&self) -> &ProjectionOutputSelection {
        &self.outputs
    }
}

impl ProjectionJacobianApplication {
    pub(super) fn derive(
        block_index: usize,
        structure: &ColoredJacobianStructure,
        block: &AlgebraicProjectionBlock,
        source: &ProjectionJacobianSource<'_>,
        outputs: &ProgramOutputCatalog,
    ) -> Option<Self> {
        if structure.pattern().rows() as usize != block.rows.len()
            || structure.pattern().columns() as usize != block.y_indices.len()
        {
            return None;
        }
        let output_len = block.rows.len().checked_mul(block.y_indices.len())?;
        let column_rows = structure.column_rows();
        let colors = structure
            .coloring()
            .groups()
            .iter()
            .map(|group| {
                let placements = color_placements(group, column_rows, block);
                Some(ProjectionJacobianColor {
                    seed_indices: group
                        .iter()
                        .map(|&column| block.y_indices[column as usize])
                        .collect(),
                    outputs: outputs.selection(&placements, output_len)?,
                })
            })
            .collect::<Option<Box<[_]>>>()?;
        Some(Self {
            block_index,
            rows: block.rows.clone().into_boxed_slice(),
            y_indices: block.y_indices.clone().into_boxed_slice(),
            output_len,
            source: source.source.clone(),
            canonical_source: source.source.clone(),
            primal_source: None,
            colors,
            invariant_operations: Arc::clone(&source.invariant_operations),
            compact: Arc::clone(structure.compact_layout()),
        })
    }

    pub const fn canonical_source(&self) -> &ScalarProgramBlock {
        &self.canonical_source
    }
    pub const fn primal_source(&self) -> Option<&ScalarProgramBlock> {
        self.primal_source.as_ref()
    }

    pub(super) fn with_specialized_source(
        mut self,
        primal: &ScalarProgramBlock,
        source: ScalarProgramBlock,
    ) -> Option<Self> {
        let catalog = ProgramOutputCatalog::new(&source);
        let colors = self
            .colors
            .iter()
            .map(|color| {
                let placements = color
                    .outputs()
                    .programs()
                    .iter()
                    .flat_map(|program| {
                        program
                            .placements()
                            .iter()
                            .map(|&(_, target)| (self.rows[target % self.rows.len()], target))
                    })
                    .collect::<Vec<_>>();
                Some(ProjectionJacobianColor {
                    seed_indices: color.seed_indices.clone(),
                    outputs: catalog.selection(&placements, self.output_len)?,
                })
            })
            .collect::<Option<Box<[_]>>>()?;
        self.colors = colors;
        self.invariant_operations = derive_invariant_operations(&source)?.into();
        self.source = source;
        self.primal_source = Some(primal.clone());
        Some(self)
    }

    pub const fn block_index(&self) -> usize {
        self.block_index
    }
    pub fn rows(&self) -> &[usize] {
        &self.rows
    }
    pub fn y_indices(&self) -> &[usize] {
        &self.y_indices
    }
    pub const fn output_len(&self) -> usize {
        self.output_len
    }
    /// The compact storage order of the block pattern: every placement's
    /// column-major target names one of its slots.
    pub fn compact_layout(&self) -> &Arc<crate::CompactPatternLayout> {
        &self.compact
    }
    pub const fn source(&self) -> &ScalarProgramBlock {
        &self.source
    }
    pub fn colors(&self) -> &[ProjectionJacobianColor] {
        &self.colors
    }

    /// Complete source operations whose inputs and effects are invariant across
    /// this application's colors within one call at fixed coordinates.
    pub fn invariant_operations(&self, program: usize) -> &[bool] {
        &self.invariant_operations[program]
    }
}

fn derive_invariant_operations(source: &ScalarProgramBlock) -> Option<Box<[Box<[bool]>]>> {
    #[cfg(test)]
    INVARIANCE_PROOF_OPERATIONS.with(|count| {
        count.set(count.get() + source.programs().iter().map(Vec::len).sum::<usize>());
    });
    source
        .programs()
        .iter()
        .map(|program| {
            if program_effects::program_is_repeatable(program) {
                crate::ScalarProgramRegisterFlow::seed_invariant_operations(program)
            } else {
                Some(vec![false; program.len()].into_boxed_slice())
            }
        })
        .collect()
}

fn color_placements(
    group: &[u32],
    column_rows: &[Vec<usize>],
    block: &AlgebraicProjectionBlock,
) -> Vec<(usize, usize)> {
    group
        .iter()
        .flat_map(|&column| {
            column_rows[column as usize]
                .iter()
                .map(move |&row| (block.rows[row], column as usize * block.rows.len() + row))
        })
        .collect()
}
