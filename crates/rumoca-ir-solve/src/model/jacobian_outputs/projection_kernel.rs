//! Canonical scalar programs for one complete residual or directional pass.

use super::{
    ProgramOutputCatalog, ProjectionProgramOutputs, ScalarProgramBlock, block_output_rows,
    program_effects,
};

/// Index the exact source once, including duplicate and effectful row owners.
pub struct ProjectionKernelSource<'a> {
    source: &'a ScalarProgramBlock,
    outputs: ProgramOutputCatalog,
}

impl<'a> ProjectionKernelSource<'a> {
    pub fn new(source: &'a ScalarProgramBlock) -> Self {
        Self {
            source,
            // Ordered diagnostics can replay a failed call. Even its
            // successful prefix must be free of observable effects.
            outputs: ProgramOutputCatalog::with_effect_check(
                source,
                program_effects::success_can_be_reused,
            ),
        }
    }

    /// A checked block whose first `rows.len()` results answer `rows` in order.
    /// Keep each selected program intact, giving its other results distinct
    /// scratch slots after the requested prefix. Decline rows with no unique
    /// repeatable program and repeated requests for the same output.
    pub fn for_rows(&self, rows: &[usize]) -> Option<ScalarProgramBlock> {
        let selection = self
            .outputs
            .selection(&block_output_rows(rows), rows.len())?;
        let mut programs = Vec::with_capacity(selection.programs.len());
        let mut spans = Vec::with_capacity(selection.programs.len());
        let mut occurrences = Vec::with_capacity(selection.programs.len());
        let mut positions = Vec::with_capacity(rows.len());
        for entry in selection.programs {
            let ops = self.source.program(entry.program)?;
            programs.push(ops.to_vec());
            spans.push(self.source.program_span(entry.program)?);
            occurrences.push(self.source.program_occurrence(entry.program));
            append_positions(&mut positions, entry)?;
        }
        let mut scratch = rows.len()..positions.len();
        let indices = positions
            .into_iter()
            .map(|row| row.or_else(|| scratch.next()))
            .collect::<Option<_>>()?;
        ScalarProgramBlock::with_output_indices(programs, spans, indices)
            .ok()?
            .with_program_occurrences(occurrences)
            .ok()
    }
}

fn append_positions(
    positions: &mut Vec<Option<usize>>,
    entry: ProjectionProgramOutputs,
) -> Option<()> {
    let base = positions.len();
    positions.resize(base.checked_add(entry.output_count)?, None);
    for (offset, row) in entry.placements {
        if positions[base + offset].replace(row).is_some() {
            return None;
        }
    }
    Some(())
}
