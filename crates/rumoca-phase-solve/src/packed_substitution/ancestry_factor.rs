//! Check the ordered packed elimination and its pivot failure paths.

use rumoca_ir_solve::{
    AncestryElimination, CompactPatternLayout, MAX_UNROLLED_OPERATIONS, SolvePureCallOutputKind,
    SolvePureCallOwner, SolveRealFormat, SolveScalarType,
};
use serde::Serialize;

use super::expression::Value;
use super::loop_program::{self, LoopProgram, Step};
use super::{PackedSubstitutionRefusal as Refusal, Trace, index_input};
use crate::literal_call_inputs::LiteralCallInputs;

const LOWER_PIVOT: f64 = 1.0e-300;
const UPPER_PIVOT: f64 = 1.0e300;
const PROOF_WORK: usize = 12_000_000;

#[derive(Debug, Serialize)]
#[serde(transparent)]
pub struct PackedAncestryFactor(LoopProgram);

impl PackedAncestryFactor {
    pub(super) fn into_program(self) -> LoopProgram {
        self.0
    }

    /// `budget` is the target's straight-line operation budget (SOLVE-C150):
    /// the serial program is expanded when it fits.
    pub fn prove(invocation: &LiteralCallInputs<'_>, budget: usize) -> Result<Self, Refusal> {
        let ancestry = invocation
            .ancestry_row_starts(1, 2)
            .ok_or(Refusal::Layout)?;
        Self::prove_programs(invocation, ancestry.layout(), true, |layout| {
            let separated = std::env::var_os("RUMOCA_SEPARATED_FACTOR")
                .and_then(|_| loop_program::factor_separated(layout, LOWER_PIVOT, UPPER_PIVOT));
            let serial = loop_program::factor(layout, LOWER_PIVOT, UPPER_PIVOT);
            separated
                .into_iter()
                .chain([loop_program::expand_within(serial, budget)])
                .chain(std::iter::once_with(move || {
                    let signed = loop_program::factor_signed(layout, LOWER_PIVOT, UPPER_PIVOT);
                    loop_program::expand_within(signed, budget)
                }))
        })
    }

    fn prove_programs<'layout, I: Iterator<Item = LoopProgram>>(
        invocation: &LiteralCallInputs<'_>,
        layout: &'layout CompactPatternLayout,
        verify_failure_outputs: bool,
        candidates: impl FnOnce(&'layout CompactPatternLayout) -> I,
    ) -> Result<Self, Refusal> {
        let table = invocation.call_table();
        let (owner, body) = invocation.site();
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        let format = table.arithmetic().real_format();
        if !std::ptr::eq(definition.body(), body) || !interface(definition, layout, format) {
            return Err(Refusal::Interface);
        }
        let mut trace = Trace::for_ancestry(table, PROOF_WORK, layout);
        let packed = trace.expressions.real_inputs(0, layout.len());
        let starts = index_input(invocation, 1, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let columns = index_input(invocation, 2, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let arguments = vec![packed, starts, columns];
        let mut refusal = Refusal::Result;
        for program in candidates(layout) {
            let program = program.in_format(format);
            match (0..layout.rows())
                .filter(|_| verify_failure_outputs)
                .map(Some)
                .chain([None])
                .try_for_each(|failure| {
                    check(&mut trace, definition, &arguments, &program, failure)
                }) {
                Ok(()) => return Ok(Self(program)),
                Err(error) => refusal = error,
            }
        }
        Err(refusal)
    }
}

/// A checked factor with disjoint destinations in each parallel
/// phase. A failed worker restarts from the original input through the
/// scalar entry before publishing.
#[derive(Debug, Serialize)]
pub struct CooperativeCudaFactor {
    matrix_cells: usize,
    inverse_cells: usize,
    staging_cells: usize,
    scratch_cells: usize,
    ancestry: FactorAncestry,
    tables: Vec<loop_program::IndexTable>,
    phases: Vec<WarpFactorPhase>,
}

/// The shared coordinate layout for kernels scheduled around this factor.
/// Offsets and columns are zero-based. Forward stages are dependency-ordered,
/// with independent parent-first chains within each stage.
#[derive(Debug, PartialEq, Eq, Serialize)]
struct FactorAncestry {
    row_offsets: Vec<usize>,
    columns: Vec<usize>,
    parents: Vec<Option<usize>>,
    forward_stages: Vec<Vec<Vec<usize>>>,
}

impl FactorAncestry {
    fn of(ancestry: &AncestryElimination) -> Self {
        let layout = ancestry.layout();
        let mut row_offsets = Vec::with_capacity(layout.rows() + 1);
        let mut columns = Vec::with_capacity(layout.len());
        let mut parents = Vec::with_capacity(layout.rows());
        for row in 0..layout.rows() {
            let (slots, row_columns) = layout.row(row);
            row_offsets.push(slots.start);
            columns.extend_from_slice(row_columns);
            parents.push(row_columns.iter().rev().nth(1).copied());
        }
        row_offsets.push(layout.len());
        let forward_stages = ancestry
            .forward_chains()
            .into_iter()
            .map(|stage| stage.iter().map(|chain| chain.rows().to_vec()).collect())
            .collect();
        Self {
            row_offsets,
            columns,
            parents,
            forward_stages,
        }
    }
}

#[derive(Debug, Serialize)]
struct WarpFactorPhase {
    parallel: bool,
    step: Step,
}

impl CooperativeCudaFactor {
    pub(super) fn prove(invocation: &LiteralCallInputs<'_>, tile_bytes: usize) -> Option<Self> {
        let ancestry = invocation.ancestry_row_starts(1, 2)?;
        let layout = ancestry.layout();
        let format = invocation.call_table().arithmetic().real_format();
        if layout.len().checked_add(layout.rows())? > tile_bytes / real_bytes(format) {
            return None;
        }
        let separated = PackedAncestryFactor::prove_programs(invocation, layout, true, |layout| {
            loop_program::factor_separated(layout, LOWER_PIVOT, UPPER_PIVOT).into_iter()
        });
        separated
            .ok()
            .and_then(|plan| Self::issue(&ancestry, plan.into_program(), tile_bytes))
            .or_else(|| {
                // This plan keeps incomplete state private. The checked serial
                // entry owns every observable result of a failed pivot.
                let plan = PackedAncestryFactor::prove_programs(invocation, layout, false, |_| {
                    [false, true].into_iter().map(|signed| {
                        loop_program::factor_levels(&ancestry, LOWER_PIVOT, UPPER_PIVOT, signed)
                    })
                })
                .ok()?;
                Self::issue(&ancestry, plan.into_program(), tile_bytes)
            })
    }

    fn issue(
        ancestry: &AncestryElimination,
        program: LoopProgram,
        tile_bytes: usize,
    ) -> Option<Self> {
        let [matrix, inverse, rest @ ..] = program.buffers.as_slice() else {
            return None;
        };
        let staging_cells = match rest {
            [] => 0,
            [staging]
                if (staging.name, staging.input, staging.output) == ("staged", None, None) =>
            {
                staging.length
            }
            _ => return None,
        };
        let cells = matrix
            .length
            .checked_add(inverse.length)?
            .checked_add(staging_cells)?;
        if program.status_output != Some(2)
            || cells > tile_bytes / real_bytes(program.real_format)
            || (matrix.name, matrix.input, matrix.output) != ("matrix", Some(0), Some(0))
            || (inverse.name, inverse.input, inverse.output) != ("inverse", None, Some(1))
        {
            return None;
        }
        let parallel = |step: &Step| {
            matches!(
                step,
                Step::Range {
                    independent: true,
                    reverse: false,
                    ..
                }
            )
        };
        let phases = program
            .body
            .into_iter()
            .map(|step| WarpFactorPhase {
                parallel: parallel(&step),
                step,
            })
            .collect();
        Some(Self {
            matrix_cells: matrix.length,
            inverse_cells: inverse.length,
            staging_cells,
            scratch_cells: cells,
            ancestry: FactorAncestry::of(ancestry),
            tables: program.tables,
            phases,
        })
    }
}

const fn real_bytes(format: SolveRealFormat) -> usize {
    match format {
        SolveRealFormat::Binary32 => size_of::<f32>(),
        SolveRealFormat::Binary64 => size_of::<f64>(),
    }
}

fn interface(
    owner: &SolvePureCallOwner,
    layout: &CompactPatternLayout,
    format: SolveRealFormat,
) -> bool {
    use SolvePureCallOutputKind as Output;
    let real = SolveScalarType::Real { format };
    let ([packed, starts, columns], [matrix, inverse, status, predicates @ ..]) =
        (owner.inputs(), owner.outputs())
    else {
        return false;
    };
    layout.len() <= MAX_UNROLLED_OPERATIONS
        && packed.element_type() == real
        && packed.dimensions() == [layout.len() as u32]
        && starts.dimensions() == [(layout.rows() + 1) as u32]
        && columns.dimensions() == [layout.len() as u32]
        && matrix.kind() == Output::Result
        && matrix.value_type() == packed
        && inverse.kind() == Output::Result
        && inverse.value_type().element_type() == real
        && inverse.value_type().dimensions() == [layout.rows() as u32]
        && status.kind() == Output::Result
        && status.value_type().element_type() == SolveScalarType::Boolean
        && status.value_type().dimensions().is_empty()
        && predicates
            .iter()
            .all(|output| output.kind() == Output::AssertionPredicate)
        && owner.body().assigned_state_types().is_empty()
        && owner.body().runtime_tensor_count() == 0
}

fn check(
    trace: &mut Trace<'_>,
    owner: &SolvePureCallOwner,
    arguments: &[Value],
    program: &LoopProgram,
    failure: Option<usize>,
) -> Result<(), Refusal> {
    let expected = loop_program::evaluate(program, arguments, failure, &mut trace.expressions)
        .ok_or(Refusal::Result)?;
    let actual = trace
        .owner_assuming(owner.id(), arguments.to_vec(), &expected.guards)
        .ok_or(Refusal::Trace {
            operation: trace.first_refusal,
        })?;
    let (results, predicates) = actual
        .values
        .split_at_checked(expected.outputs.len())
        .ok_or(Refusal::Result)?;
    if results != expected.outputs
        || predicates
            .iter()
            .any(|check| check.len() != 1 || trace.expressions.known_bool(check[0]) != Some(true))
    {
        return Err(Refusal::Result);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn factor_layout_preserves_slots_parents_and_forward_stages() {
        let offsets = [0, 1, 3, 6, 9, 13];
        let columns = [0, 0, 1, 0, 1, 2, 0, 1, 3, 0, 1, 3, 4];
        let layout = CompactPatternLayout::packed_square(Box::new(offsets), Box::new(columns))
            .expect("packed pattern");
        let ancestry = AncestryElimination::from_packed(layout).expect("ancestor-closed pattern");
        assert_eq!(
            FactorAncestry::of(&ancestry),
            FactorAncestry {
                row_offsets: offsets.into(),
                columns: columns.into(),
                parents: vec![None, Some(0), Some(1), Some(1), Some(3)],
                forward_stages: vec![vec![vec![0, 1]], vec![vec![2], vec![3, 4]]],
            }
        );
    }
}
