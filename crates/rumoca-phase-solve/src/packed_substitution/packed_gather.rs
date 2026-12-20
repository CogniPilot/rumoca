//! Prove a caller-bound packed gather against the exact typed FMA program.

use rumoca_ir_solve::{SolvePureCallOutputKind, SolveRealFormat, SolveScalarType, SolveValueType};
use serde::Serialize;

use super::expression::{Cell, Expressions, Value};
use super::trace::MAX_TRACE_CELLS;
use super::{PackedSubstitutionRefusal as Refusal, Trace, checked_result, index_input};
use crate::literal_call_inputs::LiteralCallInputs;

const REAL: SolveScalarType = SolveScalarType::Real {
    format: SolveRealFormat::Binary32,
};

/// One binary32 result per row, with an ordered fused multiply-add for each
/// packed pair of zero-based addresses. Construction checks the source owner
/// for this invocation, including every reached fault and observation.
#[derive(Debug, Serialize)]
pub struct PackedFmaGather {
    matrix_cells: usize,
    vector_cells: usize,
    offsets: Vec<u32>,
    words: Vec<u64>,
}

impl PackedFmaGather {
    /// Zero-based matrix and vector addresses in the proved order for each row.
    pub fn rows(&self) -> impl Iterator<Item = impl Iterator<Item = (usize, usize)> + '_> + '_ {
        self.offsets.windows(2).map(|range| {
            self.words[range[0] as usize..range[1] as usize]
                .iter()
                .copied()
                .map(unpack)
        })
    }

    pub fn prove(invocation: &LiteralCallInputs<'_>) -> Result<Self, Refusal> {
        let table = invocation.call_table();
        let (owner, body) = invocation.site();
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        let [matrix, offsets, words, vector] = definition.inputs() else {
            return Err(Refusal::Interface);
        };
        let (matrix_cells, vector_cells) = (real_vector(matrix)?, real_vector(vector)?);
        if !std::ptr::eq(definition.body(), body)
            || !body.assigned_state_types().is_empty()
            || body.runtime_tensor_count() != 0
            || definition.outputs().first().is_none_or(|output| {
                output.kind() != SolvePureCallOutputKind::Result || output.value_type() != vector
            })
        {
            return Err(Refusal::Interface);
        }
        let starts = invocation.input(1).ok_or(Refusal::Layout)?;
        let entries = invocation.input(2).ok_or(Refusal::Layout)?;
        let plan =
            Self::layout(matrix_cells, vector_cells, starts, entries).ok_or(Refusal::Layout)?;
        if offsets.dimensions() != [starts.len() as u32]
            || words.dimensions() != [entries.len() as u32]
        {
            return Err(Refusal::Interface);
        }

        let mut trace = Trace::for_binary32_gather(table, 500_000);
        let matrix = trace.expressions.real_inputs(0, matrix_cells);
        let vector = trace.expressions.real_inputs(3, vector_cells);
        let rows = index_input(invocation, 1, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let gathers = index_input(invocation, 2, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let expected = plan.evaluate(&matrix, &vector, &mut trace.expressions);
        let result = trace
            .owner(owner, vec![matrix, rows, gathers, vector], Vec::new())
            .ok_or(Refusal::Trace {
                operation: trace.first_refusal,
            })?;
        if !checked_result(
            definition.outputs(),
            &result.values,
            &expected,
            &trace.expressions,
        ) {
            return Err(Refusal::Result);
        }
        Ok(plan)
    }

    fn layout(
        matrix_cells: usize,
        vector_cells: usize,
        offsets: &[i64],
        words: &[i64],
    ) -> Option<Self> {
        if matrix_cells == 0
            || matrix_cells > MAX_TRACE_CELLS
            || vector_cells == 0
            || vector_cells > MAX_TRACE_CELLS
            || offsets.len() > MAX_TRACE_CELLS
            || words.len() > MAX_TRACE_CELLS
            || offsets.len() != vector_cells + 1
            || offsets.first() != Some(&0)
            || usize::try_from(*offsets.last()?).ok()? != words.len()
            || offsets.windows(2).any(|pair| pair[0] > pair[1])
        {
            return None;
        }
        let offsets = offsets
            .iter()
            .map(|&value| u32::try_from(value).ok())
            .collect::<Option<_>>()?;
        let words = words
            .iter()
            .map(|&value| {
                let word = u64::try_from(value).ok()?;
                let (address, axis) = unpack(word);
                (address < matrix_cells && axis < vector_cells).then_some(word)
            })
            .collect::<Option<_>>()?;
        Some(Self {
            matrix_cells,
            vector_cells,
            offsets,
            words,
        })
    }

    fn evaluate(&self, matrix: &[Cell], vector: &[Cell], expressions: &mut Expressions) -> Value {
        let zero = expressions.real32(0);
        self.offsets
            .windows(2)
            .map(|pair| {
                self.words[pair[0] as usize..pair[1] as usize]
                    .iter()
                    .fold(zero, |carry, &word| {
                        let (address, axis) = unpack(word);
                        expressions.fused_multiply_add32(matrix[address], vector[axis], carry)
                    })
            })
            .collect()
    }
}

fn real_vector(ty: &SolveValueType) -> Result<usize, Refusal> {
    let [length] = ty.dimensions() else {
        return Err(Refusal::Interface);
    };
    if ty.element_type() != REAL {
        return Err(Refusal::Interface);
    }
    Ok(*length as usize)
}

fn unpack(word: u64) -> (usize, usize) {
    ((word >> u32::BITS) as usize, (word as u32) as usize)
}
