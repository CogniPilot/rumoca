//! Prove that an entered call only moves input cells into its result.

use rumoca_ir_solve::{
    MAX_UNROLLED_OPERATIONS, SolvePureCallOutputKind, SolveScalarType, SolveValueType,
};
use serde::Serialize;

use super::expression::Value;
use super::loop_program::{self, Buffer, Index, IndexTable, LoopProgram};
use super::trace::MAX_TRACE_CELLS;
use super::{PackedSubstitutionRefusal as Refusal, Trace, checked_result, index_input};
use crate::literal_call_inputs::LiteralCallInputs;

const PROOF_WORK: usize = 2_000_000;

/// SOLVE-C147: with the entered literal Integer tables and Boolean
/// arguments, the owner's single Real result is, cell by cell, exactly one
/// cell of one Real input, and every assertion it checks holds. The target
/// prints the result as a gather through one literal address table; no
/// arithmetic is involved, so every bit is the input's.
#[derive(Debug, Serialize)]
#[serde(transparent)]
pub struct LiteralGather(LoopProgram);

impl LiteralGather {
    pub(super) fn into_program(self) -> LoopProgram {
        self.0
    }

    pub fn prove(invocation: &LiteralCallInputs<'_>) -> Result<Self, Refusal> {
        let table = invocation.call_table();
        let (owner, body) = invocation.site();
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        let format = table.arithmetic().real_format();
        let real = SolveScalarType::Real { format };
        let result = definition.outputs().first().ok_or(Refusal::Interface)?;
        let result_cells = cells(result.value_type()).ok_or(Refusal::Interface)?;
        if !std::ptr::eq(definition.body(), body)
            || !body.assigned_state_types().is_empty()
            || body.runtime_tensor_count() != 0
            || result.kind() != SolvePureCallOutputKind::Result
            || result.value_type().element_type() != real
            || result_cells == 0
            || result_cells > MAX_UNROLLED_OPERATIONS
        {
            return Err(Refusal::Interface);
        }
        let mut trace = Trace::in_table_format(table, PROOF_WORK);
        let mut arguments = Vec::with_capacity(definition.inputs().len());
        let mut source = None;
        for (input, ty) in definition.inputs().iter().enumerate() {
            let argument = if invocation.input(input).is_some() {
                index_input(invocation, input, &mut trace.expressions)
            } else if let Some(value) = invocation.boolean(input) {
                Some(vec![trace.expressions.boolean(value)])
            } else if ty.element_type() == real && source.is_none() {
                let count = cells(ty).filter(|&count| count <= MAX_TRACE_CELLS);
                source = count.map(|count| (input, count));
                count.map(|count| trace.expressions.real_inputs(input, count))
            } else {
                None
            };
            arguments.push(argument.ok_or(Refusal::Layout)?);
        }
        let (source, source_cells) = source.ok_or(Refusal::Layout)?;
        let completed =
            trace
                .owner(owner, arguments.clone(), Vec::new())
                .ok_or(Refusal::Trace {
                    operation: trace.first_refusal,
                })?;
        let addresses = completed
            .values
            .first()
            .ok_or(Refusal::Result)?
            .iter()
            .map(|&cell| match trace.expressions.input_of(cell) {
                Some((input, element)) if input == source => Some(element),
                _ => None,
            })
            .collect::<Option<Vec<_>>>()
            .ok_or(Refusal::Result)?;
        let program = gather(source, source_cells, addresses).in_format(format);
        let expected = loop_program::evaluate(&program, &arguments, None, &mut trace.expressions)
            .ok_or(Refusal::Result)?;
        let [expected]: [Value; 1] = expected.outputs.try_into().map_err(|_| Refusal::Result)?;
        if !checked_result(
            definition.outputs(),
            &completed.values,
            &expected,
            &trace.expressions,
        ) {
            return Err(Refusal::Result);
        }
        Ok(Self(program))
    }
}

fn cells(ty: &SolveValueType) -> Option<usize> {
    ty.dimensions()
        .iter()
        .try_fold(1usize, |count, &extent| count.checked_mul(extent as usize))
}

/// `result[k] = source[addresses[k]]` for every result cell.
fn gather(source: usize, source_cells: usize, addresses: Vec<usize>) -> LoopProgram {
    let length = addresses.len();
    let address = Index::Local("cell").lookup("addresses");
    LoopProgram {
        symbol_hint: "literal_gather",
        real_format: rumoca_ir_solve::SolveRealFormat::Binary64,
        direct_result: false,
        tables: vec![IndexTable {
            name: "addresses",
            values: addresses,
        }],
        buffers: vec![
            Buffer {
                name: "source",
                length: source_cells,
                input: Some(source),
                output: None,
            },
            Buffer {
                name: "result",
                length,
                input: None,
                output: Some(0),
            },
        ],
        body: vec![loop_program::independent_range(
            "cell",
            Index::Literal(length),
            vec![Index::Local("cell").store("result", address.read("source"))],
        )],
        status_output: None,
        tile: Vec::new(),
    }
}
