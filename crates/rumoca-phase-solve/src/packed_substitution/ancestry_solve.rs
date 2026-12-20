//! Check a packed ancestry substitution with row-start indexing.

use rumoca_ir_solve::{MAX_UNROLLED_OPERATIONS, SolveScalarType, SolveValueType};
use serde::Serialize;

use super::loop_program::{self, LoopProgram};
use super::{PackedSubstitutionRefusal as Refusal, Trace, checked_result, index_input};
use crate::literal_call_inputs::LiteralCallInputs;

/// Compact ordered rows used by the verified substitution on a native host.
#[derive(Debug, Serialize)]
#[serde(transparent)]
pub struct PackedAncestrySolve(LoopProgram);

impl PackedAncestrySolve {
    pub(super) fn into_program(self) -> LoopProgram {
        self.0
    }

    /// `budget` is the target's straight-line operation budget (SOLVE-C150).
    pub fn prove(invocation: &LiteralCallInputs<'_>, budget: usize) -> Result<Self, Refusal> {
        let ancestry = invocation
            .ancestry_row_starts(3, 4)
            .ok_or(Refusal::Layout)?;
        let layout = ancestry.layout();
        let table = invocation.call_table();
        let (owner, body) = invocation.site();
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        let [factor, rhs, inverse, offsets, columns] = definition.inputs() else {
            return Err(Refusal::Interface);
        };
        let rows = layout.rows();
        let entries = layout.len();
        let format = table.arithmetic().real_format();
        let real = SolveScalarType::Real { format };
        if !std::ptr::eq(definition.body(), body)
            || entries > MAX_UNROLLED_OPERATIONS
            || !is_vector(factor, entries, real)
            || !is_vector(rhs, rows, real)
            || !is_vector(inverse, rows, real)
            || offsets.dimensions() != [(rows + 1) as u32]
            || columns.dimensions() != [entries as u32]
            || !body.assigned_state_types().is_empty()
            || body.runtime_tensor_count() != 0
        {
            return Err(Refusal::Interface);
        }

        let mut trace = Trace::for_ancestry(table, 12_000_000, layout);
        let factor = trace.expressions.real_inputs(0, entries);
        let rhs = trace.expressions.real_inputs(1, rows);
        let inverse = trace.expressions.real_inputs(2, rows);
        let starts = index_input(invocation, 3, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let columns = index_input(invocation, 4, &mut trace.expressions).ok_or(Refusal::Layout)?;
        let arguments = vec![factor, rhs, inverse, starts, columns];
        let program =
            loop_program::expand_within(loop_program::substitute(layout), budget).in_format(format);
        let expected = loop_program::evaluate(&program, &arguments, None, &mut trace.expressions)
            .ok_or(Refusal::Result)?;
        let actual = trace
            .owner(owner, arguments, Vec::new())
            .ok_or(Refusal::Trace {
                operation: trace.first_refusal,
            })?;
        let [result] = expected.outputs.as_slice() else {
            return Err(Refusal::Result);
        };
        if !checked_result(
            definition.outputs(),
            &actual.values,
            result,
            &trace.expressions,
        ) {
            return Err(Refusal::Result);
        }
        Ok(Self(program))
    }
}

fn is_vector(ty: &SolveValueType, length: usize, element: SolveScalarType) -> bool {
    ty.element_type() == element && ty.dimensions() == [length as u32]
}
