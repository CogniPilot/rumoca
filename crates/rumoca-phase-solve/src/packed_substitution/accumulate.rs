//! Verify the counted form of a fold that adds a packed lower triangle.

use rumoca_ir_solve::{
    CompactPatternLayout, SolveBinaryOperator, SolveOperation, SolveRealFormat, SolveRegisterHome,
    SolveRegisterId, SolveScalarType, TypedProgram,
};
use serde::Serialize;

use crate::literal_call_inputs::{LiteralCallInputs, packed_integer_layout};

use super::Trace;
use super::expression::{Expressions, Value};
use super::trace::MAX_TRACE_CELLS;

/// The counted loops for an exact invocation's checked private fold.
#[derive(Debug, Serialize)]
pub struct PackedLowerAccumulation {
    offsets: Vec<usize>,
    columns: Vec<usize>,
    rows: usize,
    mass_register: usize,
    final_cursor: i64,
}

impl PackedLowerAccumulation {
    pub(super) fn prove(entered: &LiteralCallInputs<'_>, ordinal: usize) -> Option<Self> {
        let (_, body) = entered.site();
        let SolveOperation::Fold {
            initial,
            captures,
            destinations,
            state_captures,
            continuation: None,
            ..
        } = body.operations().get(ordinal)?.operation()
        else {
            return None;
        };
        let (&[dense, cursor], &[mass, columns, ends], &[result, _]) =
            (initial.as_ref(), captures.as_ref(), destinations.as_ref())
        else {
            return None;
        };
        if !state_captures.is_empty() || !private_host_storage(body, mass, result) {
            return None;
        }
        let literals = entered.capture(ordinal, &[ends, columns]);
        let layout = packed_integer_layout(literals[0].as_deref()?, literals[1].as_deref()?)?;
        let cells = layout.rows().checked_mul(layout.rows())?;
        let cursor_interval = body.integer_intervals().register(cursor)?;
        let real = SolveScalarType::Real {
            format: SolveRealFormat::Binary64,
        };
        let shape = |register: SolveRegisterId, dimensions: &[u32]| {
            let ty = &body.register_types()[register.index()];
            ty.element_type() == real && ty.dimensions() == dimensions
        };
        let rows = u32::try_from(layout.rows()).ok()?;
        if cells > MAX_TRACE_CELLS
            || !shape(dense, &[rows, rows])
            || !shape(mass, &[u32::try_from(layout.len()).ok()?])
            || cursor_interval.low() != 0
            || cursor_interval.high() != 0
            || (0..layout.rows())
                .any(|row| layout.row(row).1.last().is_some_and(|&column| column > row))
        {
            return None;
        }
        let final_cursor = i64::try_from(layout.len()).ok()?;
        let mut trace = Trace::new(entered.call_table(), 250_000);
        let matrix = trace.expressions.real_inputs(0, cells);
        let packed = trace.expressions.real_inputs(1, layout.len());
        let (expected, offsets, layout_columns) =
            counted_result(&layout, matrix.clone(), &packed, &mut trace.expressions)?;
        let integer_table = |index: usize, arena: &mut Expressions| -> Option<Value> {
            Some(
                literals[index]
                    .as_deref()?
                    .iter()
                    .map(|&x| arena.integer(x))
                    .collect(),
            )
        };
        let bindings = [
            (dense, matrix),
            (cursor, vec![trace.expressions.integer(0)]),
            (mass, packed),
            (ends, integer_table(0, &mut trace.expressions)?),
            (columns, integer_table(1, &mut trace.expressions)?),
        ];
        let actual = trace.seeded_fold(body, ordinal, bindings)?;
        (actual == [expected, vec![trace.expressions.integer(final_cursor)]]).then_some(Self {
            offsets,
            columns: layout_columns,
            rows: layout.rows(),
            mass_register: mass.index(),
            final_cursor,
        })
    }
}

fn private_host_storage(
    body: &TypedProgram,
    mass: SolveRegisterId,
    result: SolveRegisterId,
) -> bool {
    let homes = body.storage_plan().aliases().registers();
    matches!(homes[mass.index()], SolveRegisterHome::InputSlot { .. })
        && matches!(
            homes[result.index()],
            SolveRegisterHome::Own
                | SolveRegisterHome::Register { .. }
                | SolveRegisterHome::OutputSlot { .. }
        )
}

fn counted_result(
    layout: &CompactPatternLayout,
    mut dense: Value,
    packed: &Value,
    expressions: &mut Expressions,
) -> Option<(Value, Vec<usize>, Vec<usize>)> {
    let mut offsets = vec![0];
    let mut columns = Vec::with_capacity(layout.len());
    for row in 0..layout.rows() {
        let (entries, row_columns) = layout.row(row);
        offsets.push(entries.end);
        columns.extend_from_slice(row_columns);
        for (entry, &column) in entries.zip(row_columns) {
            let index = row * layout.rows() + column;
            dense[index] =
                expressions.real_binary(SolveBinaryOperator::Add, dense[index], packed[entry])?;
        }
    }
    Some((dense, offsets, columns))
}
