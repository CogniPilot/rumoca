//! Prove the ordered rank-one update and its two-column host schedule.

mod arithmetic;

use rumoca_ir_solve::{
    SolveOperation, SolvePureCallOutputKind, SolvePureCallOwnerId, SolvePureCallTable,
    SolveScalarType,
};
use serde::Serialize;

use super::PackedSubstitutionRefusal as Refusal;
use super::trace::{MAX_TRACE_CELLS, Trace};
use arithmetic::{REAL, ROW_LANES, RankArithmetic};

/// The compact schedule shared by host emitters after checking the exact owner.
#[derive(Debug, Serialize)]
pub struct RankOneUpdate {
    rows: usize,
    row_lanes: usize,
    arithmetic: RankArithmetic,
}

impl RankOneUpdate {
    pub fn prove(table: &SolvePureCallTable, owner: SolvePureCallOwnerId) -> Result<Self, Refusal> {
        let definition = table.owner(owner).ok_or(Refusal::Interface)?;
        let [matrix, vector, sign] = definition.inputs() else {
            return Err(Refusal::Interface);
        };
        let [rows, columns] = matrix.dimensions() else {
            return Err(Refusal::Interface);
        };
        let [factor, rank, assertions @ ..] = definition.outputs() else {
            return Err(Refusal::Interface);
        };
        let cells = matrix.scalar_count() as usize;
        let integer = rank.value_type().element_type();
        let body = definition.body();
        if rows != columns
            || *rows < 2
            || cells > MAX_TRACE_CELLS
            || matrix.element_type() != REAL
            || vector.element_type() != REAL
            || vector.dimensions() != [*rows]
            || sign.element_type() != SolveScalarType::Boolean
            || !sign.dimensions().is_empty()
            || factor.kind() != SolvePureCallOutputKind::Result
            || factor.value_type() != matrix
            || rank.kind() != SolvePureCallOutputKind::Result
            || !rank.value_type().dimensions().is_empty()
            || !matches!(integer, SolveScalarType::Integer(_))
            || assertions
                .iter()
                .any(|out| out.kind() != SolvePureCallOutputKind::AssertionPredicate)
            || !body
                .operations()
                .iter()
                .any(|entry| matches!(entry.operation(), SolveOperation::Fold { .. }))
            || !body.assigned_state_inputs().is_empty()
            || !body.assigned_state_outputs().is_empty()
            || body.runtime_tensor_count() != 0
        {
            return Err(Refusal::Interface);
        }
        let rows = *rows as usize;
        for add in [true, false] {
            let mut trace = Trace::new(table, 12_000_000);
            let e = &mut trace.expressions;
            e.keep_arithmetic_guards();
            let matrix = e.real_inputs(0, cells);
            let work = e.real_inputs(1, rows);
            let sign = e.boolean(add);
            let expected = arithmetic::sequential(e, matrix.clone(), work.clone(), integer, add)
                .ok_or(Refusal::Result)?;
            let actual = trace
                .owner(owner, vec![matrix, work, vec![sign]], Vec::new())
                .ok_or(Refusal::Trace {
                    operation: trace.first_refusal,
                })?;
            let [factor, rank, checks @ ..] = actual.values.as_slice() else {
                return Err(Refusal::Result);
            };
            if factor != &expected.0
                || rank.as_slice() != [expected.1]
                || assertions.len() != checks.len()
                || checks.iter().any(|check| {
                    check.len() != 1 || trace.expressions.known_bool(check[0]) != Some(true)
                })
            {
                return Err(Refusal::Result);
            }
            arithmetic::verify(rows, integer, add).ok_or(Refusal::Result)?;
        }
        Ok(Self {
            rows,
            row_lanes: ROW_LANES,
            arithmetic: RankArithmetic::prepare().ok_or(Refusal::Result)?,
        })
    }
}
