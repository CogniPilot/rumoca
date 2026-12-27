//! Verify the emitted blocked loop program against its original typed callable.

use rumoca_ir_solve::{
    SolvePureCallOutputKind, SolvePureCallOwnerId, SolvePureCallTable, SolveRealFormat,
    SolveScalarType,
};

use super::loop_program::{LoopProgram, evaluate, factor_and_solve, solve_blocked};
use super::trace::MAX_TRACE_CELLS;
use super::{PackedSubstitutionRefusal as Refusal, Trace, checked_result};

/// Exact expression equality is required even for a factor entry the caller
/// does not currently read. Integer indexing must resolve throughout.
pub(super) fn prove_column_solve(
    table: &SolvePureCallTable,
    id: SolvePureCallOwnerId,
) -> Result<LoopProgram, Refusal> {
    let owner = table.owner(id).ok_or(Refusal::Interface)?;
    let ([matrix, rhs], [solution, lower]) = (owner.inputs(), owner.outputs()) else {
        return Err(Refusal::Interface);
    };
    let [size] = rhs.dimensions() else {
        return Err(Refusal::Interface);
    };
    let real = SolveScalarType::Real {
        format: SolveRealFormat::Binary32,
    };
    let n = *size as usize;
    if !(2..=64).contains(&n)
        || matrix.dimensions() != [*size, *size]
        || rhs.element_type() != real
        || matrix.element_type() != real
        || solution.kind() != SolvePureCallOutputKind::Result
        || lower.kind() != SolvePureCallOutputKind::Result
        || solution.value_type() != rhs
        || lower.value_type() != matrix
        || !owner.body().assigned_state_types().is_empty()
        || owner.body().runtime_tensor_count() != 0
    {
        return Err(Refusal::Interface);
    }
    let mut trace = Trace::for_square_solve(table, 2_000_000, n);
    let inputs = vec![
        trace.expressions.real_inputs(0, n * n),
        trace.expressions.real_inputs(1, n),
    ];
    let actual = trace
        .owner(id, inputs.clone(), vec![])
        .ok_or(Refusal::Trace {
            operation: trace.first_refusal,
        })?;
    if trace.deferred_len() != 0 {
        return Err(Refusal::Result);
    }
    for split in [n, 32].into_iter().take(if n > 32 { 2 } else { 1 }) {
        let plan = factor_and_solve(n, split);
        let expected =
            evaluate(&plan, &inputs, None, &mut trace.expressions).ok_or(Refusal::Result)?;
        if expected.guards.is_empty() && actual.values == expected.outputs {
            return Ok(plan);
        }
    }
    Err(Refusal::Result)
}

pub(super) fn prove_blocked_solve(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
) -> Result<LoopProgram, Refusal> {
    let definition = table.owner(owner).ok_or(Refusal::Interface)?;
    let [lower, rhs] = definition.inputs() else {
        return Err(Refusal::Interface);
    };
    let [rows] = rhs.dimensions() else {
        return Err(Refusal::Interface);
    };
    let real = SolveScalarType::Real {
        format: SolveRealFormat::Binary64,
    };
    let cells = lower.scalar_count() as usize;
    if *rows == 0
        || lower.dimensions() != [*rows, *rows]
        || lower.element_type() != real
        || rhs.element_type() != real
        || cells > MAX_TRACE_CELLS
        || !definition
            .outputs()
            .first()
            .is_some_and(|output| output.value_type() == rhs)
        || !definition.body().assigned_state_types().is_empty()
        || definition.body().runtime_tensor_count() != 0
    {
        return Err(Refusal::Interface);
    }
    let rows = *rows as usize;
    let mut trace = Trace::new(table, 500_000);
    let matrix = trace.expressions.real_inputs(0, cells);
    let rhs = trace.expressions.real_inputs(1, rows);
    let plan = solve_blocked(rows);
    let inputs = vec![matrix, rhs];
    let expected = evaluate(&plan, &inputs, None, &mut trace.expressions).ok_or(Refusal::Result)?;
    let [expected] = expected.outputs.as_slice() else {
        return Err(Refusal::Result);
    };
    let actual = trace
        .owner(owner, inputs, Vec::new())
        .ok_or(Refusal::Trace {
            operation: trace.first_refusal,
        })?;
    if !checked_result(
        definition.outputs(),
        &actual.values,
        expected,
        &trace.expressions,
    ) {
        return Err(Refusal::Result);
    }
    Ok(plan)
}
