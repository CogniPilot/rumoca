//! Verify the emitted blocked loop program against its original typed callable.

use rumoca_ir_solve::{SolvePureCallOwnerId, SolvePureCallTable, SolveRealFormat, SolveScalarType};

use super::loop_program::{LoopProgram, evaluate, solve_blocked};
use super::trace::MAX_TRACE_CELLS;
use super::{PackedSubstitutionRefusal as Refusal, Trace, checked_result};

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
