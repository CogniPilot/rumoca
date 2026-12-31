//! Register dependencies of external table and random state operations.

use super::{
    DependencyRegisters, LinearOp, Span, StructuralPatternError, copy_dependency,
    set_range_dependency, set_union_dependency,
};
use rumoca_core::table_runtime::table_inputs;

pub(super) fn apply_runtime_dependency(
    registers: &mut DependencyRegisters,
    operation: &LinearOp,
    span: Option<Span>,
) -> Result<(), StructuralPatternError> {
    match operation {
        LinearOp::TableBounds { dst, table_id, .. } => {
            copy_dependency(registers, *dst, *table_id, span)
        }
        LinearOp::TableLookup {
            dst,
            table_id,
            column,
            input,
            clock,
            ..
        } => set_union_dependency(
            registers,
            *dst,
            table_inputs([*table_id, *column, *input], *clock),
            span,
        ),
        LinearOp::TableNextEvent {
            dst,
            table_id,
            time,
            clock,
        } => set_union_dependency(
            registers,
            *dst,
            table_inputs([*table_id, *time], *clock),
            span,
        ),
        LinearOp::RandomInitialState {
            dst,
            local_seed,
            global_seed,
            ..
        } => set_union_dependency(registers, *dst, [*local_seed, *global_seed], span),
        LinearOp::RandomResult {
            dst,
            state_start,
            state_len,
            ..
        }
        | LinearOp::RandomState {
            dst,
            state_start,
            state_len,
            ..
        } => set_range_dependency(registers, *dst, *state_start, *state_len, span),
        LinearOp::ImpureRandomInit { dst, seed } => copy_dependency(registers, *dst, *seed, span),
        LinearOp::ImpureRandom { dst, id, .. } => copy_dependency(registers, *dst, *id, span),
        LinearOp::ImpureRandomInteger {
            dst,
            id,
            imin,
            imax,
            ..
        } => set_union_dependency(registers, *dst, [*id, *imin, *imax], span),
        _ => unreachable!("runtime dependency operation is classified by the exhaustive caller"),
    }
}
