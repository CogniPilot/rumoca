//! Scalar and prepared rows use the same checked table operations.

use super::{EvalSolveError, LinearOp, RowEvalContext, get, set};
use rumoca_core::table_runtime::{
    TableRuntimeError, eval_table_bound_value_in, eval_time_table_next_event_at,
};

pub(super) fn apply_table_op(
    regs: &mut [f64],
    initialized: &mut [bool],
    op: &LinearOp,
    context: RowEvalContext<'_>,
    span: Option<rumoca_core::Span>,
) -> Result<(), EvalSolveError> {
    let tables = context.external_tables.unwrap_or(&[]);
    let read = |reg| get(regs, initialized, reg, span);
    let (dst, value) = match *op {
        LinearOp::TableBounds { dst, table_id, max } => {
            let id = read(table_id)?;
            let operation = if max { "bounds max" } else { "bounds min" };
            let value = eval_table_bound_value_in(id, max, tables)
                .map_err(|error| external_table_error(operation, id, None, error))?;
            (dst, value)
        }
        LinearOp::TableLookup {
            quantity,
            dst,
            table_id,
            column,
            input,
            clock,
        } => {
            let id = read(table_id)?;
            let column = read(column)?;
            let clock = clock.map(|axis| axis.try_map(read)).transpose()?;
            let value = quantity
                .evaluate_at(id, column, read(input)?, clock, tables)
                .map_err(|error| external_table_error("lookup", id, Some(column), error))?;
            (dst, value)
        }
        LinearOp::TableNextEvent {
            dst,
            table_id,
            time,
            clock,
        } => {
            let id = read(table_id)?;
            let clock = clock.map(|axis| axis.try_map(read)).transpose()?;
            let value = eval_time_table_next_event_at(id, read(time)?, clock, tables)
                .map_err(|error| external_table_error("next event", id, None, error))?;
            (dst, value)
        }
        _ => {
            return Err(EvalSolveError::InvalidLinearOp {
                helper: "table",
                op: op.kind_name(),
            });
        }
    };
    set(regs, initialized, dst, value, span)
}

pub(super) fn external_table_error(
    operation: &'static str,
    table_id: f64,
    column: Option<f64>,
    error: TableRuntimeError,
) -> EvalSolveError {
    EvalSolveError::ExternalTable {
        operation,
        table_id,
        column,
        reason: error.to_string(),
    }
}
