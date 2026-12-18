//! WGSL statement bodies for Solve rows the kernel templates assign by ordinal.

use crate::errors::render_err;
use minijinja::Value;

use super::{
    RenderResult, SolveRowCConfig, SolveRowValue, SolveRowsValue, SolveScalarFallbackRowsValue,
    render_solve_program_wgsl_statements,
};

pub(in crate::codegen) fn render_solve_fallback_wgsl_statements_function(
    programs: Value,
    fallback_rows: Value,
    config: Value,
) -> RenderResult {
    let programs = programs
        .downcast_object_ref::<SolveRowsValue>()
        .ok_or_else(|| render_err("WGSL fallback statement rendering requires typed programs"))?;
    let fallback_rows = fallback_rows
        .downcast_object_ref::<SolveScalarFallbackRowsValue>()
        .ok_or_else(|| render_err("WGSL fallback statement rendering requires typed rows"))?;
    let cfg = SolveRowCConfig::from_value(&config);
    let mut targets_by_program =
        std::collections::BTreeMap::<usize, std::collections::HashMap<usize, String>>::new();
    for row in fallback_rows.rows() {
        targets_by_program
            .entry(row.row_index)
            .or_default()
            .insert(row.output_ordinal, format!("next[{}u]", row.output_index));
    }
    let mut statements = String::new();
    for (program_index, targets) in targets_by_program {
        let ops = programs.programs().get(program_index).ok_or_else(|| {
            render_err(format!(
                "WGSL fallback row references missing program {program_index}"
            ))
        })?;
        statements.push_str("{\n");
        statements.push_str(&render_solve_program_wgsl_statements(ops, &targets, &cfg)?);
        statements.push_str("}\n");
    }
    Ok(statements)
}

pub(in crate::codegen) fn render_solve_wgsl_tuple_statements(
    row: Value,
    count: usize,
    config: Value,
) -> RenderResult {
    let row = row
        .downcast_object_ref::<SolveRowValue>()
        .ok_or_else(|| render_err("WGSL tuple rendering requires a typed Solve row"))?;
    let targets = (0..count)
        .map(|index| (index, format!("next[{index}u]")))
        .collect();
    render_solve_program_wgsl_statements(row.ops(), &targets, &SolveRowCConfig::from_value(&config))
}
