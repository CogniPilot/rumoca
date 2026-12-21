//! WGSL statement bodies for Solve rows the kernel templates assign by ordinal.

use crate::errors::render_err;
use minijinja::Value;

use super::{
    PrintedExtrema, RenderResult, SolveNativeFamilyValue, SolveRowCConfig, SolveRowDialect,
    SolveRowValue, SolveRowsValue, SolveScalarFallbackRowsValue, native_family_access_overrides,
    render_solve_program_wgsl_statements, render_solve_row_typed_wgsl_statements,
};

pub(in crate::codegen) fn render_solve_fallback_wgsl_statements_function(
    state: &minijinja::State,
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
    let extrema = PrintedExtrema::of(state);
    let dialect = SolveRowDialect::Wgsl(&extrema);
    let mut statements = String::new();
    for (program_index, targets) in targets_by_program {
        let ops = programs.programs().get(program_index).ok_or_else(|| {
            render_err(format!(
                "WGSL fallback row references missing program {program_index}"
            ))
        })?;
        statements.push_str("{\n");
        statements.push_str(&render_solve_program_wgsl_statements(
            ops, &targets, &cfg, dialect,
        )?);
        statements.push_str("}\n");
    }
    Ok(statements)
}

pub(in crate::codegen) fn render_solve_wgsl_tuple_statements(
    state: &minijinja::State,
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
    render_solve_program_wgsl_statements(
        row.ops(),
        &targets,
        &SolveRowCConfig::from_value(&config),
        SolveRowDialect::Wgsl(&PrintedExtrema::of(state)),
    )
}

pub(in crate::codegen) fn render_solve_native_family_wgsl_statements_function(
    state: &minijinja::State,
    family: Value,
    target: Value,
    config: Value,
) -> RenderResult {
    let Some(family) = family.downcast_object_ref::<SolveNativeFamilyValue>() else {
        return Err(render_err(
            "render_solve_native_family_wgsl_statements expects a native family from solve_blocks",
        ));
    };
    let target = target
        .as_str()
        .ok_or_else(|| render_err("native family WGSL statement target must be a string"))?;
    let cfg = SolveRowCConfig::from_value(&config);
    let overrides = native_family_access_overrides(family.family(), &cfg)?;
    render_solve_row_typed_wgsl_statements(
        &family.family().base_ops,
        &overrides,
        0,
        target,
        &cfg,
        SolveRowDialect::Wgsl(&PrintedExtrema::of(state)),
    )
}

pub(in crate::codegen) fn render_solve_row_output_wgsl_statements_function(
    state: &minijinja::State,
    row: Value,
    output_ordinal: Value,
    target: Value,
    config: Value,
) -> RenderResult {
    let typed = row
        .downcast_object_ref::<SolveRowValue>()
        .ok_or_else(|| render_err("WGSL statement rendering requires a typed solve row"))?;
    let output_ordinal = output_ordinal
        .as_usize()
        .ok_or_else(|| render_err("solve row output ordinal must be a non-negative integer"))?;
    let target = target
        .as_str()
        .ok_or_else(|| render_err("solve row WGSL statement target must be a string"))?;
    let cfg = SolveRowCConfig::from_value(&config);
    render_solve_row_typed_wgsl_statements(
        typed.ops(),
        &std::collections::HashMap::new(),
        output_ordinal,
        target,
        &cfg,
        SolveRowDialect::Wgsl(&PrintedExtrema::of(state)),
    )
}
