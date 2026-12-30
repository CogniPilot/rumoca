use super::json_u64;
use crate::msl_tools::band_table::{BandTable, BandTableRunScope, ExitReason};
use crate::standalone::{self, Exclusion};
use anyhow::Result;
use rumoca_msl_quality::BandLabel;
use serde_json::Value;

#[cfg(test)]
mod tests;

/// Keep the fixed gate and the standalone subset visible together. A shard
/// cannot establish either percentage, even if all its rows are high.
pub(super) fn render(table: &BandTable, quality: &Value) -> Result<String> {
    let trace = &quality["trace_accuracy_stats"];
    if table.run_scope != BandTableRunScope::Full
        || quality["run_scope"] != "full"
        || quality["parity_measured"] != true
        || quality["git_commit"] != table.git_commit
        || json_u64(quality, "sim_target_models") != Some(table.rows.len() as u64)
        || json_u64(trace, "models_compared") != Some(table.models_compared() as u64)
    {
        return Ok(String::new());
    }
    let (Some(version), Some(skipped), Some(missing), Some(nonidentifiable)) = (
        quality["msl_version"].as_str(),
        json_u64(trace, "skipped_models"),
        json_u64(trace, "missing_trace_models"),
        json_u64(trace, "trace_nonidentifiable_models"),
    ) else {
        return Ok(String::new());
    };
    let partials = serde_json::from_value(quality["partial_model_names"].clone())?;
    let targets = standalone::select(
        version,
        table.rows.iter().map(|row| row.model_name.as_str()),
        &partials,
    )?;
    let total = targets.model_names.len();
    let partial = targets
        .exclusions
        .values()
        .filter(|e| matches!(e, Exclusion::Partial))
        .count();
    if total == 0
        || targets.exclusions.is_empty()
        || json_u64(quality, "partial_models") != Some(partial as u64)
        || partials.len() != partial
    {
        return Ok(String::new());
    }
    let rows = table
        .rows
        .iter()
        .filter(|row| !targets.exclusions.contains_key(&row.model_name));
    let high = rows
        .clone()
        .filter(|row| row.band == BandLabel::High)
        .count();
    let incomplete = rows
        .filter(|row| {
            matches!(
                row.exit_reason,
                Some(ExitReason::SimFailed | ExitReason::NotAttempted)
            )
        })
        .count();
    let components = targets.exclusions.len() - partial;
    Ok(format!(
        "\n**Standalone examples** {high}/{total} strict-high ({:.2}%). \
         {incomplete} failed or did not run. The list excludes {partial} partial classes and \
         {components} components requiring an enclosing model.\n\n\
         **Fixed gate** {}/{} strict-high at `{}`. {} compared, {skipped} skipped, {missing} missing, \
         {nonidentifiable} nonidentifiable.\n",
        100.0 * high as f64 / total as f64,
        table.strict_high_models(),
        table.rows.len(),
        super::short_commit(&table.git_commit),
        table.models_compared(),
    ))
}
