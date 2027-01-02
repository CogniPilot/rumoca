#[cfg(test)]
mod tests;

use super::json_u64;
use crate::msl_tools::band_table::{BandTable, BandTableRunScope, ExitReason};
use anyhow::Result;
use rumoca_msl_quality::standalone::{self, Exclusion, StandaloneTargets};
use rumoca_msl_quality::{BandLabel, ModelStage};
use serde_json::Value;

/// Use a single denominator throughout a report, including baseline deltas.
/// This projection never changes the stored evidence or its digest.
pub(super) fn report_targets(quality: &mut Value) -> Result<Option<StandaloneTargets>> {
    let targets = standalone::snapshot_targets(quality)?;
    if let Some(targets) = &targets {
        let mut compiled = 0usize;
        for name in &targets.model_names {
            let stage: ModelStage =
                serde_json::from_value(quality["model_states"][name]["stage"].clone())?;
            if !matches!(stage, ModelStage::FailedAt(_)) {
                compiled += 1;
            }
        }
        quality["compiled_examples"] = compiled.into();
        quality["sim_target_models"] = targets.model_names.len().into();
    }
    Ok(targets)
}

pub(super) fn render(
    table: &BandTable,
    quality: &Value,
    targets: &StandaloneTargets,
) -> Result<String> {
    let trace = &quality["trace_accuracy_stats"];
    let total = targets.model_names.len();
    if total == 0
        || table.run_scope != BandTableRunScope::Full
        || quality["run_scope"] != "full"
        || quality["parity_measured"] != true
        || quality["git_commit"] != table.git_commit
        || json_u64(quality, "sim_target_models") != Some(total as u64)
        || json_u64(trace, "models_compared") != Some(table.models_compared() as u64)
    {
        return Ok(String::new());
    }
    let (Some(skipped), Some(missing), Some(nonidentifiable)) = (
        json_u64(trace, "skipped_models"),
        json_u64(trace, "missing_trace_models"),
        json_u64(trace, "trace_nonidentifiable_models"),
    ) else {
        return Ok(String::new());
    };
    let legacy = quality.get("standalone_exclusions").is_none();
    let rows = table
        .rows
        .iter()
        .filter(|row| !legacy || !targets.exclusions.contains_key(&row.model_name));
    let names: Vec<_> = rows.clone().map(|row| row.model_name.clone()).collect();
    targets.validate_targets(&names, true)?;
    let partial = targets
        .exclusions
        .values()
        .filter(|e| matches!(e, Exclusion::Partial))
        .count();
    let components = targets.exclusions.len() - partial;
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
    Ok(format!(
        "\n**Standalone examples** {high}/{total} strict-high ({:.2}%) at `{}`. \
         {} compared, {skipped} skipped, {missing} missing, {nonidentifiable} nonidentifiable. \
         {incomplete} failed or did not run. Compiler checks also cover {partial} partial classes and \
         {components} components requiring an enclosing model.\n",
        100.0 * high as f64 / total as f64,
        super::short_commit(&table.git_commit),
        table.models_compared(),
    ))
}
