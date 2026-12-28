#[cfg(test)]
mod asset_tests;
mod budget_metadata;
mod cohort;
pub(super) mod per_model_migration;
pub(super) mod ratchet;
pub(super) mod reference_boundary;
#[cfg(test)]
mod tests;

use anyhow::{Context, Result, bail, ensure};
use serde::{Deserialize, Deserializer};
use sha2::{Digest, Sha256};
use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};

use super::VerifyMslParityArgs;
use per_model_migration::{ensure_initialization_not_lost, with_old_side_states};
use reference_boundary::{ReferenceBoundaryMigration, validate_reference_boundary_migration};
use rumoca_msl_quality::stage_drops::{ReviewedStageDrops, parse_reviewed_stage_drops};

const MSL_QUALITY_BASELINE_ASSET_URL: &str = "https://github.com/CogniPilot/rumoca/releases/download/msl-quality-baseline/msl_quality_baseline.json";
pub(super) const MSL_QUALITY_BASELINE_FALLBACK_REL: &str =
    "crates/rumoca-test-msl/tests/msl_tests/msl_quality_baseline.json";
const MSL_QUALITY_GATE_VERSION: u64 = rumoca_msl_quality::MSL_QUALITY_GATE_VERSION as u64;
/// The reviewed boundary just behind the checked-in one.
const PREVIOUS_REFERENCE_BOUNDARY_VERSION: u64 = MSL_QUALITY_GATE_VERSION - 1;
/// The version of the promoted release asset, the oldest reviewed boundary a
/// promoted source may carry; every reviewed boundary from it up to
/// [`PREVIOUS_REFERENCE_BOUNDARY_VERSION`] resolves to its checked-in migration.
const PROMOTED_REFERENCE_BOUNDARY_VERSION: u64 = 8;
const PARTIAL_MIGRATION_TO_QUALITY_GATE_VERSION: u64 = 4;
const PREVIOUS_MSL_QUALITY_GATE_VERSION: u64 = 3;
const COMPARATOR_MIGRATION_FROM_QUALITY_GATE_VERSION: u64 = 2;
const BRIDGED_PROMOTED_QUALITY_GATE_VERSION: u64 = 1;
const MSL_QUALITY_RUN_SCOPE: &str = "full";
const BRIDGED_PROMOTED_GIT_COMMIT: &str = "08fac54846fd73a3471bafc6609a0d34e74f9fe3";
const BRIDGED_PROMOTED_SHA256: &str =
    "2b0a478b922583106342272bbf85411c539d50d9b9e0ca54c4dbb87621f05fe8";
const BRIDGED_PROMOTED_EVIDENCE_COMMITS: [&str; 4] = [
    "a499eb8f15bf6af9d28f5a7011e82edfe73803b4",
    "3fc9a6cb9c60e1137eb6151f29cb87e9ad35064b",
    "6d57e9644b4da542a5498ee42510551e7e7ade70",
    "5394156facb1e5ff9f099f21c0e833c4870c506f",
];
const CHECKED_DAE_FROM_CONTRACT: &str = "permissive-dae-v1";
const CHECKED_DAE_TO_CONTRACT: &str = "checked-dae-v1";
const V3_MIGRATION_CHANGE: &str = "reviewed-pointwise-oracle-boundaries-v1";
const V3_STRICT_HIGH_BEFORE: usize = 118;
const V3_STRICT_HIGH_AFTER: usize = 113;
const V3_POLICY_EXCLUDED_AFTER: usize = 9;
const V3_EXCLUDED_STRICT_HIGH_BEFORE: usize = 5;
const V3_EXCLUDED_NON_HIGH_BEFORE: usize = 4;
const V3_EXCLUSIONS_FILE: &str =
    "crates/rumoca-test-msl/tests/msl_tests/msl_trace_compare_exclusions.json";
const V3_EXCLUSIONS_SHA256: &str =
    "e064ffb80771c1e231e849afcaa25cc2a08b8b7f9bf449bf8651905e5dcdc4d0";
const V4_MIGRATION_CHANGE: &str = "source-static-partial-cohort-v1";
const V4_EVIDENCE_GIT_COMMIT: &str = "5394156facb1e5ff9f099f21c0e833c4870c506f";
const V4_AFFECTED_DIAGNOSTIC_COHORT: &str =
    "failed-before-success-with-null-partial-classification";
const V4_PARTIAL_MODELS_BEFORE: usize = 11;
const V4_PARTIAL_MODELS_AFTER: usize = 13;
#[derive(Debug, Clone, Deserialize)]
struct MslQualityBaselineHeader {
    quality_gate_version: u64,
    #[serde(skip)]
    document_sha256: String,
    run_scope: String,
    #[serde(default)]
    git_commit: String,
    #[serde(deserialize_with = "deserialize_omc_version")]
    omc_version: String,
    sim_target_models: usize,
    #[serde(default)]
    omc_context_migration: Option<OmcContextMigration>,
    #[serde(default)]
    metric_schema_migration: Option<MetricSchemaMigration>,
    #[serde(default)]
    reference_boundary_migration: Option<ReferenceBoundaryMigration>,
    #[serde(default)]
    partial_classification_migration: Option<PartialClassificationMigration>,
    #[serde(default)]
    compiler_contract_migration: Option<CompilerContractMigrationHeader>,
    #[serde(default)]
    promoted_baseline_bridge: Option<PromotedBaselineBridge>,
    #[serde(default)]
    budget_metadata_correction: Option<budget_metadata::BudgetMetadataCorrection>,
    simulatable_attempted: usize,
    parse_models: usize,
    flatten_models: usize,
    dae_models: usize,
    compiled_models: usize,
    solve_models: usize,
    balanced_models: usize,
    unbalanced_models: usize,
    partial_models: usize,
    #[serde(default)]
    partial_model_names: BTreeSet<String>,
    balance_denominator: usize,
    initial_balanced_models: usize,
    initial_unbalanced_models: usize,
    sim_attempted: usize,
    ic_attempted: usize,
    ic_ok: usize,
    ic_solver_fail: usize,
    sim_ok: usize,
    runtime_ratio_stats: RuntimeRatioStats,
    trace_accuracy_stats: TraceAccuracyStats,
    #[serde(flatten)]
    cohort: cohort::CohortEvidence,
    /// Each model's stage, when the baseline records them. For a promoted
    /// asset that predates them, [`with_old_side_states`] fills them from the
    /// crossing's pinned evidence.
    #[serde(default)]
    model_states: Option<rumoca_msl_quality::ModelStates>,
}

impl MslQualityBaselineHeader {
    fn cohort_snapshot(&self) -> cohort::CohortSnapshot<'_> {
        cohort::CohortSnapshot {
            quality_gate_version: Some(self.quality_gate_version),
            evidence: &self.cohort,
            trace: &self.trace_accuracy_stats,
            runtime: &self.runtime_ratio_stats,
        }
    }
}

#[derive(Debug, Clone, Deserialize)]
struct CompilerContractMigrationHeader {
    from_contract: String,
    to_contract: String,
    evidence_git_commit: String,
    sim_target_models: usize,
}

#[derive(Debug, Clone, Deserialize)]
struct PromotedBaselineBridge {
    from_quality_gate_version: u64,
    from_git_commit: String,
    from_sha256: String,
    to_quality_gate_version: u64,
    sim_target_models: usize,
    evidence_git_commits: Vec<String>,
}

#[derive(Debug, Clone, Deserialize)]
struct OmcContextMigration {
    #[serde(deserialize_with = "deserialize_omc_version")]
    from_omc_version: String,
    #[serde(deserialize_with = "deserialize_omc_version")]
    to_omc_version: String,
    sim_target_models: usize,
}

#[derive(Debug, Clone, Deserialize, PartialEq, Eq)]
struct MetricSchemaMigration {
    from_quality_gate_version: u64,
    to_quality_gate_version: u64,
    change: String,
    strict_high_before: usize,
    strict_high_after: usize,
    policy_excluded_after: usize,
    excluded_strict_high_before: usize,
    excluded_non_high_before: usize,
    exclusions_file: String,
    exclusions_sha256: String,
}

#[derive(Debug, Clone, Deserialize)]
struct PartialClassificationMigration {
    from_quality_gate_version: u64,
    to_quality_gate_version: u64,
    change: String,
    evidence_git_commit: String,
    sim_target_models: usize,
    partial_models_before: usize,
    partial_models_after: usize,
    affected_diagnostic_cohort: String,
    affected_models: BTreeSet<String>,
    partial_model_names_after: BTreeSet<String>,
}

fn reviewed_partial_model_names() -> BTreeSet<String> {
    [
        "Modelica.Electrical.Analog.Examples.OpAmps.OpAmpCircuits.PartialOpAmp",
        "Modelica.Electrical.PowerConverters.Examples.ACAC.ExampleTemplates.Dimmer",
        "Modelica.Electrical.PowerConverters.Examples.ACDC.ExampleTemplates.Thyristor1Pulse",
        "Modelica.Electrical.PowerConverters.Examples.ACDC.ExampleTemplates.ThyristorBridge2Pulse",
        "Modelica.Electrical.PowerConverters.Examples.ACDC.ExampleTemplates.ThyristorBridge2mPulse",
        "Modelica.Electrical.PowerConverters.Examples.ACDC.ExampleTemplates.ThyristorCenterTap2Pulse",
        "Modelica.Electrical.PowerConverters.Examples.ACDC.ExampleTemplates.ThyristorCenterTap2mPulse",
        "Modelica.Electrical.PowerConverters.Examples.ACDC.ExampleTemplates.ThyristorCenterTapmPulse",
        "Modelica.Electrical.PowerConverters.Examples.DCAC.ExampleTemplates.SinglePhaseTwoLevel",
        "Modelica.Electrical.PowerConverters.Examples.DCDC.ExampleTemplates.ChopperBuckBoost",
        "Modelica.Electrical.PowerConverters.Examples.DCDC.ExampleTemplates.ChopperStepDown",
        "Modelica.Electrical.PowerConverters.Examples.DCDC.ExampleTemplates.ChopperStepUp",
        "Modelica.Electrical.PowerConverters.Examples.DCDC.ExampleTemplates.HBridge",
    ]
    .into_iter()
    .map(str::to_string)
    .collect()
}

fn reviewed_affected_partial_models() -> BTreeSet<String> {
    [
        "Modelica.Electrical.Analog.Examples.OpAmps.OpAmpCircuits.PartialOpAmp",
        "Modelica.Electrical.PowerConverters.Examples.ACAC.ExampleTemplates.Dimmer",
    ]
    .into_iter()
    .map(str::to_string)
    .collect()
}

#[derive(Debug, Clone, Deserialize)]
struct RuntimeRatioStats {
    system_ratio_both_success: DistributionMedian,
    wall_ratio_both_success: DistributionMedian,
}

#[derive(Debug, Clone, Deserialize)]
struct DistributionMedian {
    median: f64,
    #[serde(default)]
    sample_count: Option<usize>,
}

#[derive(Debug, Clone, Deserialize)]
struct TraceAccuracyStats {
    models_compared: usize,
    #[serde(default)]
    policy_excluded_models: usize,
    agreement_high: usize,
    agreement_minor: usize,
    agreement_deviation: usize,
    bad_channels_total: usize,
    severe_channels_total: usize,
    models_with_severe_channel: usize,
    models_with_any_channel_deviation: usize,
    violation_mass_total: f64,
    initial_condition: InitialConditionStats,
    state_selection: StateSelectionStats,
}

#[derive(Debug, Clone, Deserialize)]
struct InitialConditionStats {
    #[serde(default)]
    models_compared: Option<usize>,
    deviation_channels_total: usize,
    severe_channels_total: usize,
    violation_mass_total: f64,
}

#[derive(Debug, Clone, Deserialize)]
struct StateSelectionStats {
    #[serde(default)]
    models_compared: Option<usize>,
    exact_state_set_match_models: usize,
    total_rumoca_only_states: usize,
    total_omc_only_states: usize,
}

fn deserialize_omc_version<'de, D>(deserializer: D) -> std::result::Result<String, D::Error>
where
    D: Deserializer<'de>,
{
    let value = serde_json::Value::deserialize(deserializer)?;
    value
        .as_str()
        .map(str::trim)
        .filter(|version| !version.is_empty())
        .map(str::to_owned)
        .ok_or_else(|| serde::de::Error::custom("omc_version must be a non-empty string"))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum BaselineChoice {
    Promoted,
    CheckedInMigration,
}

/// The baseline the gate reads, and the raw promoted asset when one was
/// downloaded (the per-model rule's baseline).
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct ResolvedBaseline {
    pub(super) selected: PathBuf,
    pub(super) promoted_raw: Option<PathBuf>,
}

pub(super) fn resolve_msl_quality_baseline(
    root: &Path,
    args: &VerifyMslParityArgs,
) -> Result<ResolvedBaseline> {
    let only = |selected| ResolvedBaseline {
        selected,
        promoted_raw: None,
    };
    if let Some(path) = args.quality_baseline.as_ref() {
        let resolved = resolve_workspace_path(root, path);
        ensure!(
            resolved.is_file(),
            "explicit MSL quality baseline not found: {}",
            resolved.display()
        );
        load_baseline_header(&resolved)?;
        println!(
            "MSL quality baseline: using explicit {}",
            resolved.display()
        );
        return Ok(only(resolved));
    }

    let checked_in = checked_in_msl_quality_baseline_path(root);
    ensure!(
        checked_in.is_file(),
        "checked-in MSL quality baseline not found: {}",
        checked_in.display()
    );
    let checked_in_header = load_baseline_header(&checked_in)?;
    if !args.no_remote_quality_baseline
        && let Some(promoted) =
            download_promoted_asset(root, &AssetSource::for_run(args.promoted_asset.as_deref()))?
    {
        let promoted_header = with_old_side_states(
            root,
            &promoted,
            load_promoted_baseline_header(&promoted)?,
            &checked_in,
        )?;
        let selected = match choose_baseline(&promoted_header, &checked_in_header)? {
            BaselineChoice::Promoted => budget_metadata::selected_promoted_baseline(
                root,
                promoted.clone(),
                checked_in_header.budget_metadata_correction.as_ref(),
            )?,
            BaselineChoice::CheckedInMigration => {
                println!(
                    "MSL quality baseline: checked-in baseline declares a context/schema migration; using {}",
                    checked_in.display()
                );
                checked_in
            }
        };
        return Ok(ResolvedBaseline {
            selected,
            promoted_raw: Some(promoted),
        });
    }

    if args.no_remote_quality_baseline {
        println!(
            "MSL quality baseline: using checked-in fallback because --no-remote-quality-baseline was set ({})",
            checked_in.display()
        );
    } else {
        println!(
            "MSL quality baseline: using checked-in fallback {}",
            checked_in.display()
        );
    }
    Ok(only(checked_in))
}

fn choose_baseline(
    promoted: &MslQualityBaselineHeader,
    checked_in: &MslQualityBaselineHeader,
) -> Result<BaselineChoice> {
    validate_context_migration(checked_in)?;
    validate_metric_schema_migration(checked_in)?;
    validate_reference_boundary_migration(checked_in)?;
    validate_partial_classification_migration(checked_in)?;
    validate_promoted_baseline_bridge(checked_in)?;
    if promoted.quality_gate_version != checked_in.quality_gate_version {
        if reference_boundary::migrate_reference_boundary(promoted, checked_in)? {
            return Ok(BaselineChoice::CheckedInMigration);
        }
        if bridge_matches_promoted(promoted, checked_in)? {
            return Ok(BaselineChoice::CheckedInMigration);
        }
        let Some(migration) = checked_in.partial_classification_migration.as_ref() else {
            bail!(
                "MSL quality schema differs without an explicit migration (promoted={}, checked-in={})",
                promoted.quality_gate_version,
                checked_in.quality_gate_version
            );
        };
        ensure!(
            migration.from_quality_gate_version == promoted.quality_gate_version
                && reference_boundary::schema_target_reaches_current(
                    migration.to_quality_gate_version,
                    checked_in,
                ),
            "MSL quality schema migration differs from baseline contexts (declared={} -> {}, actual={} -> {})",
            migration.from_quality_gate_version,
            migration.to_quality_gate_version,
            promoted.quality_gate_version,
            checked_in.quality_gate_version
        );
        ensure!(
            promoted.sim_target_models == checked_in.sim_target_models,
            "MSL quality schema migration target set differs (promoted={}, checked-in={})",
            promoted.sim_target_models,
            checked_in.sim_target_models
        );
        let omc_context_changed = promoted.omc_version != checked_in.omc_version;
        if omc_context_changed {
            let Some(omc_migration) = checked_in.omc_context_migration.as_ref() else {
                bail!(
                    "MSL quality schema and OMC contexts both differ, but no OMC migration is declared"
                );
            };
            ensure!(
                omc_migration.from_omc_version == promoted.omc_version,
                "MSL OMC context migration source differs (declared={}, promoted={})",
                omc_migration.from_omc_version,
                promoted.omc_version
            );
        }
        validate_migration_metric_integrity(
            promoted,
            checked_in,
            false,
            true,
            omc_context_changed,
        )?;
        return Ok(BaselineChoice::CheckedInMigration);
    }
    if promoted.omc_version == checked_in.omc_version {
        return Ok(BaselineChoice::Promoted);
    }

    let Some(migration) = checked_in.omc_context_migration.as_ref() else {
        bail!(
            "MSL quality baseline OMC context differs without an explicit migration (promoted={}, checked-in={})",
            promoted.omc_version,
            checked_in.omc_version
        );
    };
    ensure!(
        migration.from_omc_version == promoted.omc_version,
        "MSL OMC context migration source differs (declared={}, promoted={})",
        migration.from_omc_version,
        promoted.omc_version
    );
    ensure!(
        promoted.sim_target_models == checked_in.sim_target_models,
        "MSL OMC context migration target set differs (promoted={}, checked-in={})",
        promoted.sim_target_models,
        checked_in.sim_target_models
    );
    validate_migration_metric_integrity(promoted, checked_in, false, false, true)?;
    Ok(BaselineChoice::CheckedInMigration)
}

fn bridge_matches_promoted(
    promoted: &MslQualityBaselineHeader,
    checked_in: &MslQualityBaselineHeader,
) -> Result<bool> {
    let Some(bridge) = checked_in.promoted_baseline_bridge.as_ref() else {
        return Ok(false);
    };
    if bridge.from_quality_gate_version != promoted.quality_gate_version {
        return Ok(false);
    }
    ensure!(
        promoted.document_sha256 == bridge.from_sha256,
        "promoted MSL baseline digest differs from the reviewed lineage bridge"
    );
    ensure!(
        promoted.git_commit == bridge.from_git_commit,
        "promoted MSL baseline commit differs from the reviewed lineage bridge"
    );
    ensure!(
        promoted.sim_target_models == bridge.sim_target_models,
        "promoted MSL baseline target set differs from the reviewed lineage bridge"
    );
    let omc_migration = checked_in
        .omc_context_migration
        .as_ref()
        .context("promoted baseline bridge requires the reviewed OMC context migration")?;
    ensure!(
        omc_migration.from_omc_version == promoted.omc_version,
        "promoted MSL baseline OMC context differs from the reviewed lineage bridge"
    );
    Ok(true)
}

fn validate_promoted_baseline_bridge(baseline: &MslQualityBaselineHeader) -> Result<()> {
    let Some(bridge) = baseline.promoted_baseline_bridge.as_ref() else {
        return Ok(());
    };
    ensure!(
        bridge.from_quality_gate_version == BRIDGED_PROMOTED_QUALITY_GATE_VERSION
            && bridge.to_quality_gate_version == PARTIAL_MIGRATION_TO_QUALITY_GATE_VERSION,
        "MSL promoted baseline bridge must be the reviewed version-1 to version-4 lineage"
    );
    ensure!(
        bridge.from_git_commit == BRIDGED_PROMOTED_GIT_COMMIT
            && bridge.from_sha256 == BRIDGED_PROMOTED_SHA256,
        "MSL promoted baseline bridge source identity differs from the reviewed release asset"
    );
    ensure!(
        bridge.sim_target_models == baseline.sim_target_models,
        "MSL promoted baseline bridge target set differs from the checked-in baseline"
    );
    ensure!(
        bridge.evidence_git_commits == BRIDGED_PROMOTED_EVIDENCE_COMMITS.map(str::to_string),
        "MSL promoted baseline bridge evidence chain differs from the reviewed migrations"
    );
    let compiler_migration = baseline
        .compiler_contract_migration
        .as_ref()
        .context("MSL promoted baseline bridge requires compiler-contract evidence")?;
    ensure!(
        compiler_migration.from_contract == CHECKED_DAE_FROM_CONTRACT
            && compiler_migration.to_contract == CHECKED_DAE_TO_CONTRACT
            && compiler_migration.evidence_git_commit == BRIDGED_PROMOTED_EVIDENCE_COMMITS[1]
            && compiler_migration.sim_target_models == baseline.sim_target_models,
        "MSL promoted baseline bridge compiler-contract evidence differs from the reviewed cutover"
    );
    ensure!(
        baseline.metric_schema_migration.is_some(),
        "MSL promoted baseline bridge requires comparator-policy migration evidence"
    );
    ensure!(
        baseline.partial_classification_migration.is_some(),
        "MSL promoted baseline bridge requires partial-classification migration evidence"
    );
    Ok(())
}

fn validate_context_migration(baseline: &MslQualityBaselineHeader) -> Result<()> {
    let Some(migration) = baseline.omc_context_migration.as_ref() else {
        return Ok(());
    };
    ensure!(
        migration.from_omc_version != migration.to_omc_version,
        "MSL OMC context migration source and target must differ"
    );
    ensure!(
        migration.to_omc_version == baseline.omc_version,
        "MSL OMC context migration target differs (declared={}, baseline={})",
        migration.to_omc_version,
        baseline.omc_version
    );
    ensure!(
        migration.sim_target_models == baseline.sim_target_models,
        "MSL OMC context migration target set differs (declared={}, baseline={})",
        migration.sim_target_models,
        baseline.sim_target_models
    );
    Ok(())
}

fn validate_metric_schema_migration(baseline: &MslQualityBaselineHeader) -> Result<()> {
    let Some(migration) = baseline.metric_schema_migration.as_ref() else {
        return Ok(());
    };
    ensure!(
        migration.from_quality_gate_version == COMPARATOR_MIGRATION_FROM_QUALITY_GATE_VERSION
            && migration.to_quality_gate_version == PREVIOUS_MSL_QUALITY_GATE_VERSION,
        "MSL metric schema migration must be the reviewed version-2 to version-3 correction"
    );
    ensure!(
        migration.change == V3_MIGRATION_CHANGE,
        "MSL metric schema migration change differs from the reviewed correction"
    );
    ensure!(
        migration.strict_high_before == V3_STRICT_HIGH_BEFORE
            && migration.strict_high_after == V3_STRICT_HIGH_AFTER
            && migration.policy_excluded_after == V3_POLICY_EXCLUDED_AFTER,
        "MSL metric schema migration headline counts differ from the reviewed correction"
    );
    ensure!(
        migration.excluded_strict_high_before == V3_EXCLUDED_STRICT_HIGH_BEFORE
            && migration.excluded_non_high_before == V3_EXCLUDED_NON_HIGH_BEFORE,
        "MSL metric schema migration prior classifications differ from the reviewed correction"
    );
    ensure!(
        migration.strict_high_before
            == migration.strict_high_after + migration.excluded_strict_high_before,
        "MSL metric schema migration strict-high accounting is inconsistent"
    );
    ensure!(
        migration.policy_excluded_after
            == migration.excluded_strict_high_before + migration.excluded_non_high_before,
        "MSL metric schema migration exclusion accounting is inconsistent"
    );
    ensure!(
        migration.exclusions_file == V3_EXCLUSIONS_FILE
            && migration.exclusions_sha256 == V3_EXCLUSIONS_SHA256,
        "MSL metric schema migration exclusion artifact differs from the reviewed correction"
    );
    Ok(())
}

fn validate_partial_classification_migration(baseline: &MslQualityBaselineHeader) -> Result<()> {
    let Some(migration) = baseline.partial_classification_migration.as_ref() else {
        ensure!(
            baseline.quality_gate_version < PARTIAL_MIGRATION_TO_QUALITY_GATE_VERSION,
            "MSL baseline requires the reviewed partial-classification migration"
        );
        return Ok(());
    };
    ensure!(
        migration.from_quality_gate_version == PREVIOUS_MSL_QUALITY_GATE_VERSION
            && migration.to_quality_gate_version == PARTIAL_MIGRATION_TO_QUALITY_GATE_VERSION,
        "MSL partial-classification migration must be the reviewed version-3 to version-4 correction"
    );
    ensure!(
        reference_boundary::schema_target_reaches_current(
            migration.to_quality_gate_version,
            baseline
        ) && migration.change == V4_MIGRATION_CHANGE
            && migration.evidence_git_commit == V4_EVIDENCE_GIT_COMMIT,
        "MSL partial-classification migration identity differs from the reviewed correction"
    );
    ensure!(
        migration.sim_target_models == baseline.sim_target_models,
        "MSL partial-classification migration target set differs from the baseline"
    );
    ensure!(
        migration.partial_models_before == V4_PARTIAL_MODELS_BEFORE
            && migration.partial_models_after == V4_PARTIAL_MODELS_AFTER
            && migration.partial_models_after == migration.partial_model_names_after.len(),
        "MSL partial-classification migration counts are inconsistent"
    );
    ensure!(
        migration.affected_diagnostic_cohort == V4_AFFECTED_DIAGNOSTIC_COHORT
            && migration.affected_models == reviewed_affected_partial_models(),
        "MSL partial-classification affected cohort differs from the reviewed correction"
    );
    ensure!(
        migration.partial_model_names_after == reviewed_partial_model_names()
            && baseline.partial_model_names == migration.partial_model_names_after
            && baseline.partial_models == migration.partial_models_after,
        "MSL partial-classification roster differs from the reviewed correction"
    );
    Ok(())
}

fn validate_migration_metric_integrity(
    promoted: &MslQualityBaselineHeader,
    checked_in: &MslQualityBaselineHeader,
    trace_is_migrated: bool,
    partial_is_migrated: bool,
    omc_context_changed: bool,
) -> Result<()> {
    ensure!(
        promoted.simulatable_attempted == checked_in.simulatable_attempted,
        "MSL migration denominator changed (promoted={}, checked-in={})",
        promoted.simulatable_attempted,
        checked_in.simulatable_attempted
    );
    let higher_is_better = [
        (
            "parse models",
            promoted.parse_models,
            checked_in.parse_models,
        ),
        ("DAE models", promoted.dae_models, checked_in.dae_models),
        (
            "compiled models",
            promoted.compiled_models,
            checked_in.compiled_models,
        ),
        (
            "solve models",
            promoted
                .solve_models
                .saturating_sub(reviewed_solve_timeouts(
                    promoted,
                    checked_in,
                    &reviewed_stage_drops()?,
                )),
            checked_in.solve_models,
        ),
        (
            "balanced models",
            promoted.balanced_models,
            checked_in.balanced_models,
        ),
        (
            "balance denominator",
            promoted.balance_denominator,
            checked_in.balance_denominator,
        ),
        (
            "initial balanced models",
            promoted.initial_balanced_models,
            checked_in.initial_balanced_models,
        ),
        (
            "simulation attempts",
            promoted.sim_attempted,
            checked_in.sim_attempted,
        ),
        (
            "initial-condition attempts",
            promoted.ic_attempted,
            checked_in.ic_attempted,
        ),
        ("initial-condition solves", promoted.ic_ok, checked_in.ic_ok),
        ("successful simulations", promoted.sim_ok, checked_in.sim_ok),
    ];
    for (label, promoted_value, checked_in_value) in higher_is_better {
        ensure_not_lowered(label, promoted_value, checked_in_value)?;
    }
    ensure_not_lowered(
        "flatten models",
        promoted.flatten_models,
        checked_in.flatten_models,
    )?;

    validate_partial_migration_metric_integrity(promoted, checked_in, partial_is_migrated)?;

    for (label, promoted_value, checked_in_value) in [
        (
            "unbalanced models",
            promoted.unbalanced_models,
            checked_in.unbalanced_models,
        ),
        (
            "initial unbalanced models",
            promoted.initial_unbalanced_models,
            checked_in.initial_unbalanced_models,
        ),
    ] {
        ensure_not_raised(label, promoted_value, checked_in_value)?;
    }
    ensure_initialization_not_lost(promoted, checked_in)?;

    if !omc_context_changed && !trace_is_migrated {
        validate_omc_dependent_metric_integrity(promoted, checked_in)?;
    } else if trace_is_migrated {
        let migration = checked_in
            .metric_schema_migration
            .as_ref()
            .expect("trace schema migration was established by choose_baseline");
        ensure!(
            promoted.trace_accuracy_stats.agreement_high == migration.strict_high_before
                && checked_in.trace_accuracy_stats.agreement_high == migration.strict_high_after
                && checked_in.trace_accuracy_stats.policy_excluded_models
                    == migration.policy_excluded_after,
            "MSL trace-classification migration counts do not match the compared baselines"
        );
    }
    Ok(())
}

fn validate_partial_migration_metric_integrity(
    promoted: &MslQualityBaselineHeader,
    checked_in: &MslQualityBaselineHeader,
    partial_is_migrated: bool,
) -> Result<()> {
    if !partial_is_migrated {
        return ensure_not_raised(
            "partial models",
            promoted.partial_models,
            checked_in.partial_models,
        );
    }
    let migration = checked_in
        .partial_classification_migration
        .as_ref()
        .expect("partial schema migration was established by choose_baseline");
    ensure!(
        promoted.partial_models == migration.partial_models_before
            && checked_in.partial_models == migration.partial_models_after,
        "MSL partial-classification migration counts do not match the compared baselines"
    );
    Ok(())
}

fn validate_omc_dependent_metric_integrity(
    promoted: &MslQualityBaselineHeader,
    checked_in: &MslQualityBaselineHeader,
) -> Result<()> {
    let promoted_trace = &promoted.trace_accuracy_stats;
    let checked_trace = &checked_in.trace_accuracy_stats;
    for (label, promoted_value, checked_in_value) in [
        (
            "trace models compared",
            promoted_trace.models_compared,
            checked_trace.models_compared,
        ),
        (
            "high trace agreement",
            promoted_trace.agreement_high,
            checked_trace.agreement_high,
        ),
        (
            "state-set exact matches",
            promoted_trace.state_selection.exact_state_set_match_models,
            checked_trace.state_selection.exact_state_set_match_models,
        ),
    ] {
        ensure_not_lowered(label, promoted_value, checked_in_value)?;
    }
    let promoted_high_minor = promoted_trace
        .agreement_high
        .checked_add(promoted_trace.agreement_minor)
        .context("promoted high+minor trace agreement overflowed")?;
    let checked_high_minor = checked_trace
        .agreement_high
        .checked_add(checked_trace.agreement_minor)
        .context("checked-in high+minor trace agreement overflowed")?;
    ensure_not_lowered(
        "high+minor trace agreement",
        promoted_high_minor,
        checked_high_minor,
    )?;
    ensure_not_lowered(
        "trace models without severe channels",
        promoted_trace
            .models_compared
            .saturating_sub(promoted_trace.models_with_severe_channel),
        checked_trace
            .models_compared
            .saturating_sub(checked_trace.models_with_severe_channel),
    )?;
    per_model_migration::ensure_trace_error_not_raised(promoted, checked_in)?;
    validate_cohort_metric_integrity(promoted, checked_in)
}

fn validate_omc_error_metric_integrity(
    promoted_trace: &TraceAccuracyStats,
    checked_trace: &TraceAccuracyStats,
) -> Result<()> {
    for (label, promoted_value, checked_in_value) in [
        (
            "trace deviation models",
            promoted_trace.agreement_deviation,
            checked_trace.agreement_deviation,
        ),
        (
            "trace bad channels",
            promoted_trace.bad_channels_total,
            checked_trace.bad_channels_total,
        ),
        (
            "trace severe channels",
            promoted_trace.severe_channels_total,
            checked_trace.severe_channels_total,
        ),
        (
            "trace models with bad channels",
            promoted_trace.models_with_any_channel_deviation,
            checked_trace.models_with_any_channel_deviation,
        ),
    ] {
        ensure_not_raised(label, promoted_value, checked_in_value)?;
    }
    ensure_float_not_raised(
        "trace violation mass",
        promoted_trace.violation_mass_total,
        checked_trace.violation_mass_total,
    )
}

/// Initial-condition, state-set, and runtime figures accrue per compared
/// model, so they are compared over the models both baselines measured.
fn validate_cohort_metric_integrity(
    promoted: &MslQualityBaselineHeader,
    checked_in: &MslQualityBaselineHeader,
) -> Result<()> {
    let verdict =
        cohort::cohort_comparison(promoted.cohort_snapshot(), checked_in.cohort_snapshot())?;
    ensure!(
        verdict.regressions.is_empty(),
        "MSL migration regresses unrelated cohort metrics: {}",
        verdict.regressions.join("; ")
    );
    Ok(())
}

/// The standing list of reviewed stage drops, as checked in.
const REVIEWED_STAGE_DROPS: &str =
    include_str!("../../../rumoca-test-msl/tests/msl_tests/msl_reviewed_stage_drops.json");

fn reviewed_stage_drops() -> Result<ReviewedStageDrops> {
    parse_reviewed_stage_drops(REVIEWED_STAGE_DROPS).map_err(anyhow::Error::msg)
}

/// How many models a migration's solve-models floor is lowered by: the models
/// on the standing list of reviewed stage drops whose entry is for Solve or
/// SimBuild, whose state in the checked-in snapshot is a timeout in that same
/// stage, and whose state on the promoted side exists and is not.
///
/// The solve count takes a model as solved when its row has an IR-Solve
/// record, so a model that failed its structural check in Solve, with zero
/// solve seconds, counted as solved, and the same model killed in SimBuild
/// once it passes that check does not. Each such reviewed model lowers the
/// floor by one and excuses nothing else. A model the promoted side did not
/// count (no promoted state, or the same timeout there) lowered nothing, so
/// it excuses nothing; without promoted states nothing is excused. An entry
/// whose model is not timed out in its own stage, an entry for another stage,
/// and every other count are compared as before. No re-measurement is asked
/// for: the SimBuild kill this rule was written for is recorded without one.
///
/// `promoted` is the header [`choose_baseline`] is given, after
/// [`with_old_side_states`] has filled an older asset's states.
fn reviewed_solve_timeouts(
    promoted: &MslQualityBaselineHeader,
    checked_in: &MslQualityBaselineHeader,
    reviewed: &ReviewedStageDrops,
) -> usize {
    let (Some(before), Some(after)) = (
        promoted.model_states.as_ref(),
        checked_in.model_states.as_ref(),
    ) else {
        return 0;
    };
    let timed_out_in = |states: &rumoca_msl_quality::ModelStates, model: &str, stage: &str| {
        states
            .get(model)
            .map(|state| state.stage_seconds.timeout_phase.as_deref() == Some(stage))
    };
    reviewed
        .iter()
        .filter(|(_, drop)| matches!(drop.phase.as_str(), "Solve" | "SimBuild"))
        .filter(|(model, drop)| {
            timed_out_in(after, model, &drop.phase) == Some(true)
                && timed_out_in(before, model, &drop.phase) == Some(false)
        })
        .count()
}

fn ensure_not_lowered(label: &str, promoted: usize, checked_in: usize) -> Result<()> {
    ensure!(
        checked_in >= promoted,
        "MSL migration lowers unrelated {label} (promoted={promoted}, checked-in={checked_in})"
    );
    Ok(())
}

fn ensure_not_raised(label: &str, promoted: usize, checked_in: usize) -> Result<()> {
    ensure!(
        checked_in <= promoted,
        "MSL migration raises unrelated {label} (promoted={promoted}, checked-in={checked_in})"
    );
    Ok(())
}

fn ensure_float_not_raised(label: &str, promoted: f64, checked_in: f64) -> Result<()> {
    ensure!(
        checked_in <= promoted + 1.0e-9,
        "MSL migration raises unrelated {label} (promoted={promoted:.6e}, checked-in={checked_in:.6e})"
    );
    Ok(())
}

fn load_baseline_header(path: &Path) -> Result<MslQualityBaselineHeader> {
    load_baseline_header_for_source(path, false)
}

fn load_promoted_baseline_header(path: &Path) -> Result<MslQualityBaselineHeader> {
    load_baseline_header_for_source(path, true)
}

fn load_baseline_header_for_source(
    path: &Path,
    is_promoted_source: bool,
) -> Result<MslQualityBaselineHeader> {
    let data = fs::read(path).with_context(|| format!("failed to read {}", path.display()))?;
    let mut baseline: MslQualityBaselineHeader =
        serde_json::from_slice(&data).map_err(|error| {
            anyhow::anyhow!(
                "invalid MSL quality baseline JSON in {}: {error}",
                path.display()
            )
        })?;
    baseline.document_sha256 = format!("{:x}", Sha256::digest(&data));
    let version_supported = baseline.quality_gate_version == MSL_QUALITY_GATE_VERSION
        || (is_promoted_source
            && matches!(
                baseline.quality_gate_version,
                PREVIOUS_MSL_QUALITY_GATE_VERSION
                    | PARTIAL_MIGRATION_TO_QUALITY_GATE_VERSION
                    | PROMOTED_REFERENCE_BOUNDARY_VERSION
                    ..=PREVIOUS_REFERENCE_BOUNDARY_VERSION | BRIDGED_PROMOTED_QUALITY_GATE_VERSION
            ));
    ensure!(
        version_supported,
        "unsupported MSL quality_gate_version={} in {}",
        baseline.quality_gate_version,
        path.display()
    );
    ensure!(
        baseline.run_scope == MSL_QUALITY_RUN_SCOPE,
        "MSL quality baseline run_scope must be '{}' in {}",
        MSL_QUALITY_RUN_SCOPE,
        path.display()
    );
    ensure!(
        baseline.sim_target_models > 0,
        "MSL quality baseline sim_target_models must be positive in {}",
        path.display()
    );
    validate_context_migration(&baseline)
        .with_context(|| format!("invalid OMC context migration in {}", path.display()))?;
    validate_metric_schema_migration(&baseline)
        .with_context(|| format!("invalid metric schema migration in {}", path.display()))?;
    validate_reference_boundary_migration(&baseline)
        .with_context(|| format!("invalid reference boundary migration in {}", path.display()))?;
    validate_partial_classification_migration(&baseline).with_context(|| {
        format!(
            "invalid partial-classification migration in {}",
            path.display()
        )
    })?;
    validate_promoted_baseline_bridge(&baseline)
        .with_context(|| format!("invalid promoted baseline bridge in {}", path.display()))?;
    Ok(baseline)
}

fn downloaded_msl_quality_baseline_path(root: &Path) -> PathBuf {
    root.join("target/msl/baselines/msl_quality_baseline.json")
}

fn checked_in_msl_quality_baseline_path(root: &Path) -> PathBuf {
    root.join(MSL_QUALITY_BASELINE_FALLBACK_REL)
}

fn resolve_workspace_path(root: &Path, path: &Path) -> PathBuf {
    if path.is_absolute() {
        path.to_path_buf()
    } else {
        root.join(path)
    }
}

/// The promoted asset's bytes read from its URL, or why there are none.
pub(super) type AssetGet = fn(&str) -> std::result::Result<Vec<u8>, String>;

/// Where this run reads the promoted asset from: whether it runs in CI, where
/// a missing asset fails the run, the read of the asset's bytes, and the
/// copy this run already fetched once, when it has one.
pub(super) struct AssetSource {
    pub(super) in_ci: bool,
    pub(super) get: AssetGet,
    pub(super) pinned: Option<PathBuf>,
}

impl AssetSource {
    /// This run's source: CI when `GITHUB_ACTIONS` is set, and the release
    /// asset read over HTTP.
    pub(super) fn live() -> Self {
        Self {
            in_ci: std::env::var_os("GITHUB_ACTIONS").is_some(),
            get: fetch_over_http,
            pinned: None,
        }
    }

    /// This run's source, reading `pinned` (the asset the run fetched once)
    /// instead of downloading when it is given.
    pub(super) fn for_run(pinned: Option<&Path>) -> Self {
        Self {
            pinned: pinned.map(Path::to_path_buf),
            ..Self::live()
        }
    }
}

/// The asset's bytes over HTTP, under the download rules every xtask
/// download follows ([`crate::http_fetch`]): a failure that may pass, such as
/// the release storage briefly not finding the asset, is tried again a bounded
/// number of times, then reported.
pub(super) fn fetch_over_http(url: &str) -> std::result::Result<Vec<u8>, String> {
    crate::http_fetch::download_to_memory(url).map_err(|error| format!("{error:#}"))
}

/// `verify msl-ratchet`.
pub(super) fn run_ratchet(root: &Path, args: &super::VerifyMslRatchetArgs) -> Result<()> {
    let checked_in = args
        .checked_in
        .clone()
        .unwrap_or_else(|| root.join(MSL_QUALITY_BASELINE_FALLBACK_REL));
    let accuracy_changes = args
        .accuracy_changes
        .clone()
        .unwrap_or_else(|| root.join(rumoca_msl_quality::ACCURACY_STATEMENT_FILE));
    ratchet::promote_baseline_if_improved(
        &args.source,
        &args.baseline,
        &checked_in,
        &accuracy_changes,
        &mut |line| println!("{line}"),
    )
    .map(|_| ())
}

/// `verify msl-accuracy-changes`.
pub(super) fn run_accuracy_changes(
    root: &Path,
    args: &super::VerifyMslAccuracyChangesArgs,
) -> Result<()> {
    let checked_in = args
        .checked_in
        .clone()
        .unwrap_or_else(|| root.join(MSL_QUALITY_BASELINE_FALLBACK_REL));
    let out = args
        .out
        .clone()
        .unwrap_or_else(|| root.join(rumoca_msl_quality::ACCURACY_STATEMENT_FILE));
    let done = ratchet::write_accuracy_statement(&args.source, &args.baseline, &checked_in, &out)?;
    println!("{done}");
    Ok(())
}

/// `verify msl-promoted-asset`: the published baseline a promotion judges
/// against, written to `out`. It is required: a run that cannot read it
/// fails, naming the asset and why, wherever it runs, since a promotion
/// judged against any other baseline would publish the wrong one.
pub(super) fn run_promoted_asset(root: &Path, out: &Path, get: AssetGet) -> Result<()> {
    let fetched = fetch_msl_quality_baseline_asset(root, get)?;
    let asset = require_promoted_asset(true, fetched, &mut |line| eprintln!("{line}"))?
        .context("a required promoted asset was read")?;
    if let Some(parent) = out.parent() {
        fs::create_dir_all(parent).with_context(|| format!("create {}", parent.display()))?;
    }
    fs::copy(&asset, out)
        .with_context(|| format!("copy {} to {}", asset.display(), out.display()))?;
    println!(
        "MSL quality baseline: promoted asset written to {}",
        out.display()
    );
    Ok(())
}

/// The raw promoted asset, downloaded, or `None` offline (refused in CI).
pub(super) fn download_promoted_asset(
    root: &Path,
    source: &AssetSource,
) -> Result<Option<PathBuf>> {
    if let Some(pinned) = &source.pinned {
        return pinned_promoted_asset(pinned).map(Some);
    }
    require_promoted_asset(
        source.in_ci,
        fetch_msl_quality_baseline_asset(root, source.get)?,
        &mut |line| eprintln!("{line}"),
    )
}

/// The baseline a re-measurement judges against: the raw promoted asset, or,
/// offline only, the checked-in baseline (said out loud).
pub(super) fn promoted_baseline_or_offline_fallback(
    root: &Path,
    source: &AssetSource,
) -> Result<PathBuf> {
    Ok(download_promoted_asset(root, source)?
        .unwrap_or_else(|| checked_in_msl_quality_baseline_path(root)))
}

/// The promoted asset this run fetched once, refused unless it is a readable
/// JSON document: a pinned run never downloads a second copy.
fn pinned_promoted_asset(path: &Path) -> Result<PathBuf> {
    let data = fs::read(path)
        .with_context(|| format!("read this run's pinned promoted asset {}", path.display()))?;
    serde_json::from_slice::<serde_json::Value>(&data).with_context(|| {
        format!(
            "this run's pinned promoted asset {} is not valid JSON",
            path.display()
        )
    })?;
    println!(
        "MSL quality baseline: using this run's pinned promoted asset {} (sha256 {:x})",
        path.display(),
        Sha256::digest(&data)
    );
    Ok(path.to_path_buf())
}

/// The download result: the asset, or in CI a failure that names the asset
/// and why it could not be read; offline, a missing asset is allowed and said
/// out loud.
pub(super) fn require_promoted_asset(
    in_ci: bool,
    fetched: Fetched,
    log: &mut dyn FnMut(&str),
) -> Result<Option<PathBuf>> {
    match fetched {
        Ok(asset) => Ok(Some(asset)),
        Err(why) => {
            ensure!(
                !in_ci,
                "MSL quality baseline: the promoted asset {MSL_QUALITY_BASELINE_ASSET_URL} could \
                 not be downloaded ({why}); CI never falls back to the checked-in baseline"
            );
            log(&format!(
                "MSL quality baseline: no promoted asset ({why}); the checked-in fallback is for \
                 local/offline runs only"
            ));
            Ok(None)
        }
    }
}

/// Read the promoted asset with `get` into `target/msl/baselines`, replacing
/// any earlier copy; `None` when it cannot be read, and an error when what was
/// read is not JSON.
/// Where this run's promoted asset was written, or why it could not be read.
pub(super) type Fetched = std::result::Result<PathBuf, String>;

fn fetch_msl_quality_baseline_asset(root: &Path, get: AssetGet) -> Result<Fetched> {
    let output_path = downloaded_msl_quality_baseline_path(root);
    // A copy left by an earlier run is never this run's asset.
    match fs::remove_file(&output_path) {
        Ok(()) => {}
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
        Err(error) => {
            return Err(error).with_context(|| format!("remove {}", output_path.display()));
        }
    }
    println!(
        "MSL quality baseline: downloading latest promoted asset from {}",
        MSL_QUALITY_BASELINE_ASSET_URL
    );
    let data = match get(MSL_QUALITY_BASELINE_ASSET_URL) {
        Ok(data) => data,
        Err(why) => return Ok(Err(why)),
    };

    serde_json::from_slice::<serde_json::Value>(&data).with_context(|| {
        format!(
            "downloaded promoted MSL quality baseline from {MSL_QUALITY_BASELINE_ASSET_URL} is not valid JSON"
        )
    })?;

    if let Some(parent) = output_path.parent() {
        fs::create_dir_all(parent)
            .with_context(|| format!("failed to create {}", parent.display()))?;
    }
    fs::write(&output_path, data)
        .with_context(|| format!("failed to write {}", output_path.display()))?;
    println!(
        "MSL quality baseline: downloaded promoted asset {}",
        output_path.display()
    );
    Ok(Ok(output_path))
}

/// In CI a shard and the merge judge against the promoted asset their run
/// fetched once (`--promoted-asset`), never one each of them downloads: a
/// promotion landing mid-run would otherwise split the run across two
/// baselines. A run on the checked-in baseline
/// (`--no-remote-quality-baseline`) reads no promoted asset, so it has none
/// to pin.
pub(super) fn require_pinned_asset_in_ci(
    args: &super::VerifyMslParityArgs,
    in_ci: bool,
) -> Result<()> {
    let judged = args.shard.is_some() || args.merge_shards.is_some();
    let reads_promoted = !args.no_remote_quality_baseline;
    ensure!(
        !(in_ci && judged && reads_promoted && args.promoted_asset.is_none()),
        "in CI a shard and the merge judge against the promoted asset their run fetched \
         once: pass it with --promoted-asset"
    );
    Ok(())
}
