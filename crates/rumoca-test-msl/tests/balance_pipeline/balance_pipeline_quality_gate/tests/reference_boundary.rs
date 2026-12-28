//! Per-version checks of the reviewed reference-boundary chain.

use super::*;

/// A reviewed boundary's exclusion counts balance. Each row it retires either
/// scores strict-high under the new policy or joins the roster as a named
/// addition (SPEC_0050), and each row it adds is counted by its band before, so
/// the excluded count moves by the added rows less the retired ones. The
/// counts come from the link itself rather than being restated per version.
/// Every boundary from v13 on records its added rows by band; older links
/// predate that.
fn assert_exclusions_balance(link: &MslReferenceBoundaryMigration) {
    let metric = &link.metric;
    let added = metric.excluded_strict_high_before + metric.excluded_non_high_before;
    let newly_high = (metric.strict_high_after + metric.excluded_strict_high_before)
        .checked_sub(metric.strict_high_before)
        .expect("a boundary loses no strict-high model it does not exclude");
    let retired = newly_high + link.roster_additions.len();
    assert_eq!(
        link.policy_excluded_before + added,
        metric.policy_excluded_after + retired,
        "v{} boundary: {added} added and {retired} retired ({newly_high} now strict-high, {} named in the roster) do not take {} excluded rows to {}",
        metric.to_quality_gate_version,
        link.roster_additions.len(),
        link.policy_excluded_before,
        metric.policy_excluded_after
    );
}

/// The link of a chain that reaches `version`, found by its target and not by
/// its depth, so a boundary added on top of the chain does not move it.
pub(super) fn boundary_to(
    head: MslReferenceBoundaryMigration,
    version: u32,
) -> MslReferenceBoundaryMigration {
    let mut link = head;
    while link.metric.to_quality_gate_version != version {
        link = *link
            .previous
            .expect("the reviewed chain reaches the version");
    }
    link
}

fn boundary_to_mut(
    head: &mut MslReferenceBoundaryMigration,
    version: u32,
) -> &mut MslReferenceBoundaryMigration {
    let mut link = head;
    while link.metric.to_quality_gate_version != version {
        link = link
            .previous
            .as_deref_mut()
            .expect("the reviewed chain reaches the version");
    }
    link
}

/// The v15 boundary retires the six near-zero comparator-limitation rows (five
/// now score strict-high; TwoTanks joins the roster) and adds one typed
/// exception, RoomCO2WithControls's noisy OMC reference, for a model that was
/// not strict-high. The v13 to v15 links balance their exclusions; the v14
/// boundary below v15 is returned.
pub(super) fn v14_below_the_v15_boundary(
    reference: MslReferenceBoundaryMigration,
) -> MslReferenceBoundaryMigration {
    let v14 = reference
        .previous
        .as_deref()
        .expect("reviewed v13-to-v14 boundary");
    let v13 = v14
        .previous
        .as_deref()
        .expect("reviewed v12-to-v13 boundary");
    for link in [&reference, v14, v13] {
        assert_exclusions_balance(link);
    }
    *reference.previous.expect("reviewed v13-to-v14 boundary")
}

/// A roster addition must name its defect and be in the roster it adds to;
/// the v8 boundary's LogicalSample addition is reviewed and the v9 to v14
/// boundaries add none (SPEC_0050).
#[test]
fn roster_additions_name_their_defect_and_join_the_roster() {
    let baseline =
        load_msl_quality_baseline(&msl_quality_baseline_path()).expect("load checked baseline");
    assert!(validate_unexcepted_non_high_roster(&baseline).is_ok());
    let head = boundary_to(
        baseline
            .reference_boundary_migration
            .clone()
            .expect("checked boundary chain"),
        15,
    );
    assert_eq!(
        head.roster_additions
            .iter()
            .map(|addition| addition.model_name.as_str())
            .collect::<Vec<_>>(),
        ["Modelica.Fluid.Examples.AST_BatchPlant.Test.TwoTanks"],
        "v15 moves TwoTanks from a mislabelled exclusion to the roster"
    );
    let v14 = head.previous.as_deref().expect("checked v14 boundary");
    assert!(v14.roster_additions.is_empty());
    let v13 = v14.previous.as_deref().expect("checked v13 boundary");
    assert!(v13.roster_additions.is_empty());
    let v12 = v13.previous.as_deref().expect("checked v12 boundary");
    assert!(v12.roster_additions.is_empty());
    let v11 = v12.previous.as_deref().expect("checked v11 boundary");
    assert!(v11.roster_additions.is_empty());
    let v10 = v11.previous.as_deref().expect("checked v10 boundary");
    assert!(v10.roster_additions.is_empty());
    let v9 = v10.previous.as_deref().expect("checked v9 boundary");
    assert!(v9.roster_additions.is_empty());
    assert_eq!(
        v9.previous
            .as_ref()
            .map(|migration| migration.roster_additions.clone()),
        Some(vec![schema_migrations::logical_sample_roster_addition()])
    );

    let mut unnamed = baseline.clone();
    boundary_to_mut(unnamed.reference_boundary_migration.as_mut().unwrap(), 8).roster_additions
        [0]
    .cause = " ".to_string();
    assert!(validate_unexcepted_non_high_roster(&unnamed).is_err());

    // Under the boundary that adds it, LogicalSample must be in the roster.
    let mut outside = baseline;
    outside.reference_boundary_migration = outside
        .reference_boundary_migration
        .map(|head| boundary_to(head, 8));
    outside
        .unexcepted_non_high_models
        .shift_remove("Modelica.Clocked.Examples.Elementary.ClockSignals.LogicalSample");
    assert!(validate_unexcepted_non_high_roster(&outside).is_err());
}

/// The v23 boundary adds one typed row, Fluid HeatingSystem's OMC
/// initialization failure, for a model that was not strict-high (it did not
/// simulate before), and retires none: strict-high stays 348 and the
/// exception rows go from 58 to 59.
#[test]
fn the_v23_boundary_adds_only_the_heating_system_reference_failure() {
    let baseline =
        load_msl_quality_baseline(&msl_quality_baseline_path()).expect("load checked baseline");
    let head = boundary_to(
        baseline
            .reference_boundary_migration
            .expect("checked boundary chain"),
        23,
    );
    assert_exclusions_balance(&head);
    assert_eq!(head.metric.from_quality_gate_version, 22);
    assert_eq!(
        (
            head.metric.strict_high_before,
            head.metric.strict_high_after
        ),
        (348, 348)
    );
    assert_eq!(
        (
            head.policy_excluded_before,
            head.metric.policy_excluded_after
        ),
        (58, 59)
    );
    assert_eq!(
        head.reviewed_changes,
        Some(serde_json::json!({
            "newly_excluded": ["Modelica.Fluid.Examples.HeatingSystem"]
        }))
    );
}

/// The v24 boundary adds one typed row, the open-switch voltages of
/// ComparisonPolyphase IMC_DOL_CommonLeakage, for a model that was not
/// strict-high (it did not simulate before), and retires none: strict-high
/// stays 348 and the exception rows go from 59 to 60.
#[test]
fn the_v24_boundary_adds_only_the_common_leakage_reference_failure() {
    let baseline =
        load_msl_quality_baseline(&msl_quality_baseline_path()).expect("load checked baseline");
    let head = boundary_to(
        baseline
            .reference_boundary_migration
            .expect("checked boundary chain"),
        24,
    );
    assert_exclusions_balance(&head);
    assert_eq!(head.metric.from_quality_gate_version, 23);
    assert_eq!(
        (
            head.metric.strict_high_before,
            head.metric.strict_high_after
        ),
        (348, 348)
    );
    assert_eq!(
        (
            head.policy_excluded_before,
            head.metric.policy_excluded_after
        ),
        (59, 60)
    );
    assert_eq!(
        head.reviewed_changes,
        Some(serde_json::json!({
            "newly_excluded": [
                "Modelica.Magnetic.FundamentalWave.Examples.BasicMachines.InductionMachines.ComparisonPolyphase.IMC_DOL_CommonLeakage"
            ]
        }))
    );
}

/// The v25 boundary adds nine typed rows for the nine models that simulate
/// for the first time on the run it is reviewed on and do not reach
/// strict-high: seven whose OMC reference is wrong, missing or less accurate
/// than its own tighter run, one comparator limitation and one model issue.
/// None of them was strict-high (none simulated before) and no row is
/// retired: strict-high stays 348 and the exception rows go from 60 to 69.
#[test]
fn the_v25_boundary_adds_the_nine_newly_simulating_models() {
    let baseline =
        load_msl_quality_baseline(&msl_quality_baseline_path()).expect("load checked baseline");
    let head = boundary_to(
        baseline
            .reference_boundary_migration
            .expect("checked boundary chain"),
        25,
    );
    assert_exclusions_balance(&head);
    assert_eq!(head.metric.from_quality_gate_version, 24);
    assert_eq!(
        (
            head.metric.strict_high_before,
            head.metric.strict_high_after
        ),
        (348, 348)
    );
    assert_eq!(
        (
            head.metric.excluded_strict_high_before,
            head.metric.excluded_non_high_before
        ),
        (0, 9)
    );
    assert_eq!(
        (
            head.policy_excluded_before,
            head.metric.policy_excluded_after
        ),
        (60, 69)
    );
    assert_eq!(
        head.reviewed_changes,
        Some(serde_json::json!({
            "newly_excluded": [
                "Modelica.Electrical.Machines.Examples.InductionMachines.IMC_DCBraking",
                "Modelica.Magnetic.QuasiStatic.FundamentalWave.Examples.BasicMachines.SynchronousMachines.SMPM_FieldWeakening",
                "Modelica.Electrical.Batteries.Examples.CCCV_StackRC",
                "Modelica.Magnetic.QuasiStatic.FundamentalWave.Examples.BasicMachines.InductionMachines.IMC_DOL",
                "Modelica.Magnetic.QuasiStatic.FundamentalWave.Examples.BasicMachines.InductionMachines.IMS_Start",
                "Modelica.Magnetic.QuasiStatic.FundamentalWave.Examples.BasicMachines.InductionMachines.IMC_YD",
                "Modelica.Electrical.Machines.Examples.Transformers.TransformerTestbench",
                "Modelica.Magnetic.FluxTubes.Examples.Hysteresis.InductorWithHysteresis",
                "Modelica.Fluid.Examples.IncompressibleFluidNetwork"
            ]
        }))
    );
}

/// The v26 boundary adds one typed row for the noise-driven actuator, which
/// simulates for the first time on the same run as the nine of v25. Its
/// non-high channels jump at events, and OMC stores the same values at the
/// same instants: a comparator limitation. It was not strict-high (it did not
/// simulate before) and no row is retired: strict-high stays 348 and the
/// exception rows go from 69 to 70.
#[test]
fn the_v26_boundary_adds_only_the_actuator_with_noise_comparator_limitation() {
    let baseline =
        load_msl_quality_baseline(&msl_quality_baseline_path()).expect("load checked baseline");
    let head = boundary_to(
        baseline
            .reference_boundary_migration
            .expect("checked boundary chain"),
        26,
    );
    assert_exclusions_balance(&head);
    assert_eq!(head.metric.from_quality_gate_version, 25);
    assert_eq!(
        (
            head.metric.strict_high_before,
            head.metric.strict_high_after
        ),
        (348, 348)
    );
    assert_eq!(
        (
            head.metric.excluded_strict_high_before,
            head.metric.excluded_non_high_before
        ),
        (0, 1)
    );
    assert_eq!(
        (
            head.policy_excluded_before,
            head.metric.policy_excluded_after
        ),
        (69, 70)
    );
    assert_eq!(
        head.reviewed_changes,
        Some(serde_json::json!({
            "newly_excluded": ["Modelica.Blocks.Examples.Noise.ActuatorWithNoise"]
        }))
    );
}

#[test]
fn verified_reference_recoveries_return_only_strict_high_models_to_comparison() {
    let baseline =
        load_msl_quality_baseline(&msl_quality_baseline_path()).expect("load checked baseline");
    let mut link = boundary_to(
        baseline
            .reference_boundary_migration
            .expect("checked boundary chain"),
        MSL_QUALITY_GATE_VERSION,
    );
    for (version, before, after) in [
        (44, 6, 5),
        (43, 7, 6),
        (42, 8, 7),
        (41, 9, 8),
        (40, 12, 9),
        (39, 13, 12),
        (38, 14, 13),
        (37, 15, 14),
        (36, 16, 15),
        (35, 18, 16),
        (34, 20, 18),
        (33, 22, 20),
        (32, 24, 22),
        (31, 33, 24),
        (30, 39, 33),
        (29, 40, 39),
        (28, 42, 40),
        (27, 70, 42),
    ] {
        assert_exclusions_balance(&link);
        assert_eq!(link.metric.to_quality_gate_version, version);
        assert_eq!(link.metric.from_quality_gate_version, version - 1);
        assert_eq!(link.policy_excluded_before, before);
        assert_eq!(link.metric.policy_excluded_after, after);
        assert_eq!(link.metric.strict_high_before, 0);
        assert_eq!(link.metric.strict_high_after, before - after);
        assert_eq!(link.metric.excluded_strict_high_before, 0);
        assert_eq!(link.metric.excluded_non_high_before, 0);
        assert!(link.roster_additions.is_empty());
        assert!(link.reviewed_changes.is_none());
        link = *link
            .previous
            .expect("retain the preceding reviewed migration");
    }
    assert_eq!(link.metric.to_quality_gate_version, 26);
}
