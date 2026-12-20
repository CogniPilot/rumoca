use super::*;
use crate::{
    SolveArithmeticProfile, SolvePureCallIdentity, SolvePureCallOutput, SolveScalarType,
    SolveValue, SolveValueType,
};
use rumoca_core::{SourceId, Span};
use std::num::NonZeroU64;

fn declaration(name: &str) -> serde_json::Value {
    serde_json::json!({
        "schema_version": 2,
        "name": name,
        "layout": "dense-host-v1",
        "max_unrolled_passes": MAX_UNROLLED_PASSES,
        "max_unrolled_operations": MAX_UNROLLED_OPERATIONS,
        "admits_nested_map_frames": false,
        "max_call_partition_operations": 256,
        "local_budget_bytes": 1_048_576,
    })
}

fn profile(name: &str) -> SolveTargetProfile {
    serde_json::from_value(declaration(name)).unwrap()
}

fn table(value: f64) -> SolvePureCallTable {
    let arithmetic = SolveArithmeticProfile::construct(
        crate::SolveRealFormat::Binary64,
        crate::SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
    );
    let real = SolveValueType::scalar(SolveScalarType::real(arithmetic));
    let span = Span::from_offsets(SourceId::from_source_name("target.mo"), 1, 2);
    SolvePureCallTable::construct(arithmetic, |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![],
            vec![SolvePureCallOutput::result(real)],
            span,
            |builder, _, outputs| {
                let value = builder.constant(SolveValue::real(arithmetic, value), span)?;
                builder.store(outputs[0], value, span)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

#[test]
fn unsupported_profile_choices_refuse_instead_of_using_host_defaults() {
    for (key, value) in [
        ("schema_version", serde_json::json!(1)),
        ("schema_version", serde_json::json!(3)),
        ("max_call_partition_operations", serde_json::json!(0)),
        ("local_budget_bytes", serde_json::json!(0)),
        ("local_budget_bytes", serde_json::json!(-1)),
        ("name", serde_json::json!(" ")),
        ("layout", serde_json::json!("sparse")),
        ("integer_deployment", serde_json::json!("i24")),
        ("max_unrolled_passes", serde_json::json!(33)),
        ("max_unrolled_operations", serde_json::json!(1023)),
        ("wcet_budget", serde_json::json!(100)),
        ("admits_nested_map_frames", serde_json::json!("true")),
    ] {
        let mut declared = declaration("host");
        declared[key] = value;
        assert!(
            serde_json::from_value::<SolveTargetProfile>(declared).is_err(),
            "{key}"
        );
    }
}

/// SOLVE-C150: a profile may raise its straight-line operation budget.
#[test]
fn a_profile_may_raise_its_straight_line_budget() {
    let mut declared = declaration("host");
    declared["max_unrolled_operations"] = serde_json::json!(4096);
    let profile = serde_json::from_value::<SolveTargetProfile>(declared).unwrap();
    assert_eq!(profile.max_unrolled_operations(), 4096);
    assert_eq!(profile.select().max_unrolled_operations(), 4096);
}

#[test]
fn specialization_identity_is_reproducible_and_invalidates_both_inputs() {
    let host = profile("host");
    let other = profile("other-host");
    let first = host.select().bind(&table(1.0)).unwrap();
    assert_eq!(first, host.select().bind(&table(1.0)).unwrap());
    let changed_program = host.select().bind(&table(2.0)).unwrap();
    assert_ne!(first.program(), changed_program.program());
    assert_eq!(first.profile(), changed_program.profile());
    let changed_profile = other.select().bind(&table(1.0)).unwrap();
    assert_eq!(first.program(), changed_profile.program());
    assert_ne!(first.profile(), changed_profile.profile());
    let mut declaration = declaration("host");
    declaration["admits_nested_map_frames"] = serde_json::json!(true);
    let maps: SolveTargetProfile = serde_json::from_value(declaration).unwrap();
    let changed_capability = maps.select().bind(&table(1.0)).unwrap();
    assert_eq!(first.program(), changed_capability.program());
    assert_ne!(first.profile(), changed_capability.profile());
    assert!(maps.select().admits_nested_map_frames());
    assert!(!host.select().admits_nested_map_frames());
    assert!(
        !SolveTargetProfile::current_dense_host()
            .select()
            .admits_nested_map_frames()
    );
}

#[test]
fn checked_profile_round_trip_retains_its_choices() {
    let original = profile("host");
    let replay: SolveTargetProfile =
        serde_json::from_str(&serde_json::to_string(&original).unwrap()).unwrap();
    assert_eq!(original, replay);
    assert_eq!(replay.select().layout(), SolveTargetLayout::DenseHostV1);
    assert!(!replay.select().admits_nested_map_frames());
}

#[test]
fn version_two_requires_both_resource_declarations() {
    for key in ["max_call_partition_operations", "local_budget_bytes"] {
        let mut declared = declaration("host");
        declared.as_object_mut().unwrap().remove(key);
        let error = serde_json::from_value::<SolveTargetProfile>(declared).unwrap_err();
        assert!(
            error.to_string().contains(&format!("{key} is required")),
            "{error}"
        );
    }
    let mut legacy = declaration("host");
    legacy["schema_version"] = serde_json::json!(1);
    let error = serde_json::from_value::<SolveTargetProfile>(legacy).unwrap_err();
    assert!(error.to_string().contains("schema_version = 2"), "{error}");
}

#[test]
fn legacy_version_one_declaration_reaches_the_migration_refusal() {
    let legacy = serde_json::json!({
        "schema_version": 1,
        "name": "host",
        "layout": "dense-host-v1",
        "max_unrolled_passes": MAX_UNROLLED_PASSES,
        "max_unrolled_operations": MAX_UNROLLED_OPERATIONS,
        "admits_nested_map_frames": false,
    });
    let error = serde_json::from_value::<SolveTargetProfile>(legacy).unwrap_err();
    assert!(error.to_string().contains("schema_version = 2"), "{error}");
}

#[test]
fn resource_declarations_are_selected_as_declared() {
    let mut declared = declaration("small");
    declared["max_call_partition_operations"] = serde_json::json!(32);
    declared["local_budget_bytes"] = serde_json::json!(512);
    declared["integer_deployment"] = serde_json::json!("compact");
    let small: SolveTargetProfile = serde_json::from_value(declared).unwrap();
    assert_eq!(small.select().max_call_partition_operations(), 32);
    assert_eq!(small.select().local_budget_bytes(), 512);
    assert_eq!(
        small.select().integer_deployment(),
        SolveIntegerDeployment::Compact
    );
    let host = SolveTargetProfile::current_dense_host();
    assert_eq!(host.select().max_call_partition_operations(), 256);
    assert_eq!(host.select().local_budget_bytes(), 1 << 20);
    assert_eq!(
        host.select().integer_deployment(),
        SolveIntegerDeployment::Wide
    );
    assert_eq!(
        serde_json::from_value::<SolveTargetProfile>(serde_json::to_value(&host).unwrap()).unwrap(),
        host
    );
}

#[test]
fn tile_storage_is_selected_as_declared_and_defaults_to_none() {
    let mut declared = declaration("tiled");
    declared["tile_bytes"] = serde_json::json!(49_152);
    declared["tile_register_bytes"] = serde_json::json!(256);
    let tiled: SolveTargetProfile = serde_json::from_value(declared).unwrap();
    assert_eq!(
        (tiled.tile_bytes(), tiled.tile_register_bytes()),
        (49_152, 256)
    );
    for untiled in [profile("untiled"), SolveTargetProfile::current_dense_host()] {
        assert_eq!(
            (untiled.tile_bytes(), untiled.tile_register_bytes()),
            (0, 0)
        );
    }
}
