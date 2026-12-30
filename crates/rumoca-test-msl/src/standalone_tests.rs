use rumoca_msl_quality::standalone::{Exclusion, select};

#[test]
fn reviewed_components_have_distinct_standalone_examples_in_the_fixed_roster() {
    let baseline: serde_json::Value =
        serde_json::from_str(include_str!("../tests/msl_tests/msl_quality_baseline.json")).unwrap();
    let names = baseline["model_states"].as_object().unwrap();
    let partials = serde_json::from_value(baseline["partial_model_names"].clone()).unwrap();
    let selected = select(
        baseline["msl_version"].as_str().unwrap(),
        names.keys().map(String::as_str),
        &partials,
    )
    .unwrap();
    assert_eq!(
        names.len(),
        selected.model_names.len() + selected.exclusions.len()
    );
    assert_eq!(partials.len(), 13);
    assert_eq!(selected.exclusions.len(), 13 + 19);
    assert_eq!(selected.model_names.len(), 534);
    for reason in selected.exclusions.values() {
        if let Exclusion::RequiresEnclosingModel { example, requires } = reason {
            assert!(!requires.trim().is_empty());
            assert!(selected.model_names.contains(example), "{example}");
        }
    }
    let committed: Vec<String> = serde_json::from_str(include_str!(
        "../tests/msl_tests/msl_simulation_targets.json"
    ))
    .unwrap();
    for name in committed {
        assert!(!selected.exclusions.contains_key(&name), "{name}");
    }
}

#[test]
fn compiler_evidence_survives_the_transition_to_standalone_targets() {
    use rumoca_msl_quality::standalone::{check_snapshot_rosters, snapshot_targets};
    let baseline: serde_json::Value =
        serde_json::from_str(include_str!("../tests/msl_tests/msl_quality_baseline.json")).unwrap();
    let targets = snapshot_targets(&baseline).unwrap().unwrap();
    let mut current = baseline.clone();
    current["sim_target_models"] = targets.model_names.len().into();
    current["standalone_exclusions"] = serde_json::to_value(&targets.exclusions).unwrap();
    check_snapshot_rosters(&current, &baseline).unwrap();
    let mut missing = current.clone();
    missing["model_states"]
        .as_object_mut()
        .unwrap()
        .remove(&targets.model_names[0]);
    assert!(check_snapshot_rosters(&missing, &baseline).is_err());
    let mut swapped = current.clone();
    let states = swapped["model_states"].as_object_mut().unwrap();
    let state = states.remove(&targets.model_names[0]).unwrap();
    states.insert("Unrelated".into(), state);
    assert!(check_snapshot_rosters(&swapped, &baseline).is_err());
    let removed = targets.exclusions.keys().next().unwrap();
    current["model_states"][removed]["certified"] = true.into();
    assert!(check_snapshot_rosters(&current, &baseline).is_err());
}
