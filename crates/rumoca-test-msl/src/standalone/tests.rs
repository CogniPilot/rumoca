use super::*;

const BUFFER: &str = "Modelica.Electrical.Analog.Examples.OpAmps.OpAmpCircuits.Buffer";

#[test]
fn partitions_before_simulation_even_if_the_parent_is_on_another_shard() {
    let partials = BTreeSet::from(["Partial".to_owned()]);
    let sibling = "Modelica.Electrical.Analog.Examples.OpAmps.OpAmpCircuits.Other";
    let names = ["Z", BUFFER, "Partial", sibling, "A"];
    let selected = select("v4.1.0", names, &partials).unwrap();
    assert_eq!(selected.model_names, ["Z", sibling, "A"]);
    assert!(matches!(selected.exclusions["Partial"], Exclusion::Partial));
    let Exclusion::RequiresEnclosingModel { example, .. } = &selected.exclusions[BUFFER] else {
        panic!("Buffer is concrete");
    };
    assert_eq!(
        example,
        "Modelica.Electrical.Analog.Examples.OpAmps.NonInvertingAmplifier"
    );
    assert_eq!(
        select("other", names, &partials).unwrap().model_names,
        ["Z", BUFFER, sibling, "A"]
    );
    assert!(select("v4.1.0", [BUFFER, BUFFER], &partials).is_err());
}

#[test]
fn reviewed_components_have_distinct_standalone_examples_in_the_fixed_roster() {
    let baseline: serde_json::Value = serde_json::from_str(include_str!(
        "../../tests/msl_tests/msl_quality_baseline.json"
    ))
    .unwrap();
    let names = baseline["model_states"].as_object().unwrap();
    let partials = serde_json::from_value(baseline["partial_model_names"].clone()).unwrap();
    let selected = select(
        baseline["msl_version"].as_str().unwrap(),
        names.keys().map(String::as_str),
        &partials,
    )
    .unwrap();
    assert_eq!(names.len(), 566);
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
        "../../tests/msl_tests/msl_simulation_targets.json"
    ))
    .unwrap();
    for name in committed {
        assert!(!selected.exclusions.contains_key(&name), "{name}");
    }
}
