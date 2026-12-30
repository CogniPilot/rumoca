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
fn complete_roster_rejects_swaps_omissions_and_duplicate_shards() {
    let targets = select("v4.1.0", ["A", BUFFER, "B"], &BTreeSet::new()).unwrap();
    assert!(
        targets
            .validate_targets(&["B".into(), "A".into()], true)
            .is_ok()
    );
    assert!(targets.validate_targets(&["A".into()], false).is_ok());
    assert!(targets.validate_targets(&["A".into()], true).is_err());
    assert!(
        targets
            .validate_targets(&["A".into(), "A".into()], true)
            .is_err()
    );
    assert!(
        targets
            .validate_targets(&["A".into(), BUFFER.into()], true)
            .is_err()
    );
}
