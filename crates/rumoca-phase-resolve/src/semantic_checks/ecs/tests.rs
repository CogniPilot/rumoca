use super::*;

fn diagnostics(text: &str) -> Vec<String> {
    let def = rumoca_phase_parse::parse_to_ast(text, "sample.mo").expect("test source");
    let mut tree = ast::ClassTree::from_parsed(def);
    tree.source_map.add("sample.mo", text);
    let lookup = crate::resolve_lookup(ast::ParsedTree::new(tree));
    match lookup.complete() {
        Ok(_) => Vec::new(),
        Err(failure) => failure
            .diagnostics()
            .iter()
            .filter(|d| d.is_error())
            .map(|d| format!("{} {}", d.code.as_deref().unwrap_or_default(), d.message))
            .collect(),
    }
}

#[test]
fn inherits_contract_but_unmarked_models_keep_modelica_semantics() {
    let errors = diagnostics(
        r#"
        partial model Vehicle annotation(__rumoca(ECS="entity")); end Vehicle;
        model Base Real exposed; end Base;
        model Drone extends Vehicle; extends Base;
            output Real height;
        protected
            Real internal;
        end Drone;
        model Entity Real scratch; end Entity;
    "#,
    );
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(errors[0].contains("ER051 Base.exposed"), "{errors:?}");
}

#[test]
fn compares_even_unconnected_component_declarations() {
    let errors = diagnostics(
        r#"
        partial connector Contract constant Integer version;
            annotation(__rumoca(ECS="component"));
        end Contract;
        connector Port extends Contract(version=1); output Real signal[2]; end Port;
        connector Slot extends Contract(version=1); input Real signal[3]; end Slot;
    "#,
    );
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(errors[0].contains("ER052 Slot.signal"), "{errors:?}");
}

#[test]
fn follows_aliased_imports_but_ignores_documentation_links() {
    let errors = diagnostics(
        r#"
        package Sites
            model Reef end Reef;
            annotation(__rumoca(ECS="worlds"));
        end Sites;
        package Vehicles
            model Boat
                import Alias=Sites.Reef;
                protected Alias internal;
            end Boat;
            model Legal "Sites.Reef" end Legal;
            annotation(__rumoca(ECS="entities"));
        end Vehicles;
    "#,
    );
    assert!(!errors.is_empty());
    assert!(
        errors
            .iter()
            .all(|s| s.contains("ER053 Vehicles.Boat cannot depend on Sites.Reef")),
        "{errors:?}"
    );
}

#[test]
fn requires_one_inherited_world_service_and_no_internal_world() {
    let errors = diagnostics(
        r#"
        model Environment annotation(__rumoca(ECS="world")); end Environment;
        model Region extends Environment; end Region;
        partial model Service annotation(__rumoca(ECS="system")); end Service;
        partial model Base extends Service; outer Environment world; end Base;
        model Good extends Base; end Good;
        model Missing extends Service; end Missing;
        model Shadow extends Base; protected Region local; end Shadow;
        model Second extends Base; outer Region other; end Second;
        model Unmarked Region inside; end Unmarked;
        "#,
    );
    assert_eq!(errors.len(), 3, "{errors:?}");
    for name in ["Missing", "Shadow", "Second"] {
        assert!(
            errors.iter().any(|e| e.contains(&format!("ER051 {name}"))),
            "{errors:?}"
        );
    }
}

#[test]
fn parameter_models_do_not_bypass_the_implementation_boundary() {
    let errors = diagnostics(
        r#"
        model Internal end Internal;
        record Setup parameter Real speed; end Setup;
        model Unit
          parameter Setup config;
          parameter Internal hidden;
          annotation(__rumoca(ECS="entity"));
        end Unit;
        "#,
    );
    assert!(
        errors.iter().any(|e| e.contains("ER051 Unit.hidden")),
        "{errors:?}"
    );
}

#[test]
fn rejects_conflicting_role_markers() {
    let errors =
        diagnostics(r#"model Unit annotation(__rumoca(ECS="entity", ECS="system")); end Unit;"#);
    assert!(errors.iter().any(|e| e.contains("ER051")), "{errors:?}");
}
