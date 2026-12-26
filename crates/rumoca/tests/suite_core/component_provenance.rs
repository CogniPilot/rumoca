//! `rumoca_compile::compile::component_provenance`: the class each component
//! instance was instantiated from, where that class came from, whether
//! extends/redeclare changed it, and its parameter members.

use rumoca::Compiler;
use rumoca_compile::compile::{ComponentProvenance, component_provenance};

const SOURCE: &str = r#"package Lib
  type Signal = enumeration(Nominal, Sine);
  record Gains
    parameter Real k = 1;
  end Gains;
  block Bound
    parameter Real limit;
    parameter String id;
    input Real u;
    output Real margin;
  equation
    margin = limit - u;
  end Bound;
  block Peak
    parameter Real bound;
    parameter Signal signal = Signal.Nominal;
    parameter Real freqHz = 1;
    output Real y;
  equation
    y = 0;
  end Peak;
  block Tuned
    parameter Real a = 1;
    parameter Gains g;
  end Tuned;
end Lib;
block MyBound
  extends Lib.Bound;
end MyBound;
model Holder
  replaceable Lib.Bound g(limit = 1, id = "h");
equation
  g.u = 0;
end Holder;
model Root
  parameter Real m = 2;
  Lib.Bound e(limit = 0.12/m, id = "R-1");
  Lib.Peak w[2](bound = {0.1, 0.2}, each signal = Lib.Signal.Sine);
  MyBound e2(limit = 0.3, id = "R-2");
  Holder h(redeclare MyBound g(limit = 2, id = "r"));
  Lib.Tuned t;
  Lib.Peak off(bound = 1) if false;
  Real x(start = 0, fixed = true);
equation
  der(x) = -x + w[1].y + w[2].y;
  e.u = x;
  e2.u = x;
end Root;
"#;

fn provenance() -> Vec<ComponentProvenance> {
    let result = Compiler::new()
        .model("Root")
        .compile_str(SOURCE, "Root.mo")
        .expect("compile provenance model");
    component_provenance(result.resolved.inner(), "Root").expect("provenance of Root")
}

fn component<'a>(all: &'a [ComponentProvenance], path: &str) -> &'a ComponentProvenance {
    all.iter()
        .find(|c| c.path == path)
        .unwrap_or_else(|| panic!("no provenance for {path}: {all:#?}"))
}

fn parameter_names(c: &ComponentProvenance) -> Vec<&str> {
    c.parameters.iter().map(|p| p.name.as_str()).collect()
}

#[test]
fn library_instance_reports_its_class_modifiers_and_parameters() {
    let all = provenance();
    let e = component(&all, "e");
    assert_eq!(e.class_name.as_deref(), Some("Lib.Bound"));
    assert_eq!(e.declared_class.as_deref(), Some("Lib.Bound"));
    assert_eq!(e.class_file.as_deref(), Some("Root.mo"));
    assert!(!e.redeclared && !e.redeclare_modifiers && !e.class_overrides);
    assert!(e.extends.is_empty());
    assert_eq!(parameter_names(e), ["limit", "id"]);
    assert_eq!(e.parameters[0].path, "e.limit");
    let names: Vec<_> = e.modifiers.iter().map(|m| m.name.as_str()).collect();
    assert_eq!(names, ["limit", "id"]);
}

#[test]
fn array_of_instances_gets_one_record_per_element() {
    let all = provenance();
    for path in ["w[1]", "w[2]"] {
        let w = component(&all, path);
        assert_eq!(w.class_name.as_deref(), Some("Lib.Peak"));
        assert_eq!(parameter_names(w), ["bound", "signal", "freqHz"]);
    }
    assert_eq!(component(&all, "w[2]").parameters[0].path, "w[2].bound");
    let signal = component(&all, "w[1]")
        .modifiers
        .iter()
        .find(|m| m.name == "signal")
        .expect("signal modifier");
    assert!(signal.each && !signal.redeclare);
}

#[test]
fn extends_and_redeclare_are_reported() {
    let all = provenance();
    let e2 = component(&all, "e2");
    assert_eq!(e2.class_name.as_deref(), Some("MyBound"));
    assert_eq!(e2.extends, ["Lib.Bound"]);
    assert!(!e2.redeclared);
    // inherited parameters are members of the instance
    assert_eq!(parameter_names(e2), ["limit", "id"]);

    let g = component(&all, "h.g");
    assert_eq!(g.class_name.as_deref(), Some("MyBound"));
    assert_eq!(g.declared_class.as_deref(), Some("Lib.Bound"));
    assert!(g.redeclared);

    let h = component(&all, "h");
    assert!(h.redeclare_modifiers);
    assert!(h.modifiers.iter().any(|m| m.redeclare));
}

#[test]
fn record_members_belong_to_the_record_instance() {
    let all = provenance();
    let t = component(&all, "t");
    assert_eq!(parameter_names(t), ["a"]);
    let g = component(&all, "t.g");
    assert_eq!(g.class_name.as_deref(), Some("Lib.Gains"));
    assert_eq!(parameter_names(g), ["k"]);
}

#[test]
fn disabled_conditional_component_has_no_record() {
    let all = provenance();
    assert!(
        all.iter().all(|c| !c.path.starts_with("off")),
        "disabled `off` reported: {all:#?}"
    );
}

#[test]
fn scene_inspection_uses_effective_classes_and_enabled_array_elements() {
    let contract: rumoca::SceneContract = serde_json::from_value(serde_json::json!({
        "schema": 1,
        "roles": {"limit": "Lib.Bound", "special": "MyBound", "wave": "Lib.Peak"}
    }))
    .unwrap();
    let scene = Compiler::new()
        .model("Root")
        .inspect_scene(SOURCE, "Root.mo", &contract)
        .unwrap();
    let entries: Vec<_> = scene
        .participants
        .iter()
        .map(|p| (p.path.as_str(), p.model.as_str(), p.roles.join(" ")))
        .collect();
    assert_eq!(
        entries,
        [
            ("e", "Lib.Bound", "limit".to_string()),
            ("e2", "MyBound", "limit special".to_string()),
            ("h.g", "MyBound", "limit special".to_string()),
            ("w[1]", "Lib.Peak", "wave".to_string()),
            ("w[2]", "Lib.Peak", "wave".to_string()),
        ]
    );
}

#[test]
fn scene_checks_reachable_defaults_by_declaration_identity() {
    const SERVICE: &str = r#"
      package Services
        function missing
          input Real u;
          output Real y;
        algorithm
          y := u;
        end missing;
      end Services;
      function missing
        input Real u;
        output Real y;
      algorithm
        y := u;
      end missing;
      model Standalone
        Real x = missing(time);
      end Standalone;
      model Request
        Real x = Services.missing(time);
      end Request;
    "#;
    let contract: rumoca::SceneContract = serde_json::from_value(serde_json::json!({
        "schema": 1, "roles": {}, "unbound": {"field": "Services.missing"}
    }))
    .unwrap();
    let inspect = |model: &str| {
        Compiler::new()
            .model(model)
            .inspect_scene(SERVICE, "Probe.mo", &contract)
            .unwrap()
    };
    assert!(inspect("Standalone").missing.is_empty());
    assert_eq!(inspect("Request").missing, ["field"]);

    let scenes = Compiler::new()
        .model("Standalone")
        .inspect_scenes(
            SERVICE,
            "Probe.mo",
            &contract,
            &["Request".into(), "Standalone".into()],
        )
        .unwrap();
    assert_eq!(scenes.len(), 3);
    assert_eq!(scenes[0].model, "Standalone");
    assert_eq!(scenes[1].model, "Request");
    assert_eq!(scenes[1].missing, ["field"]);
    assert_eq!(scenes[0].missing, scenes[2].missing);
    assert!(scenes[2].missing.is_empty());
}

#[test]
fn scene_distinguishes_owners_from_outer_aliases() {
    let source = r#"
        model Provider
          Real x = 1;
        end Provider;
        model Consumer
          outer Provider service;
          Provider inactive[0];
          Real y = service.x;
        end Consumer;
        model Root
          inner Provider service;
          Consumer consumer[2];
        end Root;
    "#;
    let contract: rumoca::SceneContract = serde_json::from_value(serde_json::json!({
        "schema":1,"roles":{"provider":"Provider"}
    }))
    .unwrap();
    let report = Compiler::new()
        .model("Root")
        .inspect_scene(source, "Root.mo", &contract)
        .unwrap();
    assert_eq!(report.participants.len(), 1);
    assert_eq!(report.participants[0].path, "service");
}

#[test]
fn scene_modifier_rows_preserve_nested_array_axes() {
    let contract: rumoca::SceneContract = serde_json::from_value(serde_json::json!({
        "schema": 1, "roles": {"load": "Port"}, "bindings": ["load"]
    }))
    .unwrap();
    let mut report = Compiler::new()
        .model("Root")
        .inspect_scene(
            r#"
        model Port
          Real load = 1;
        end Port;
        model Assembly
          Port joint[2, 2];
        end Assembly;
        model Root
          Assembly wing[2];
        end Root;
        "#,
            "Root.mo",
            &contract,
        )
        .unwrap();
    let template = r#"{{ bindings.load.wing.children.joint.rows }}"#;
    let text = report.render_template(&contract, template).unwrap();
    let axes: Vec<Vec<Vec<usize>>> = serde_json::from_str(&text).unwrap();
    assert_eq!(axes, [[[1, 2], [3, 4]], [[5, 6], [7, 8]]]);
    assert_eq!(report.participants[5].path, "wing[2].joint[1,2]");
    report.participants.pop();
    let error = report.render_template(&contract, template).unwrap_err();
    assert!(error.to_string().contains("non-rectangular"));
}
