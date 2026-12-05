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
