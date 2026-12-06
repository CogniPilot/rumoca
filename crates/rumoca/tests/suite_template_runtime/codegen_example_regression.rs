use std::fs;
use std::path::{Path, PathBuf};

use rumoca::Compiler;
use tempfile::tempdir;

fn write_text(path: &Path, content: &str) {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent).expect("create parent directory");
    }
    fs::write(path, content).expect("write file");
}

fn examples_template_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../examples/codegen")
}

fn checked_report_target_root() -> PathBuf {
    examples_template_root().join("checked_dae_report")
}

fn render_checked_report(dae: &rumoca_compile::compile::Dae, model_name: &str) -> String {
    let target = rumoca_compile::codegen::targets::TargetBundle::load(
        checked_report_target_root()
            .to_str()
            .expect("checked report target path should be utf8"),
    )
    .expect("load checked report target");
    let manifest = target
        .parse_manifest()
        .expect("parse checked report target");
    let rendered = rumoca_compile::codegen::targets::render_dae_target_files(
        &target, &manifest, dae, model_name,
    )
    .expect("render checked report target");
    assert_eq!(rendered.len(), 1, "report target has one output owner");
    rendered
        .into_iter()
        .next()
        .expect("one report output exists")
        .content
}

fn setup_mock_source_roots(root: &Path) -> (PathBuf, PathBuf, PathBuf) {
    let main_root = root.join("MainLib");
    let helper_root = root.join("HelperTypes");
    let service_root = root.join("ServiceTypes");

    write_text(
        &main_root.join("package.mo"),
        r#"
package MainLib
  model Example
    parameter Real r = HelperTypes.defaultR + ServiceTypes.bias;
    Real x(start=1);
  equation
    der(x) = -r * x;
  end Example;
end MainLib;
"#,
    );

    write_text(
        &helper_root.join("package.mo"),
        r#"
package HelperTypes
  constant Real defaultR = 10;
end HelperTypes;
"#,
    );

    write_text(
        &service_root.join("package.mo"),
        r#"
package ServiceTypes
  constant Real bias = 1;
end ServiceTypes;
"#,
    );

    (main_root, helper_root, service_root)
}

#[test]
fn all_direct_example_templates_render_in_ci() {
    let source = r#"
model ExampleTemplateSmoke
  Real x(start = 1);
  parameter Real k = 2;
equation
  der(x) = -k * x;
end ExampleTemplateSmoke;
"#;

    let result = Compiler::new()
        .model("ExampleTemplateSmoke")
        .compile_str(source, "ExampleTemplateSmoke.mo")
        .expect("compile example-template smoke model");
    let mut template_names = Vec::new();
    for entry in fs::read_dir(examples_template_root()).expect("read examples template root") {
        let path = entry.expect("read examples template entry").path();
        if path.extension().and_then(|ext| ext.to_str()) != Some("jinja") {
            continue;
        }
        let name = path
            .file_name()
            .expect("example template should have a file name")
            .to_string_lossy()
            .to_string();
        let rendered = result
            .render_template(path.to_string_lossy().as_ref())
            .unwrap_or_else(|err| panic!("render example template {name}: {err}"));
        assert!(
            !rendered.trim().is_empty(),
            "example template {name} rendered empty output"
        );
        assert!(
            !rendered.contains("{{") && !rendered.contains("{%"),
            "example template {name} leaked a Jinja placeholder"
        );
        template_names.push(name);
    }
    template_names.sort();
    assert_eq!(template_names, vec!["custom_checked_variables.jinja"]);
}

#[test]
fn checked_dae_report_uses_canonical_variables_and_systems() {
    let source = r#"
model SympyDecay
  Real x(start = 1);
  parameter Real k = 0.5;
equation
  der(x) = -k * x;
end SympyDecay;
"#;
    let result = Compiler::new()
        .model("SympyDecay")
        .compile_str(source, "SympyDecay.mo")
        .expect("compile checked report regression model");
    let report = render_checked_report(&result.dae, "SympyDecay");

    // The first literal is pinned to `dae_backend::TEMPLATE_SCHEMA_VERSION`:
    // the report template renders `dae.schema.version`, so every change to the
    // projected template shape bumps that constant and this literal with it.
    for expected in [
        "checked-dae-report 10",
        "model SympyDecay",
        "parameter k real",
        "state x real",
        "continuous_owners 1",
    ] {
        assert!(
            report.contains(expected),
            "checked report should contain {expected:?}, got:\n{report}"
        );
    }
}

#[test]
fn checked_dae_report_preserves_event_owners() {
    let source = r#"
model ReportEvent
  Real x(start = 0);
  discrete Integer selected(start = 0);
equation
  der(x) = 1;
  when x >= 0.5 then
    selected = 1;
  end when;
end ReportEvent;
"#;
    let result = Compiler::new()
        .model("ReportEvent")
        .compile_str(source, "ReportEvent.mo")
        .expect("compile checked event model");
    let report = render_checked_report(&result.dae, "ReportEvent");

    assert!(
        report.contains("b1c_owners 1"),
        "checked report must consume the atomic B.1c owner, got:\n{report}"
    );
    assert!(
        report.contains("conditions "),
        "checked report must consume the condition system, got:\n{report}"
    );
}

#[test]
fn compile_fails_when_transitive_root_source_roots_are_not_loaded() {
    let temp = tempdir().expect("tempdir");
    let (main_root, _helper_root, _service_root) = setup_mock_source_roots(temp.path());
    let source = r#"
model Wrapper
  extends MainLib.Example;
end Wrapper;
"#;

    let result = Compiler::new()
        .model("Wrapper")
        .source_root(main_root.to_string_lossy().as_ref())
        .compile_str(source, "Wrapper.mo");

    assert!(result.is_err(), "missing transitive roots must fail");
    let error = format!("{:?}", result.expect_err("error expected"));
    assert!(
        error.contains("HelperTypes") || error.contains("ServiceTypes"),
        "error should name an unresolved transitive root, got: {error}"
    );
}

#[test]
fn checked_dae_report_renders_with_all_source_roots_loaded() {
    let temp = tempdir().expect("tempdir");
    let (main_root, helper_root, service_root) = setup_mock_source_roots(temp.path());
    let source = r#"
model Wrapper
  import HelperTypes;
  import ServiceTypes;
  extends MainLib.Example;
end Wrapper;
"#;

    let result = Compiler::new()
        .model("Wrapper")
        .source_root(main_root.to_string_lossy().as_ref())
        .source_root(helper_root.to_string_lossy().as_ref())
        .source_root(service_root.to_string_lossy().as_ref())
        .compile_str(source, "Wrapper.mo")
        .expect("compile wrapper model");
    let report = render_checked_report(&result.dae, "Wrapper");

    assert!(report.contains("model Wrapper"));
    assert!(report.contains("parameter r real"));
    assert!(report.contains("state x real"));
}

#[test]
fn checked_dae_report_preserves_msl_resistor_units() {
    let source = r#"
package Modelica
  package Units
    package SI
      type Resistance = Real(final quantity = "ElectricResistance", final unit = "Ohm", final displayUnit = "Ohm");
      type Voltage = Real(final unit = "V");
      type Current = Real(final unit = "A");
    end SI;
  end Units;

  package Electrical
    package Analog
      package Basic
        model Resistor
          parameter Modelica.Units.SI.Resistance R = 1;
          Modelica.Units.SI.Voltage v;
          Modelica.Units.SI.Current i;
        equation
          v = R * i;
        end Resistor;
      end Basic;
    end Analog;
  end Electrical;
end Modelica;

model MslResistorExample
  extends Modelica.Electrical.Analog.Basic.Resistor;
equation
  i = 1;
end MslResistorExample;
"#;

    let result = Compiler::new()
        .model("MslResistorExample")
        .compile_str(source, "MslResistorExample.mo")
        .expect("compile MSL resistor wrapper");
    let report = render_checked_report(&result.dae, "MslResistorExample");

    assert!(
        report.contains("parameter R real unit=Ohm"),
        "checked report should preserve the resistor unit, got:\n{report}"
    );
}

const PHYSICAL_CONNECT_SOURCE: &str = r#"
package P
  type Force = Real(unit = "N", quantity = "Force", displayUnit = "kN");
  connector Flange
    Real s(unit = "m", quantity = "Length");
    flow Force f;
  end Flange;
  model Mass
    parameter Real m = 1;
    Real v;
    Flange a;
  equation
    der(a.s) = v;
    m * der(v) = a.f;
  end Mass;
  model Spring
    parameter Real k = 2;
    Flange a;
    Flange b;
  equation
    a.f = k * (a.s - b.s);
    a.f + b.f = 0;
  end Spring;
  model Fixed
    Flange a;
  equation
    a.s = 0;
  end Fixed;
  model Sys
    Mass mass;
    Spring spring;
    Fixed ground;
  equation
    connect(mass.a, spring.a);
    connect(spring.b, ground.a);
  end Sys;
end P;
"#;

/// Connector prefixes and physical-quantity attributes reach DAE templates,
/// and equations generated from a connector-level `connect` point at it.
#[test]
fn physical_attributes_and_connect_provenance_reach_the_dae_template_context() {
    let result = Compiler::new()
        .model("P.Sys")
        .compile_str(PHYSICAL_CONNECT_SOURCE, "P.mo")
        .unwrap_or_else(|err| panic!("compile P.Sys: {err}"));
    let rendered = result
        .render_template_str(
            "{% for v in dae.variables if v.name in ['mass.a.f', 'mass.a.s'] %}\
             {{ v.name }}:{{ v.attributes.physical.flow }}:{{ v.attributes.physical.stream }}:\
             {{ v.attributes.physical.quantity }}:{{ v.attributes.physical.type_name }}:\
             {{ v.attributes.physical.display_unit }};{% endfor %}",
        )
        .expect("render physical attribute template");
    assert_eq!(
        rendered,
        "mass.a.s:false:false:Length:Real:none;mass.a.f:true:false:Force:P.Force:kN;"
    );
    let spans = result
        .render_template_str(
            "{% for o in dae.systems.continuous.owners if o.provenance.origin is mapping %}\
             {{ o.provenance.origin.generated }}@{{ o.provenance.span.start }}:{{ o.provenance.span.end }};\
             {% endfor %}",
        )
        .expect("render connection provenance template");
    let generated: Vec<(&str, &str)> = spans
        .split(';')
        .filter(|entry| !entry.is_empty())
        .map(|entry| {
            let (kind, span) = entry.split_once('@').expect("kind@span");
            let (start, end) = span.split_once(':').expect("start:end");
            let (start, end) = (
                start.parse::<usize>().unwrap(),
                end.parse::<usize>().unwrap(),
            );
            let line_start = PHYSICAL_CONNECT_SOURCE[..start]
                .rfind('\n')
                .map_or(0, |i| i + 1);
            let line_end = PHYSICAL_CONNECT_SOURCE[end..]
                .find('\n')
                .map_or(PHYSICAL_CONNECT_SOURCE.len(), |i| end + i);
            (kind, PHYSICAL_CONNECT_SOURCE[line_start..line_end].trim())
        })
        .collect();
    assert_eq!(generated.len(), 4, "{spans}");
    for (kind, line) in &generated {
        assert!(
            line.starts_with("connect("),
            "{kind} points at `{line}`, not at a connect"
        );
    }
    // one flow balance and one potential equality per connect
    let mut lines: Vec<&str> = generated.iter().map(|(_, line)| *line).collect();
    lines.sort_unstable();
    lines.dedup();
    assert_eq!(lines.len(), 2, "{spans}");
}
