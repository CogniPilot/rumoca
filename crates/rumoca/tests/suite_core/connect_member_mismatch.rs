//! MLS §9.3: "In a connect-equation the two connectors must have the same
//! named component elements with the same dimensions; recursively down to the
//! primitive components". A member without a counterpart used to be dropped,
//! leaving both sides unconnected in a model that still balanced and ran.

use std::path::PathBuf;

use rumoca::Compiler;

fn msl_root() -> Option<PathBuf> {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../target/msl/ModelicaStandardLibrary-4.1.0");
    root.is_dir().then_some(root)
}

/// The refusal's text: code, both connectors and the unmatched members.
fn refusal(source: &str, model: &str, root: Option<&PathBuf>) -> String {
    let mut compiler = Compiler::new().model(model);
    if let Some(root) = root {
        compiler = compiler.source_root(root.to_string_lossy().as_ref());
    }
    match compiler.compile_str(source, &format!("{model}.mo")) {
        Ok(_) => panic!("{model} must be refused"),
        Err(error) => format!("{error:?}"),
    }
}

const ELECTRICAL: &str = r#"
connector Pin
  Real v;
  flow Real i;
end Pin;
model Resistor
  Pin p;
  Pin n;
equation
  p.v - n.v = 10 * p.i;
  p.i + n.i = 0;
end Resistor;
model Ground
  Pin p;
equation
  p.v = 0;
end Ground;
"#;

#[test]
fn a_pin_connected_to_a_heat_port_names_every_unmatched_member() {
    let source = format!(
        "{ELECTRICAL}{}",
        r#"
connector HeatPort
  Real T;
  flow Real Q_flow;
end HeatPort;
model HeatCapacitor
  HeatPort port;
  Real T(start = 300, fixed = true);
equation
  port.T = T;
  der(T) = port.Q_flow;
end HeatCapacitor;
model Mismatch
  Resistor r;
  Ground g;
  HeatCapacitor c;
equation
  connect(r.n, g.p);
  connect(r.p, c.port);
end Mismatch;
"#
    );
    let refusal = refusal(&source, "Mismatch", None);
    assert!(refusal.contains("EF002"), "{refusal}");
    assert!(
        refusal.contains("r.p (no counterpart for v, i)")
            && refusal.contains("c.port (no counterpart for T, Q_flow)"),
        "both connectors and their unmatched members are named: {refusal}"
    );
}

#[test]
fn a_primitive_connector_connected_to_a_pin_is_refused() {
    let source = format!(
        "{ELECTRICAL}{}",
        r#"
connector RealOutput = output Real;
model Constant
  RealOutput y;
equation
  y = 1;
end Constant;
model PinToReal
  Resistor r;
  Ground g;
  Constant k;
equation
  connect(r.n, g.p);
  connect(k.y, r.p);
end PinToReal;
"#
    );
    let refusal = refusal(&source, "PinToReal", None);
    assert!(
        refusal.contains("EF002") && refusal.contains("k.y and r.p"),
        "{refusal}"
    );
}

#[test]
fn a_member_only_one_connector_declares_is_refused() {
    let source = format!(
        "{ELECTRICAL}{}",
        r#"
connector WidePin
  Real v;
  flow Real i;
  Real w;
  flow Real j;
end WidePin;
model Wide
  WidePin q;
equation
  q.w = q.v;
  q.j = 0;
end Wide;
model Partial
  Ground g;
  Wide t;
equation
  connect(g.p, t.q);
end Partial;
"#
    );
    let refusal = refusal(&source, "Partial", None);
    assert!(
        refusal.contains("EF002") && refusal.contains("t.q (no counterpart for w, j)"),
        "{refusal}"
    );
}

#[test]
fn msl_connectors_of_different_domains_are_refused() {
    let Some(root) = msl_root() else {
        eprintln!("skipping: the MSL is not available");
        return;
    };
    let cases = [
        (
            "ResistorToHeat",
            "Modelica.Electrical.Analog.Basic.Resistor a(R = 1);
             Modelica.Thermal.HeatTransfer.Components.HeatCapacitor b(C = 1);",
            "connect(a.p, b.port);",
        ),
        (
            "ConstantToPin",
            "Modelica.Blocks.Sources.Constant a(k = 1);
             Modelica.Electrical.Analog.Basic.Resistor b(R = 1);",
            "connect(a.y, b.p);",
        ),
        (
            "InertiaToMass",
            "Modelica.Mechanics.Rotational.Components.Inertia a(J = 1);
             Modelica.Mechanics.Translational.Components.Mass b(m = 1);",
            "connect(a.flange_b, b.flange_a);",
        ),
    ];
    for (model, components, connect) in cases {
        let source = format!("model {model}\n{components}\nequation\n{connect}\nend {model};\n");
        let refusal = refusal(&source, model, Some(&root));
        assert!(refusal.contains("EF002"), "{model}: {refusal}");
    }
}
