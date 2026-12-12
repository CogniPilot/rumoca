//! A replaceable short class `replaceable model Load = Resistor(R = R)` reads
//! its modifier where it is written (MLS 3.7 §4.6): used as declared, `R` is
//! the enclosing model's. A redeclaration replaces the class and, with it,
//! those modifiers (§7.3): the replacement keeps only its own.

use rumoca::{CompilationResult, Compiler};
use rumoca_sim::{SimOptions, SimulationSession};

const SOURCE: &str = r#"
package P
  partial model TwoPin
    Real v;
  end TwoPin;
  model Resistor
    extends TwoPin;
    parameter Real R = 1;
  equation
    v = R * time;
  end Resistor;
  model Capacitor
    extends TwoPin;
    parameter Real C = 3;
  equation
    v = C * time;
  end Capacitor;
  model Circuit
    parameter Real R = 2;
    replaceable model Load = Resistor(R = R) constrainedby TwoPin;
    Load load;
  end Circuit;
  model AsDeclared
    Circuit c;
  end AsDeclared;
  model EnclosingValueModified
    Circuit c(R = 7);
  end EnclosingValueModified;
  model RedeclaredWithItsOwnR
    Circuit c(redeclare model Load = Resistor(R = 5));
  end RedeclaredWithItsOwnR;
  model RedeclaredToADefaultResistor
    Circuit c(redeclare model Load = Resistor);
  end RedeclaredToADefaultResistor;
  model RedeclaredWithoutR
    Circuit c(redeclare model Load = Capacitor);
  end RedeclaredWithoutR;
  model Outer
    Circuit c;
  end Outer;
  model NestedRedeclare
    Outer o(c(redeclare model Load = Resistor(R = 5)));
  end NestedRedeclare;
  model NestedAsDeclared
    Outer o(c(R = 7));
  end NestedAsDeclared;
  model ExtendsRedeclare
    extends Circuit(redeclare model Load = Resistor(R = 5));
  end ExtendsRedeclare;
  model ExtendsAsDeclared
    extends Circuit(R = 7);
  end ExtendsAsDeclared;
  model ComponentCircuit
    parameter Real R = 2;
    replaceable model Load = Resistor(R = R) constrainedby TwoPin;
    replaceable Load load constrainedby TwoPin;
  end ComponentCircuit;
  model ComponentRedeclare
    ComponentCircuit c(redeclare Capacitor load);
  end ComponentRedeclare;
  model ComponentRedeclareResistor
    ComponentCircuit c(redeclare Resistor load);
  end ComponentRedeclareResistor;
end P;
"#;

fn compile(model: &str) -> CompilationResult {
    Compiler::new()
        .model(model)
        .compile_str(SOURCE, "P.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
}

fn load_v_at_one(model: &str) -> f64 {
    value_at_one(model, "c.load.v")
}

fn value_at_one(model: &str, name: &str) -> f64 {
    let compiled = compile(model);
    let mut simulation = SimulationSession::new(&compiled.dae, SimOptions::default())
        .unwrap_or_else(|error| panic!("{model} initializes: {error}"));
    simulation.advance_to(1.0).expect("advances");
    simulation
        .get(name)
        .unwrap_or_else(|error| panic!("{model}: read {name}: {error}"))
        .unwrap_or_else(|| panic!("{model}: {name} is a variable"))
}

/// Used as declared, `R = R` reads the circuit's R (2, or 7 when the circuit
/// is modified), never `load.R` itself.
#[test]
fn a_replaceable_short_class_used_as_declared_reads_its_enclosing_model() {
    for (model, expected) in [("P.AsDeclared", 2.0), ("P.EnclosingValueModified", 7.0)] {
        let v = load_v_at_one(model);
        assert!(
            (v - expected).abs() < 1e-9,
            "{model}: c.load.v(1) = {v}, expected {expected}"
        );
    }
}

/// A redeclaration replaces the short class's `R = R` along with the class:
/// its own `R = 5` holds, a bare `Resistor` takes its default 1, and a
/// `Capacitor` has no R to receive one.
#[test]
fn a_redeclaration_replaces_the_short_class_modifiers() {
    for (model, expected) in [
        ("P.RedeclaredWithItsOwnR", 5.0),
        ("P.RedeclaredToADefaultResistor", 1.0),
        ("P.RedeclaredWithoutR", 3.0),
    ] {
        let v = load_v_at_one(model);
        assert!(
            (v - expected).abs() < 1e-9,
            "{model}: c.load.v(1) = {v}, expected {expected}"
        );
    }
    let capacitor = compile("P.RedeclaredWithoutR");
    assert!(
        !capacitor
            .flat
            .variables
            .keys()
            .any(|name| name.as_str() == "c.load.R"),
        "a Capacitor load carries no R"
    );
}

/// Through an extends clause the redeclaration reaches the declaration and
/// replaces the short class's modifiers; used as declared, one level down or
/// inherited, the modified enclosing R holds. A redeclaration written one
/// level up (`o(c(redeclare model Load = ...))`) reaches the declaration and
/// replaces the short class's modifiers the same way.
#[test]
fn a_nested_or_inherited_redeclaration_replaces_the_short_class_modifiers() {
    let mut wrong = Vec::new();
    for (model, name, expected) in [
        ("P.NestedRedeclare", "o.c.load.v", 5.0),
        ("P.NestedAsDeclared", "o.c.load.v", 7.0),
        ("P.ExtendsRedeclare", "load.v", 5.0),
        ("P.ExtendsAsDeclared", "load.v", 7.0),
    ] {
        let v = value_at_one(model, name);
        if (v - expected).abs() >= 1e-9 {
            wrong.push(format!("{model}: {name}(1) = {v}, expected {expected}"));
        }
    }
    assert!(wrong.is_empty(), "{wrong:#?}");
}

/// A component redeclaration (`redeclare Capacitor load`) replaces the
/// declaration, so the short class modifiers its old type carried go with it:
/// a Capacitor gets no R, and a plain Resistor keeps its own default.
#[test]
fn a_component_redeclaration_drops_the_short_class_modifiers() {
    for (model, expected) in [
        ("P.ComponentRedeclare", 3.0),
        ("P.ComponentRedeclareResistor", 1.0),
    ] {
        let v = load_v_at_one(model);
        assert!(
            (v - expected).abs() < 1e-9,
            "{model}: c.load.v(1) = {v}, expected {expected}"
        );
    }
}
