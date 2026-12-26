//! A modifier value is found in the context in which the modifier occurs
//! (MLS 3.7 §7.2, SPEC_0022 INST-001).
//!
//! `tank(s = s)` binds the component's `s` to the enclosing `s`. Translation
//! time evaluation that selects the component's `if s then` branch must read
//! the enclosing value, not the component's own declaration default: the
//! `Modelica.Fluid` AST_BatchPlant tanks pass `stiffCharacteristicForEmptyPort`
//! down this way.

use rumoca::{CompilationResult, Compiler, CompilerError};
use rumoca_core::{Expression, Literal, VarName};
use rumoca_sim::{SimOptions, SimulationSession, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package SameName
  model Tank
    parameter Boolean s = false annotation(Evaluate = true);
    parameter Real k = 1;
    parameter Integer n = 0;
    Real y[n];
    Real z[n];
    Real w;
  equation
    for i in 1:n loop
      if s then
        z[i] = 1 + (if y[i] > 0 then 0 else 10);
        y[i] = time;
      else
        y[i] = 2;
        z[i] = 0;
      end if;
    end for;
    w = k;
  end Tank;
  model Test
    parameter Boolean s = true;
    parameter Real k = 3;
    parameter Integer n = 2;
    Tank tank(s = s, k = k, n = n);
  end Test;
end SameName;
"#;

#[test]
fn a_same_named_modifier_value_is_read_from_the_enclosing_scope() {
    let compiled = Compiler::new()
        .model("SameName.Test")
        .compile_str(SOURCE, "SameName.mo")
        .unwrap_or_else(|error| panic!("SameName.Test compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("SameName.Test simulates: {error}"));
    let last = |name: &str| {
        let index = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{name} is recorded"));
        *result.data[index].last().expect("samples")
    };
    // The enclosing `s = true` selects the first branch for both elements.
    for element in 1..=2 {
        assert!((last(&format!("tank.y[{element}]")) - 1.0).abs() < 1e-9);
        assert!((last(&format!("tank.z[{element}]")) - 1.0).abs() < 1e-9);
    }
    assert!((last("tank.w") - 3.0).abs() < 1e-12);
}

const EXTENDS_REDECLARE: &str = r#"
package ExtendsRedeclare
  model Part
    parameter Real k = 1;
    input Real u = 0;
    Real y = k * u;
  end Part;
  model Host
    replaceable model P = Part;
    P p;
  end Host;
  model Forward
    extends Host(redeclare model P = Part(k = 3, u = drive));
    input Real drive = 2;
  end Forward;
  model Test
    Forward a(drive = 5);
    Forward b;
  end Test;
end ExtendsRedeclare;
"#;

/// MLS §7.3: `extends Host(redeclare model P = Part(k = 3, u = drive))` is
/// written in `Forward`, so `drive` is the `drive` of each `Forward` instance.
#[test]
fn an_extends_redeclare_modifier_is_read_in_the_inheriting_instance() {
    let compiled = Compiler::new()
        .model("ExtendsRedeclare.Test")
        .compile_str(EXTENDS_REDECLARE, "ExtendsRedeclare.mo")
        .unwrap_or_else(|error| panic!("ExtendsRedeclare.Test compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("ExtendsRedeclare.Test simulates: {error}"));
    let last = |name: &str| {
        let index = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{name} is recorded"));
        *result.data[index].last().expect("samples")
    };
    assert!((last("a.p.y") - 15.0).abs() < 1e-12);
    assert!((last("b.p.y") - 6.0).abs() < 1e-12);
}

fn compile_redeclaration(source: &str) -> Result<CompilationResult, CompilerError> {
    Compiler::new()
        .model("Redecl")
        .compile_str(source, "Redecl.mo")
}

fn assert_redeclared_output(compiled: &CompilationResult, expected: f64) {
    let mut simulation = SimulationSession::new(&compiled.dae, SimOptions::default())
        .expect("initialize the redeclared model");
    simulation
        .advance_to(0.1)
        .expect("advance the redeclared model");
    let value = simulation
        .get("viaMod.m.y")
        .expect("read the selected value")
        .expect("the selected value is visible");
    assert_eq!(value.to_bits(), expected.to_bits());
}

fn assert_redeclared_start(compiled: &CompilationResult) {
    let start = &compiled.flat.variables[&VarName::new("viaMod.m.a")].start;
    match start {
        Some(Expression::Literal {
            value: Literal::Integer(3),
            ..
        }) => {}
        Some(Expression::Literal {
            value: Literal::Real(value),
            ..
        }) => {
            assert_eq!(value.to_bits(), 3.0_f64.to_bits());
        }
        other => panic!("expected to preserve start = 3, got {other:?}"),
    }
}

#[test]
fn a_redeclare_final_attribute_survives_a_separate_outer_value_binding() {
    let compiled = compile_redeclaration(include_str!(
        "../fixtures/redeclare_modifiers/FinalAttributeDisjoint.mo"
    ))
    .expect("a value binding may coexist with an inherited final attribute");
    assert_redeclared_output(&compiled, 6.0);
    assert_redeclared_start(&compiled);
}

fn assert_final_redeclare_error(source: &str, path: &str) {
    let Err(error) = compile_redeclaration(source) else {
        panic!("cannot change a final element");
    };
    let CompilerError::CompileDiagnosticsError { failures, .. } = error else {
        panic!("expected the instantiation diagnostic, got {error:?}");
    };
    let target = format!("`{path}`");
    assert!(
        failures.iter().any(|failure| {
            failure.error_code.as_deref() == Some("EI028") && failure.error.contains(&target)
        }),
        "{failures:?}"
    );
}

#[test]
fn an_outer_start_modifier_cannot_change_a_redeclare_final_attribute() {
    assert_final_redeclare_error(
        include_str!("../fixtures/redeclare_modifiers/FinalAttributeConflict.mo"),
        "a.start",
    );
}

#[test]
fn an_unbound_final_modifier_still_prevents_overriding_the_member() {
    assert_final_redeclare_error(
        include_str!("../fixtures/redeclare_modifiers/FinalBareMember.mo"),
        "a",
    );
}

#[test]
fn a_single_redeclare_modifier_can_set_both_the_binding_and_an_attribute() {
    let compiled = compile_redeclaration(include_str!(
        "../fixtures/redeclare_modifiers/CombinedNestedAndBinding.mo"
    ))
    .expect("compile the combined binding and attribute modification");
    assert_redeclared_output(&compiled, 4.0);
    assert_redeclared_start(&compiled);
}

#[test]
fn an_outer_whole_record_binding_supersedes_redeclare_field_defaults() {
    let compiled = compile_redeclaration(include_str!(
        "../fixtures/redeclare_modifiers/OuterRecordBinding.mo"
    ))
    .expect("compile the record-valued parameter");
    assert_redeclared_output(&compiled, 6.0);
}

#[test]
fn distinct_redeclare_aliases_with_the_same_name_keep_their_own_bindings() {
    let compiled = compile_redeclaration(include_str!(
        "../fixtures/redeclare_modifiers/SameNamedClassSelections.mo"
    ))
    .expect("compile distinct alias selections");
    assert_redeclared_output(&compiled, 6.0);
}

#[test]
fn a_bare_final_target_cannot_capture_an_enclosing_binding() {
    for source in [
        include_str!("../fixtures/redeclare_modifiers/OrdinaryBareFinalScope.mo"),
        include_str!("../fixtures/redeclare_modifiers/OrdinaryNoFinalScope.mo"),
        include_str!("../fixtures/redeclare_modifiers/InheritedBareFinalScope.mo"),
    ] {
        let compiled = compile_redeclaration(source).expect("compile the ordinary nested scope");
        let mut simulation = SimulationSession::new(&compiled.dae, SimOptions::default())
            .expect("initialize the ordinary nested scope");
        simulation.advance_to(0.1).expect("advance the model");
        for name in ["plain.y", "viaShort.m.y", "viaMod.m.y"] {
            let value = simulation
                .get(name)
                .expect("read the symbol")
                .expect("the symbol is visible");
            assert_eq!(value.to_bits(), 1.0_f64.to_bits(), "{name}");
        }
    }
}

#[test]
fn an_outer_modifier_cannot_change_an_ordinary_bare_final_target() {
    assert_final_redeclare_error(
        include_str!("../fixtures/redeclare_modifiers/OrdinaryBareFinalOverride.mo"),
        "m.a",
    );
}

#[test]
fn a_nested_class_is_forwarded_only_by_a_redeclaration() {
    for (source, expected) in [
        (
            include_str!("../fixtures/redeclare_modifiers/BareFinalNestedClass.mo"),
            1.0,
        ),
        (
            include_str!("../fixtures/redeclare_modifiers/NoModifierNestedClass.mo"),
            1.0,
        ),
        (
            include_str!("../fixtures/redeclare_modifiers/ForwardedNestedClass.mo"),
            6.0,
        ),
        (
            include_str!("../fixtures/redeclare_modifiers/ConstrainedBySelectedOuterAlias.mo"),
            6.0,
        ),
        (
            include_str!("../fixtures/redeclare_modifiers/ConstrainedByBareFinalOuterAlias.mo"),
            1.0,
        ),
    ] {
        let compiled = compile_redeclaration(source).expect("compile the nested class selection");
        assert_redeclared_output(&compiled, expected);
    }
}

const ATTRIBUTE_SCOPE: &str = r#"
model AttributeScope
  connector Port
    flow Real m_flow;
    Real p;
  end Port;
  model TwoPort
    parameter Boolean allowFlowReversal = true;
    Port a(m_flow(min = if allowFlowReversal then -1e60 else 0));
  equation
    a.p = 1;
  end TwoPort;
  TwoPort v(allowFlowReversal = false);
end AttributeScope;
"#;

/// An attribute modifier is also read where it is written: `a(m_flow(min =
/// if allowFlowReversal ...))` in `TwoPort` names the two-port's parameter,
/// so the reference carries the two-port's class occurrence (or the
/// parameter's own occurrence), never the port's class, from which the name
/// does not resolve (MLS 3.7 §7.2; the `Modelica.Fluid` valves' one-way
/// ports).
#[test]
fn an_attribute_modifier_reference_is_scoped_where_it_is_written() {
    let compiled = Compiler::new()
        .model("AttributeScope")
        .compile_str(ATTRIBUTE_SCOPE, "AttributeScope.mo")
        .unwrap_or_else(|error| panic!("AttributeScope compiles: {error:?}"));
    let flat = &compiled.flat;
    let allow = &flat.variables[&VarName::new("v.allowFlowReversal")];
    let declaring = flat.instance_relations[&allow.instance_id]
        .owner
        .expect("the parameter has a declaring class occurrence");
    let flow = &flat.variables[&VarName::new("v.a.m_flow")];
    let Some(Expression::If { branches, .. }) = flow.min.as_ref() else {
        panic!("min is the written if-expression: {:?}", flow.min);
    };
    let Expression::VarRef { name, .. } = &branches[0].0 else {
        panic!(
            "the condition is the parameter reference: {:?}",
            branches[0].0
        );
    };
    assert_eq!(name.as_str(), "v.allowFlowReversal");
    let port_class = flat.instance_relations[&flow.instance_id]
        .owner
        .expect("the port variable has its class occurrence");
    let identity = name.instance_id().expect("the reference is stamped");
    assert!(
        identity == declaring || identity == allow.instance_id,
        "the reference names the two-port's parameter: {identity:?}"
    );
    assert_ne!(identity, port_class, "not the port's own class scope");
}

const SHORT_CLASS_ENCLOSING_READ: &str =
    include_str!("../fixtures/short_class_modifiers/ShortClassEnclosingRead.mo");

fn compile_short_class_model(model: &str) -> CompilationResult {
    Compiler::new()
        .model(model)
        .compile_str(SHORT_CLASS_ENCLOSING_READ, "ShortClassEnclosingRead.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
}

/// A short class definition introduces no lexical scope for its modifiers
/// (MLS 3.7 §4.6): in `model Q = Part(u = v); Q q;` the value `v` is the
/// enclosing model's `v`, so `q.u` follows it. Reading it inside `q` named
/// `q.v`, which does not exist, and flattened without a diagnostic. The same
/// held for an enclosing parameter whose value is only known at
/// initialization.
#[test]
fn a_short_class_modifier_is_read_in_the_enclosing_class() {
    for (model, name, expected) in [
        ("S.D", "q.u", 0.25),
        ("S.F", "q.y", 3.0),
        ("S.G", "q.u", 0.5),
        ("S.W", "d.q.u", 0.25),
        ("S.H", "q.u", 0.25),
        ("S.R", "l.y", 3.0),
        ("S.Y", "q[2].u", 0.25),
        ("S.O", "q.y", 2.0),
    ] {
        let compiled = compile_short_class_model(model);
        let mut simulation = SimulationSession::new(&compiled.dae, SimOptions::default())
            .unwrap_or_else(|error| panic!("{model} initializes: {error}"));
        simulation
            .advance_to(0.25)
            .unwrap_or_else(|error| panic!("{model} advances: {error}"));
        let value = simulation
            .get(name)
            .unwrap_or_else(|error| panic!("{model}: read {name}: {error}"))
            .unwrap_or_else(|| panic!("{model}: {name} is a variable"));
        assert!(
            (value - expected).abs() < 1e-9,
            "{model}: {name} = {value}, expected {expected}"
        );
    }
}

/// A constant or a literal-valued parameter the modifier reads folds to its
/// enclosing value, for a short class and for a nested long class alike.
#[test]
fn a_folded_short_class_modifier_takes_the_enclosing_value() {
    for (model, name, expected) in [
        ("S.A", "i.k", 2.0_f64),
        ("S.B", "q.k", 5.0),
        ("S.C", "q.k", 2.0),
        ("S.E", "q.k", 7.0),
    ] {
        let compiled = compile_short_class_model(model);
        let value = bound_value(&compiled, model, name);
        assert_eq!(
            value.to_bits(),
            expected.to_bits(),
            "{model}: {name} = {value}"
        );
    }
}

/// The value `name` binds, following a binding that names another variable
/// (an enclosing parameter or constant) to that variable's own value.
fn bound_value(compiled: &CompilationResult, model: &str, name: &str) -> f64 {
    let variable = compiled
        .flat
        .variables
        .get(&VarName::new(name))
        .unwrap_or_else(|| panic!("{model}: {name} is declared"));
    match variable.binding.as_ref() {
        Some(Expression::Literal {
            value: Literal::Real(value),
            ..
        }) => *value,
        Some(Expression::Literal {
            value: Literal::Integer(value),
            ..
        }) => *value as f64,
        Some(Expression::VarRef { name: bound, .. }) => {
            bound_value(compiled, model, bound.as_str())
        }
        other => panic!("{model}: {name} binds a value: {other:?}"),
    }
}

const SHORT_CLASS_OUTSIDE_ITS_MODEL: &str =
    include_str!("../fixtures/short_class_modifiers/ShortClassOutsideItsModel.mo");

fn compile_outside(model: &str) -> Result<CompilationResult, CompilerError> {
    Compiler::new().model(model).compile_str(
        SHORT_CLASS_OUTSIDE_ITS_MODEL,
        "ShortClassOutsideItsModel.mo",
    )
}

/// A short class's modifiers name elements of the class that defines it
/// (MLS 3.7 §4.6). They are read on the declaration only when the component
/// is instantiated in that class or a class extending it, where the two are
/// the same instance (K3, J3, and J4, whose short class is replaceable). A
/// constant reads the same anywhere, a package's (K4) or a model's (K5). Used anywhere else, a modifier that reads an element of the
/// defining model has no instance to read it in, so it is refused at the
/// modifier instead of binding to a same-named element of the component or
/// its new surroundings (K1, K2, J1, J2: silent wrong values before).
#[test]
fn a_short_class_used_outside_its_model_refuses_a_read_of_that_model() {
    let k3 = compile_outside("K.K3").unwrap_or_else(|error| panic!("K.K3 compiles: {error:?}"));
    let mut simulation = SimulationSession::new(&k3.dae, SimOptions::default())
        .unwrap_or_else(|error| panic!("K.K3 initializes: {error}"));
    simulation.advance_to(0.25).expect("K.K3 advances");
    let u = simulation
        .get("q.u")
        .expect("read q.u")
        .expect("q.u is a variable");
    assert!((u - 0.25).abs() < 1e-9, "K.K3: q.u = {u}, expected 0.25");
    for (model, name, expected) in [
        ("K.K4", "q.k", 6.0_f64),
        ("J.J3", "d.u", 5.0),
        ("J.J4", "q.u", 5.0),
        ("K.K5", "q.k", 4.0),
    ] {
        let compiled =
            compile_outside(model).unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
        let value = bound_value(&compiled, model, name);
        assert_eq!(
            value.to_bits(),
            expected.to_bits(),
            "{model}: {name} = {value}"
        );
    }
    for model in ["K.K1", "K.K2", "J.J1", "J.J2"] {
        let error = match compile_outside(model) {
            Ok(_) => panic!("{model} must be refused, not flattened"),
            Err(error) => format!("{error:?}"),
        };
        assert!(
            error.contains("of the model it is defined in"),
            "{model}: refused for its short class's read: {error}"
        );
    }
}

const EXTENDS_UNKNOWN_ELEMENT: &str = r#"
model Redecl
  model Base
    parameter Real k = 1;
    Real x;
  equation
    x = k;
  end Base;
  model Derived
    extends Base(roach = 2);
  end Derived;
  Derived d;
end Redecl;
"#;

const EXTENDS_KNOWN_ELEMENTS: &str = r#"
model Redecl
  type Length
    extends Real(unit = "m", nominal = 2);
  end Length;
  record Gains
    Real p = 1;
  end Gains;
  model Root
    parameter Real k = 1;
  end Root;
  model Base
    extends Root;
    parameter Gains g;
    Length x;
  equation
    x = k*g.p;
  end Base;
  model Derived
    extends Base(k = 3, g(p = 2), x(start = 1));
  end Derived;
  Derived d;
end Redecl;
"#;

#[test]
fn an_extends_modification_of_an_unknown_element_is_refused_by_name() {
    let Err(error) = compile_redeclaration(EXTENDS_UNKNOWN_ELEMENT) else {
        panic!("roach is not an element of Base");
    };
    let CompilerError::CompileDiagnosticsError { failures, .. } = error else {
        panic!("expected the instantiation diagnostic, got {error:?}");
    };
    assert!(
        failures.iter().any(|failure| {
            failure.error_code.as_deref() == Some("EI002") && failure.error.contains("`roach")
        }),
        "{failures:?}"
    );
}

#[test]
fn extends_modifications_of_inherited_components_and_attributes_stay_legal() {
    let compiled = compile_redeclaration(EXTENDS_KNOWN_ELEMENTS)
        .expect("k (inherited), g(p) (nested) and the Real attributes are elements");
    let mut simulation = SimulationSession::new(&compiled.dae, SimOptions::default())
        .expect("initialize the extended model");
    simulation
        .advance_to(0.1)
        .expect("advance the extended model");
    let value = simulation
        .get("d.x")
        .expect("read d.x")
        .expect("d.x is visible");
    assert_eq!(value.to_bits(), 6.0_f64.to_bits());
}

#[test]
fn nested_extends_preserves_other_bindings_across_redeclaration() {
    let compiled = compile_redeclaration(
        r#"
model Motor
  input Real command;
  input Real pump;
  output Real speed = command;
end Motor;
model Idle
end Idle;
model Powered
  extends Idle;
  Motor plant(command = 0, pump = 0);
end Powered;
partial model Placement
  replaceable model System = Idle;
  System system;
end Placement;
partial model Helm
  extends Placement(system(plant(command = command)));
  input Real command = 0;
  output Real velocity = system.plant.speed;
end Helm;
model Redecl
  extends Helm(redeclare model System = Powered, system(plant(pump = pump)));
  input Real pump = 0;
end Redecl;
"#,
    )
    .expect("compile the modified system");
    let mut session = SimulationSession::new(&compiled.dae, SimOptions::default()).unwrap();
    session
        .set_inputs(&[("command", 1.0), ("pump", 0.6)])
        .unwrap();
    session.advance_to(0.1).unwrap();
    assert_eq!(session.get("velocity").unwrap(), Some(1.0));
    assert_eq!(session.get("system.plant.pump").unwrap(), Some(0.6));
}

const NESTED_BINDINGS: &str = r#"
model Motor
  Real speed = 0;
  Real pump = 0;
end Motor;
model Boat
  Motor motor;
end Boat;
model Scene
  Boat boat;
end Scene;
model Helm
  extends Scene(boat(motor(final speed = 2, pump = 3)));
end Helm;
model Redecl
  extends Helm(boat(motor(pump = 4)));
  output Real total = boat.motor.speed + boat.motor.pump;
end Redecl;
"#;

#[test]
fn nested_extends_overrides_only_the_selected_non_final_member() {
    let compiled = compile_redeclaration(NESTED_BINDINGS).unwrap();
    let mut session = SimulationSession::new(&compiled.dae, SimOptions::default()).unwrap();
    session.advance_to(0.1).unwrap();
    assert_eq!(session.get("total").unwrap(), Some(6.0));
}

#[test]
fn nested_extends_rejects_overriding_a_final_member() {
    let source = NESTED_BINDINGS.replace("pump = 4", "speed = 4");
    let Err(CompilerError::CompileDiagnosticsError { failures, .. }) =
        compile_redeclaration(&source)
    else {
        panic!("changing a final member must fail during instantiation");
    };
    assert!(
        failures.iter().any(|row| row.error.contains("final")),
        "{failures:?}"
    );
}
