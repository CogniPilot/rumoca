//! MLS 3.7 §7.3: "A redeclare construct in a modifier replaces the declaration
//! of a local class or component with another declaration." A redeclaration is
//! a full component clause, so a value it writes (`redeclare R2 r = R2(a = 7)`,
//! `redeclare parameter Real p = 5`) is part of the new declaration, on a
//! component and in an extends clause alike.
//!
//! The controls are redeclarations without a value, and redeclarations above a
//! level that modifies the component. By §7.3.2 that level's modifier joins the
//! constraining type and is merged into the new declaration, so it stays.
//! OpenModelica (development build a96aa1a) gives a different value for six
//! of them: B05, B06, B08 and C10 5 (here 3), B12 1 (here 5), B16 15 (here
//! 9); for those six the text decides. Every value row and the other
//! controls agree with it.

use rumoca::Compiler;
use rumoca_core::{Expression, Literal, VarName};
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package Mods
  type Gain = Real(min = 0, max = 100);
  record R1 parameter Real a = 1; parameter Real b = 2; end R1;
  record R2 extends R1; parameter Real c = 3; end R2;
  model Leaf parameter Real k = 1; parameter Real m = 2; end Leaf;
  model Leaf2 extends Leaf(k = 5); parameter Real n = 3; end Leaf2;
  model Holder replaceable Leaf c; end Holder;
  model ArrHolder replaceable Leaf c[3]; end ArrHolder;
  model RecHolder replaceable parameter R1 r; end RecHolder;
  model ParHolder replaceable parameter Real p = 1; end ParHolder;
  model BH replaceable parameter Boolean b = false; replaceable parameter Integer i = 1; end BH;
  model Mid extends Holder(c(k = 3)); end Mid;
  model ParMid extends ParHolder; end ParMid;
  model CRH replaceable parameter R1 r constrainedby R1(a = 3); end CRH;
  model Outer RecHolder h; end Outer;
  model ArrRec replaceable parameter R1 r[2]; end ArrRec;
  model ParMid2 extends ParHolder(redeclare parameter Real p = 5); end ParMid2;
  model ParUser ParHolder h(redeclare parameter Real p = 5); end ParUser;
  model RecMid2 extends RecHolder(redeclare R2 r = R2(a = 7)); end RecMid2;
  model GainMid extends ParHolder(redeclare parameter Gain p = 5); end GainMid;
  model GainUser ParHolder h(redeclare parameter Gain p = 5); end GainUser;
  model FinP extends ParHolder(redeclare final parameter Real p = 5); end FinP;
  model FinUser ParHolder h(redeclare final parameter Real p = 5); end FinUser;
  model RM extends RecHolder(r(a = 5)); end RM;
  model AM extends ArrHolder(c(each k = 3)); end AM;
  model FinMid extends Holder(final c(k = 3)); end FinMid;
  package Values
    model A09 "record value" RecHolder h(redeclare R2 r = R2(a = 7)); Real out = h.r.a; end A09;
    model A12 "parameter value" ParHolder h(redeclare parameter Real p = 5); Real out = h.p; end A12;
    model A13 "derived type" ParHolder h(redeclare parameter Gain p = 5); Real out = h.p; end A13;
    model A14 "attribute beside the value"
      ParHolder h(redeclare parameter Real p(start = 2) = 5); Real out = h.p;
    end A14;
    model A15 "parameter value, extends clause"
      extends ParHolder(redeclare parameter Real p = 5); Real out = p;
    end A15;
    model A21 "parameter value, extends clause of an inherited base"
      extends ParMid(redeclare parameter Real p = 5); Real out = p;
    end A21;
    model P1 "value over a constraining-clause modifier"
      CRH h(redeclare R2 r = R2(a = 7)); Real out = h.r.a;
    end P1;
    model N1 "value, one level down" Outer o(h(redeclare R2 r = R2(a = 7))); Real out = o.h.r.a; end N1;
    model A22 "value of a redeclared array"
      ArrRec h(redeclare R2 r[2] = {R2(a = 7), R2(a = 8)}); Real out = h.r[1].a + 10 * h.r[2].a;
    end A22;
    model A23 "value of a redeclared array, extends clause"
      extends ArrRec(redeclare R2 r[2] = {R2(a = 7), R2(a = 8)}); Real out = r[1].a + 10 * r[2].a;
    end A23;
    model A24 "final beside the value, extends clause"
      extends ParHolder(redeclare final parameter Real p = 5); Real out = p;
    end A24;
    model A25 "final beside the value" ParHolder h(redeclare final parameter Real p = 5); Real out = h.p; end A25;
    model A20 "record value, extends clause"
      extends RecHolder(redeclare R2 r = R2(a = 7)); Real out = r.a;
    end A20;
    model J01 "Boolean value" BH h(redeclare parameter Boolean b = true); Real out = if h.b then 1 else 0; end J01;
    model J02 "Integer value" BH h(redeclare parameter Integer i = 7); Real out = h.i; end J02;
    model J05 "value from the enclosing scope"
      parameter Real q = 4; ParHolder h(redeclare parameter Real p = q); Real out = h.p;
    end J05;
  end Values;
  package Controls
    model F01 "element form" extends ParHolder; redeclare parameter Real p = 5; Real out = p; end F01;
    model A10 "modifier on a redeclared record" RecHolder h(redeclare R2 r(a = 7)); Real out = h.r.a; end A10;
    model P2 "constraining-clause modifier, no value" CRH h(redeclare R2 r); Real out = h.r.a; end P2;
    model B05 "redeclared above a modifying level" extends Mid(redeclare Leaf2 c); Real out = c.k; end B05;
    model B06 "the same with a modifier" extends Mid(redeclare Leaf2 c(m = 6)); Real out = c.k; end B06;
    model B08 "as a component" Mid m(redeclare Leaf2 c); Real out = m.c.k; end B08;
    model B12 "a record" RM m(redeclare R2 r); Real out = m.r.a; end B12;
    model B16 "an array with each"
      extends AM(redeclare Leaf2 c); Real out = c[1].k + c[2].k + c[3].k;
    end B16;
    model C10 "the middle modifier is final" extends FinMid(redeclare Leaf2 c); Real out = c.k; end C10;
  end Controls;
  package Precedence
    model V1 "outer value over a redeclaration's value, extends" extends ParMid2(p = 9); Real out = p; end V1;
    model V2 "the same on a component" ParMid2 m(p = 9); Real out = m.p; end V2;
    model V3 "the same one level down" ParUser u(h(p = 9)); Real out = u.h.p; end V3;
    model V4 "no outer value: the redeclaration's stays" ParMid2 m; Real out = m.p; end V4;
    model V5 "attribute above the redeclaration's value" extends ParMid2(p(start = 2)); Real out = p; end V5;
    model V6 "outer record value over the redeclaration's" extends RecMid2(r = R2(a = 9)); Real out = r.a; end V6;
    model V7 "a second redeclaration with a value over the first"
      extends ParMid2(redeclare parameter Real p = 8); Real out = p;
    end V7;
    model V8 "attribute above a redeclared type, extends" extends GainMid(p(start = 2)); Real out = p; end V8;
    model V10 "the redeclared type, nothing above" GainUser u; Real out = u.h.p; end V10;
    model V11 "a value above the redeclared type" GainUser u(h(p = 9)); Real out = u.h.p; end V11;
    model F1 "a value over a final redeclaration, extends" extends FinP(p = 9); Real out = p; end F1;
    model F2 "the same one level down" FinUser u(h(p = 9)); Real out = u.h.p; end F2;
    model F3 "the same on a component" FinP m(p = 9); Real out = m.p; end F3;
  end Precedence;
  package Replaceable "`redeclare replaceable` is the same redeclaration, kept replaceable"
    model Lo parameter Real y = 1; end Lo;
    model Hi extends Lo(y = 5); end Hi;
    model ClsHolder replaceable model M = Lo; M m; end ClsHolder;
    model G10 "`replaceable` without `redeclare`, a class, extends clause"
      extends ClsHolder(replaceable model M = Hi); Real out = m.y;
    end G10;
    model G11 "the same, a modifier of a component"
      ClsHolder h(replaceable model M = Hi); Real out = h.m.y;
    end G11;
    model G1 "derived type with a value" ParHolder h(redeclare replaceable parameter Gain p = 5); Real out = h.p; end G1;
    model G2 "the same, extends clause"
      extends ParHolder(redeclare replaceable parameter Gain p = 5); Real out = p;
    end G2;
    model G3 "record value, a member only the new type has"
      RecHolder h(redeclare replaceable R2 r = R2(a = 7)); Real out = h.r.a + 10 * h.r.c;
    end G3;
    model G4 "the same, extends clause"
      extends RecHolder(redeclare replaceable R2 r = R2(a = 7)); Real out = r.a + 10 * r.c;
    end G4;
    model G5 "control: a modifier instead of a value"
      RecHolder h(redeclare replaceable R2 r(a = 7)); Real out = h.r.a + 10 * h.r.c;
    end G5;
    model G7 "`replaceable` without `redeclare`, derived type with a value"
      ParHolder h(replaceable parameter Gain p = 5); Real out = h.p;
    end G7;
    model G8 "the same, extends clause" extends ParHolder(replaceable parameter Gain p = 5); Real out = p; end G8;
    model G9 "a modifier and a value together"
      RecHolder h(redeclare replaceable R2 r(a = 7) = R2(b = 5)); Real out = h.r.b + 10 * h.r.c;
    end G9;
  end Replaceable;
  package Bare "a class redeclaration without modifiers, over an earlier one to the same class"
    model Res parameter Real R = 1; end Res;
    model Thermo extends Res; parameter Real T0 = 20; end Thermo;
    model ThermoB extends Res; parameter Real T0 = 20; end ThermoB;
    model Circ replaceable model NR = Res; NR r; end Circ;
    model Circ2 extends Circ(redeclare replaceable model NR = Thermo(T0 = 300)); end Circ2;
    model L0 "control: the earlier redeclaration itself" extends Circ2; Real out = r.T0; end L0;
    model L1 "the same class again, without modifiers"
      extends Circ2(redeclare replaceable model NR = Thermo); Real out = r.T0;
    end L1;
    model L2 "the same class with a modifier of its own"
      extends Circ2(redeclare replaceable model NR = Thermo(R = 5)); Real out = r.T0 + 10 * r.R;
    end L2;
    model L3 "another class" extends Circ2(redeclare replaceable model NR = ThermoB); Real out = r.T0; end L3;
    model L4 "the same class, on an instance" Circ2 c(redeclare model NR = Thermo); Real out = c.r.T0; end L4;
    model Mid "another class over Circ2" extends Circ2(redeclare replaceable model NR = ThermoB(T0 = 7)); end Mid;
    model L5 "the same class as two levels down, without modifiers"
      extends Mid(redeclare replaceable model NR = Thermo); Real out = r.T0;
    end L5;
    model L6 "empty parentheses" extends Circ2(redeclare replaceable model NR = Thermo()); Real out = r.T0; end L6;
    model L7 "a value on an instance over L1's bare redeclaration"
      L1 c(redeclare model NR = Thermo(T0 = 50)); Real out = c.r.T0;
    end L7;
  end Bare;
end Mods;
"#;

/// The value of `out` at the end of a simulation of `model`, or what stopped it.
fn out_at_end(model: &str) -> Result<f64, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "Mods.mo")
        .map_err(|error| format!("does not compile: {error:?}"))?;
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..SimOptions::default()
        },
    )
    .map_err(|error| format!("does not simulate: {error:?}"))?;
    let column = result
        .names
        .iter()
        .position(|name| name == "out")
        .ok_or_else(|| format!("records no out: {:?}", result.names))?;
    let (time, value) = result
        .times
        .iter()
        .zip(&result.data[column])
        .next_back()
        .ok_or("has no samples")?;
    if (*time - 1.0).abs() >= 1e-12 {
        return Err(format!("ends at time {time}, not 1"));
    }
    Ok(*value)
}

/// Every row whose model does not end with `out` at the expected value, each
/// with what it gave instead, so one failing row does not hide the others.
/// Each row's outcome is also printed, one `row` line per model.
fn wrong_values(rows: &[(&str, f64)]) -> Vec<String> {
    rows.iter()
        .filter_map(|&(model, expected)| {
            let outcome = match out_at_end(model) {
                Ok(value) if (value - expected).abs() <= 1e-9 => None,
                Ok(value) => Some(format!("{model}: out = {value}, expected {expected}")),
                Err(reason) => Some(format!("{model}: {reason}, expected {expected}")),
            };
            println!(
                "row {}",
                outcome
                    .as_deref()
                    .unwrap_or(&format!("{model}: as expected"))
            );
            outcome
        })
        .collect()
}

#[test]
fn a_value_written_on_a_redeclared_component_is_its_binding() {
    let wrong = wrong_values(&[
        ("Mods.Values.A09", 7.0),
        ("Mods.Values.A12", 5.0),
        ("Mods.Values.A13", 5.0),
        ("Mods.Values.A14", 5.0),
        ("Mods.Values.A15", 5.0),
        ("Mods.Values.A20", 7.0),
        ("Mods.Values.A21", 5.0),
        ("Mods.Values.P1", 7.0),
        ("Mods.Values.N1", 7.0),
        ("Mods.Values.A22", 87.0),
        ("Mods.Values.A23", 87.0),
        ("Mods.Values.A24", 5.0),
        ("Mods.Values.A25", 5.0),
        ("Mods.Values.J01", 1.0),
        ("Mods.Values.J02", 7.0),
        ("Mods.Values.J05", 4.0),
    ]);
    assert!(wrong.is_empty(), "the redeclaration's value: {wrong:?}");
}

#[test]
fn a_redeclaration_without_a_value_keeps_the_modifiers_that_reach_it() {
    let wrong = wrong_values(&[
        ("Mods.Controls.F01", 5.0),
        ("Mods.Controls.A10", 7.0),
        ("Mods.Controls.P2", 3.0),
        ("Mods.Controls.B05", 3.0),
        ("Mods.Controls.B06", 3.0),
        ("Mods.Controls.B08", 3.0),
        ("Mods.Controls.B12", 5.0),
        ("Mods.Controls.B16", 9.0),
        ("Mods.Controls.C10", 3.0),
    ]);
    assert!(
        wrong.is_empty(),
        "modifiers reaching the redeclaration: {wrong:?}"
    );
}

#[test]
fn a_value_written_above_a_redeclaration_s_value_wins() {
    let wrong = wrong_values(&[
        ("Mods.Precedence.V1", 9.0),
        ("Mods.Precedence.V2", 9.0),
        ("Mods.Precedence.V3", 9.0),
        ("Mods.Precedence.V4", 5.0),
        ("Mods.Precedence.V5", 5.0),
        ("Mods.Precedence.V6", 9.0),
        ("Mods.Precedence.V7", 8.0),
        ("Mods.Precedence.V8", 5.0),
        ("Mods.Precedence.V10", 5.0),
        ("Mods.Precedence.V11", 9.0),
    ]);
    assert!(
        wrong.is_empty(),
        "an outer modifier over the redeclaration's value: {wrong:?}"
    );
}

#[test]
fn a_final_redeclaration_s_value_is_final() {
    let compiled = Compiler::new()
        .model("Mods.Values.A24")
        .compile_str(SOURCE, "Mods.mo")
        .unwrap_or_else(|error| panic!("A24 compiles: {error:?}"));
    assert_eq!(
        compiled.flat.variable_final_flags.get(&VarName::new("p")),
        Some(&true),
        "`redeclare final parameter Real p = 5` declares a final p"
    );
}

/// A literal number of a flat attribute, if it is one.
fn number(attribute: Option<&Expression>) -> Option<f64> {
    match attribute? {
        Expression::Literal {
            value: Literal::Real(value),
            ..
        } => Some(*value),
        Expression::Literal {
            value: Literal::Integer(value),
            ..
        } => i32::try_from(*value).ok().map(f64::from),
        _ => None,
    }
}

#[test]
fn an_attribute_written_above_a_redeclared_type_keeps_the_type() {
    // MLS 3.7 §7.3: the redeclaration gives `p` the type Gain, so Gain's
    // `min = 0, max = 100` hold, also under a modifier written above it.
    let rows = [
        ("Mods.Precedence.V8", "p", Some(2.0)),
        ("Mods.Precedence.V10", "u.h.p", None),
        ("Mods.Precedence.V11", "u.h.p", None),
    ];
    let wrong: Vec<String> = rows
        .iter()
        .filter_map(|&(model, name, start)| {
            let compiled = Compiler::new()
                .model(model)
                .compile_str(SOURCE, "Mods.mo")
                .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
            let variable = &compiled.flat.variables[&VarName::new(name)];
            let found = (
                number(variable.min.as_ref()),
                number(variable.max.as_ref()),
                start.and(number(variable.start.as_ref())),
            );
            (found != (Some(0.0), Some(100.0), start))
                .then(|| format!("{model}: (min, max, start) = {found:?}"))
        })
        .collect();
    assert!(wrong.is_empty(), "{wrong:?}");
}

#[test]
fn a_value_written_over_a_final_redeclaration_is_refused() {
    // MLS 3.7 §7.2.6: `redeclare final parameter Real p = 5` makes `p`
    // final, so a modification of it is refused on every path.
    for model in [
        "Mods.Precedence.F1",
        "Mods.Precedence.F2",
        "Mods.Precedence.F3",
    ] {
        let Err(error) = Compiler::new().model(model).compile_str(SOURCE, "Mods.mo") else {
            panic!("{model}: a value over the final p is refused");
        };
        let debug = format!("{error:?}");
        assert!(debug.contains("EI028"), "{model}: {debug}");
    }
}

#[test]
fn a_replaceable_redeclaration_keeps_its_new_type_and_value() {
    // MLS 3.7 §7.3: `redeclare replaceable` is a redeclaration whose new
    // declaration stays replaceable, so its type and value are the new
    // declaration's exactly as without `replaceable`.
    let wrong = wrong_values(&[
        ("Mods.Replaceable.G1", 5.0),
        ("Mods.Replaceable.G2", 5.0),
        ("Mods.Replaceable.G3", 37.0),
        ("Mods.Replaceable.G4", 37.0),
        ("Mods.Replaceable.G5", 37.0),
        ("Mods.Replaceable.G7", 5.0),
        ("Mods.Replaceable.G8", 5.0),
        ("Mods.Replaceable.G9", 35.0),
        ("Mods.Replaceable.G10", 5.0),
        ("Mods.Replaceable.G11", 5.0),
    ]);
    assert!(wrong.is_empty(), "the replaceable redeclaration: {wrong:?}");
    for (model, name) in [
        ("Mods.Replaceable.G1", "h.p"),
        ("Mods.Replaceable.G2", "p"),
        ("Mods.Replaceable.G7", "h.p"),
        ("Mods.Replaceable.G8", "p"),
    ] {
        let compiled = Compiler::new()
            .model(model)
            .compile_str(SOURCE, "Mods.mo")
            .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
        let variable = &compiled.flat.variables[&VarName::new(name)];
        assert_eq!(
            (number(variable.min.as_ref()), number(variable.max.as_ref())),
            (Some(0.0), Some(100.0)),
            "{model}: {name} has the type Gain"
        );
    }
}

#[test]
fn an_attribute_cannot_be_redeclared_replaceable() {
    // The parser refuses it, so it gets a source of its own.
    let source = "model P replaceable parameter Real p = 1; end P;\n\
                  model G6 P h(p(redeclare replaceable Real start = 1)); end G6;\n";
    let Err(error) = Compiler::new().model("G6").compile_str(source, "G6.mo") else {
        panic!("G6: `redeclare replaceable Real start` is refused");
    };
    let debug = format!("{error:?}");
    assert!(
        debug.contains("attributes of basic types may not be redeclared"),
        "G6: {debug}"
    );
}

#[test]
fn a_redeclaration_without_modifiers_drops_an_earlier_redeclarations() {
    // MLS 3.7 §7.3: a redeclaration replaces the declaration it redeclares,
    // so Circ2's `Thermo(T0 = 300)` does not reach a later redeclaration
    // of the same class, whether it writes modifiers of its own or none.
    let wrong = wrong_values(&[
        ("Mods.Bare.L0", 300.0),
        ("Mods.Bare.L1", 20.0),
        ("Mods.Bare.L2", 70.0),
        ("Mods.Bare.L3", 20.0),
        ("Mods.Bare.L4", 20.0),
        ("Mods.Bare.L5", 20.0),
        ("Mods.Bare.L6", 20.0),
        ("Mods.Bare.L7", 50.0),
    ]);
    assert!(wrong.is_empty(), "the later redeclaration: {wrong:?}");
}
