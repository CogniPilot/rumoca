//! A parameter whose binding reads a String is evaluated at translation
//! (MLS 3.7 §3.5, §12.9; SPEC_0022 ALG-015).
//!
//! The runtime owns no String storage, so a comparison of a String parameter
//! has no value at simulation time: `parameter Boolean b = names[2] == w`
//! with `parameter String w` can only be decided where `w` is known. The
//! binding of such a parameter is evaluated at translation, as a String
//! parameter's own binding already is.

use rumoca::Compiler;
use rumoca_sim::{SimExecutionPolicy, SimOptions, simulate_dae, simulate_dae_with_diagnostics};

const PACKAGE: &str = r#"
package Lib
  type Compare = enumeration(Less, Equal, Greater);
  pure function compare
    input String string1;
    input String string2;
    input Boolean caseSensitive = true;
    output Compare result;
  external "C" result = ModelicaStrings_compare(string1, string2, caseSensitive);
  end compare;
  function isEqual
    input String string1;
    input String string2;
    input Boolean caseSensitive = true;
    output Boolean identical;
  algorithm
    identical := compare(string1, string2, caseSensitive) == Compare.Equal;
  end isEqual;
  model BuiltIn
    parameter String wanted = "CO2";
    parameter String other = "H2O";
    constant String names[2] = {"N2", "CO2"};
    parameter Boolean hit = names[2] == wanted;
    parameter Boolean miss = names[2] == other;
    Real n(start = 0, fixed = true);
  equation
    der(n) = (if hit then 1 else 0) + (if miss then 10 else 0);
  end BuiltIn;
  model Mixed
    parameter Real voltage = 400;
    parameter String primary = "D";
    parameter String secondary = "y";
    final parameter Real line = voltage/(if primary == "D" then 1 else 3);
    final parameter Real phase = line*(if secondary <> "d" then 2 else 1);
    Real y = phase;
  end Mixed;
  model Called
    parameter String wanted = "CO2";
    constant String names[3] = {"N2", "CO2", "H2O"};
    parameter Boolean second = isEqual(names[2], wanted);
    parameter Boolean third = isEqual(names[3], wanted);
    Real n(start = 0, fixed = true);
  equation
    der(n) = (if second then 1 else 0) + (if third then 10 else 0);
  end Called;
  model Checked
    parameter Boolean onFile = false;
    parameter String table = "NoName";
    parameter Boolean named = false;
    Real n(start = 0, fixed = true);
  initial equation
    assert(not onFile or table <> "NoName" or named, "no table at the start");
  equation
    der(n) = 1;
    assert(not onFile or table <> "NoName" or named, "no table name given");
  end Checked;
  model Unnamed
    extends Checked(onFile = true);
  end Unnamed;
  model Named
    extends Checked(onFile = true, table = "speed");
  end Named;
  model InBranch
    parameter Boolean onFile = false;
    parameter String table = "NoName";
    final parameter Boolean csv = if onFile then 1 + 3 == 6 else false;
    Real n(start = 0, fixed = true);
  equation
    der(n) = 1;
    if onFile then
      assert(table <> "NoName" or csv, "no table name given");
    else
      assert(n < 10, "n is too large");
    end if;
  end InBranch;
  model UnnamedInBranch
    extends InBranch(onFile = true);
  end UnnamedInBranch;
  model Forwarded
    parameter String given = "speed";
    parameter String unread = "";
    extends Checked(table = given);
  end Forwarded;
  model UnnamedLater
    parameter String table = "NoName";
    Real n(start = 0, fixed = true);
  equation
    der(n) = 1;
    assert(n < 0.5 or table <> "NoName", "no table name given");
  end UnnamedLater;
  record Source
    String name;
    Real factor;
  end Source;
  function source
    input String text;
    input Real scale;
    output Source made;
  algorithm
    made.name := text;
    made.factor := 2*scale;
  end source;
  model FromRecord
    parameter Source made = source("speed", 3);
    parameter Boolean onFile = true;
    Real n(start = 0, fixed = true);
  equation
    der(n) = made.factor;
    assert(not onFile or made.name <> "NoName", "no table name given");
  end FromRecord;
  model UnnamedFromRecord
    extends FromRecord(made = source("NoName", 3));
  end UnnamedFromRecord;
end Lib;
"#;

/// The value of `variable` at the end of a one-second simulation of `model`.
fn last(model: &str, variable: &str) -> f64 {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(PACKAGE, "Lib.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"));
    let column = result
        .names
        .iter()
        .position(|name| name == variable)
        .unwrap_or_else(|| panic!("{model} records {variable}"));
    let value = result.data[column]
        .last()
        .copied()
        .expect("the trace has samples");
    (value * 1e6).round() / 1e6
}

#[test]
fn a_parameter_bound_to_a_string_equality_is_decided_at_translation() {
    assert_eq!(last("Lib.BuiltIn", "n"), 1.0, "hit is true, miss is false");
}

#[test]
fn a_parameter_bound_to_a_string_function_of_a_parameter_is_decided_at_translation() {
    assert_eq!(
        last("Lib.Called", "n"),
        1.0,
        "second is true, third is false"
    );
}

/// A parameter folded because its binding reads a String is fixed at
/// translation, so it is not published as tunable: setting it at run time
/// would change nothing.
#[test]
fn a_parameter_decided_by_a_string_is_not_tunable() {
    let compiled = Compiler::new()
        .model("Lib.BuiltIn")
        .compile_str(PACKAGE, "Lib.mo")
        .unwrap_or_else(|error| panic!("Lib.BuiltIn compiles: {error:?}"));
    let tunable = |name: &str| {
        compiled.dae.inspect(|view| {
            view.variables()
                .find(|(_, variable)| variable.name().as_str() == name)
                .map(|(_, variable)| variable.is_tunable())
                .unwrap_or_else(|| panic!("{name} is a DAE variable"))
        })
    };
    assert!(!tunable("hit"), "hit is decided at translation");
    assert!(!tunable("miss"), "miss is decided at translation");
}

#[test]
fn a_fixed_string_condition_leaves_the_numeric_dependency_tunable() {
    let compiled = Compiler::new()
        .model("Lib.Mixed")
        .compile_str(PACKAGE, "Lib.mo")
        .expect("mixed string and numeric binding compiles");
    for (overrides, expected) in [
        (vec![], 800.0),
        (vec![("voltage".to_owned(), 240.0)], 480.0),
    ] {
        let result = simulate_dae(
            &compiled.dae,
            &SimOptions {
                t_end: 0.01,
                param_overrides: overrides,
                ..SimOptions::default()
            },
        )
        .expect("the numeric parameter can still be changed");
        let column = result.names.iter().position(|name| name == "y").unwrap();
        assert!(result.data[column].iter().all(|&value| value == expected));
    }
}

#[test]
fn each_array_element_keeps_its_fixed_label_and_runtime_assertion_guard() {
    for section in ["equation", "initial equation"] {
        let source = format!(
            r#"
model Guard
  parameter Boolean enabled=false;
  parameter String label="unset";
  parameter Boolean allowEmpty=false;
  Real y=time;
{section}
  if enabled then
    assert(label <> "unset" or allowEmpty, "missing input " + label);
  else
    assert(time>=-1, "negative time");
  end if;
end Guard;
model Pair
  Guard inputs[2,1](enabled=[true;false], label=["selected";"unset"]);
end Pair;
"#
        );
        let compiled = Compiler::new()
            .model("Pair")
            .compile_str(&source, "Guard.mo")
            .unwrap();
        for execution_policy in [
            SimExecutionPolicy::Interpreter,
            SimExecutionPolicy::NativeRequired,
        ] {
            let run = |param_overrides| {
                simulate_dae_with_diagnostics(
                    &compiled.dae,
                    &SimOptions {
                        param_overrides,
                        execution_policy,
                        t_end: 0.25,
                        dt: Some(0.125),
                        ..SimOptions::default()
                    },
                )
            };
            run(vec![]).expect("the only active assertion reads the configured label");
            let enabled = ("inputs[2,1].enabled".into(), 1.);
            let error = run(vec![enabled.clone()]).unwrap_err();
            assert!(
                error.to_string().contains("missing input unset"),
                "{section} {execution_policy:?}: {error}"
            );
            run(vec![enabled, ("inputs[2,1].allowEmpty".into(), 1.)]).expect("active override");
        }
    }
}

/// An assertion reads a String parameter like any other relation does, also
/// beside a guard that stays a run-time value (MLS §8.3.7).
#[test]
fn an_assertion_compares_a_string_parameter_at_translation() {
    assert_eq!(last("Lib.Checked", "n"), 1.0, "the check is guarded off");
    assert_eq!(last("Lib.Named", "n"), 1.0, "the table has a name");
    // The form of the standard library's table blocks.
    assert_eq!(last("Lib.InBranch", "n"), 1.0, "the branch is not taken");
}

/// A text can also come from a function that returns a record. Its fields
/// share one call (MLS §7.2.3): the name is compared at translation, and the
/// number beside it still drives the simulation.
#[test]
fn an_assertion_compares_a_text_from_a_record_function() {
    assert_eq!(last("Lib.FromRecord", "n"), 6.0, "the table has a name");
}

/// The comparison is decided with the text the model declares, so the text
/// is fixed with it, and so is the parameter it comes from. The guard beside
/// it is not.
#[test]
fn a_string_an_assertion_compares_is_not_tunable() {
    let compiled = Compiler::new()
        .model("Lib.Forwarded")
        .compile_str(PACKAGE, "Lib.mo")
        .unwrap_or_else(|error| panic!("Lib.Forwarded compiles: {error:?}"));
    let tunable = |name: &str| {
        compiled.dae.inspect(|view| {
            view.variables()
                .find(|(_, variable)| variable.name().as_str() == name)
                .map(|(_, variable)| variable.is_tunable())
                .unwrap_or_else(|| panic!("{name} is a DAE variable"))
        })
    };
    assert!(!tunable("table"), "the comparison reads table");
    assert!(!tunable("given"), "table is bound to given");
    assert!(tunable("onFile"), "the guard stays a run-time value");
    assert!(tunable("unread"), "no comparison reads this text");
}

/// Deciding the comparison doesn't decide the check: one that is violated
/// still stops the simulation with its own message.
#[test]
fn a_violated_string_assertion_still_reports_its_message() {
    for (model, message) in [
        ("Lib.Unnamed", "no table"),
        ("Lib.UnnamedLater", "no table name given"),
        ("Lib.UnnamedInBranch", "no table name given"),
        ("Lib.UnnamedFromRecord", "no table name given"),
    ] {
        let report = match Compiler::new().model(model).compile_str(PACKAGE, "Lib.mo") {
            Err(error) => format!("{error:?}"),
            Ok(compiled) => {
                let options = SimOptions {
                    t_end: 1.0,
                    ..SimOptions::default()
                };
                match simulate_dae(&compiled.dae, &options) {
                    Err(error) => format!("{error:?}"),
                    Ok(_) => panic!("{model} violates its assertion"),
                }
            }
        };
        assert!(report.contains(message), "{model}: {report}");
    }
}
