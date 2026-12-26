//! Members of package record constants (MLS §7.1, §7.3, §12.6).
//!
//! `Medium.data.R_s` reads the field `R_s` of the record constant `data` that
//! the package selected by `Medium` exposes; the field's declaration in the
//! record class has no value of its own, the record constant's binding gives it
//! one. The same holds for a member read inside a function of that package,
//! where `data` is exposed by the package the function is called through, and
//! for a record constant bound in an extends modification to another one
//! (`extends Base(data = Data.H2O)`, as `IdealGases.SingleGases.H2O` does).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

fn series<'a>(result: &'a SimResult, name: &str) -> &'a [f64] {
    let Some(index) = result.names.iter().position(|candidate| candidate == name) else {
        panic!("simulation result missing column {name}");
    };
    result.data[index].as_slice()
}

fn simulate(source: &str, model: &str) -> SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error}"))
}

const MEMBERS: &str = r#"
package Members
  record DataRecord
    Real R_s;
    Real cp;
  end DataRecord;
  package Data
    constant DataRecord H2O(R_s = 461.5, cp = 2000.0);
  end Data;
  partial package Base
    constant DataRecord data;
    function cv
      input Real T;
      output Real y;
    algorithm
      y := data.cp * T / 300 - data.R_s;
    end cv;
  end Base;
  package Med
    extends Base(data = Data.H2O);
  end Med;
  package Direct
    constant DataRecord data(R_s = 287.0, cp = 1000.0);
  end Direct;
  model Model
    package Medium = Med;
    Real T = 300 + time;
    Real direct = Direct.data.cp * T + Direct.data.R_s;
    Real exposed = Medium.data.R_s * T;
    Real called = Medium.cv(T);
  end Model;
end Members;
"#;

#[test]
fn record_constant_members_take_the_field_values_of_their_binding() {
    let result = simulate(MEMBERS, "Members.Model");
    let temperature = series(&result, "T");
    let direct = series(&result, "direct");
    let exposed = series(&result, "exposed");
    let called = series(&result, "called");
    for (index, t) in temperature.iter().enumerate() {
        let expected_direct = 1000.0 * t + 287.0;
        let expected_exposed = 461.5 * t;
        let expected_called = 2000.0 * t / 300.0 - 461.5;
        assert!((direct[index] - expected_direct).abs() < 1e-9 * expected_direct);
        assert!((exposed[index] - expected_exposed).abs() < 1e-9 * expected_exposed);
        assert!((called[index] - expected_called).abs() < 1e-9 * expected_called.abs());
    }
}

#[test]
fn an_array_of_record_aliases_projects_one_column_in_declaration_order() {
    let source = r#"
    model RecordValues
      record Coeff
        Real x;
      end Coeff;
      package Library
        constant Coeff a(x=3);
        constant Coeff b(x=7);
      end Library;
      partial package Base
        constant Coeff data[:];
        function f
          input Real u;
          output Real y;
        protected
          Real v[2] = data.x;
        algorithm
          y := u*v[1]+v[2];
        end f;
      end Base;
      package Source
        extends Base(data={Library.a,Library.b});
      end Source;
      Real z=Source.f(time);
    end RecordValues;
    "#;
    let result = simulate(source, "RecordValues");
    for (time, value) in result.times.iter().zip(series(&result, "z")) {
        assert!((value - (3.0 * time + 7.0)).abs() < 1e-10);
    }
}

/// A numerical parameter evaluation can pass a record containing text to
/// another function. The name occupies a field before the numeric coefficient.
#[test]
fn numeric_projections_of_named_records_keep_their_field_positions() {
    let source = r#"
model NamedCoefficients
  package Lib
    record Data
      String name;
      Real x;
    end Data;
    constant Data a(name="left", x=2);
    constant Data b(name="right", x=3);
    constant Data data[2]={a,b};
    function scale
      input Data arg;
      input Real z;
      output Real result;
    algorithm
      result := arg.x*z;
    end scale;
    function total
      input Real z;
      output Real result;
    algorithm
      result := sum(scale(data[i], z) for i in 1:2);
    end total;
  end Lib;
  parameter Real p=1;
  final parameter Real g=Lib.total(p);
  Real y(start=g, fixed=true);
equation
  der(y)=g;
end NamedCoefficients;
"#;
    let result = simulate(source, "NamedCoefficients");
    for (time, value) in result.times.iter().zip(series(&result, "y")) {
        assert!((value - 5.0 * (1.0 + time)).abs() < 1e-8);
    }
}

const CHECK_DATA: &str = r#"
model CheckData
  record Item
    Boolean ready;
    String label;
    Real factor;
  end Item;
  constant Item items[2]={Item(true,"left",2),Item(true,"right",3)};
  function f
    input Real x;
    output Real y[2];
  algorithm
    for i in 1:2 loop
      assert(items[i].ready, "missing " + items[i].label);
      y[i] := items[i].factor*x;
    end for;
  end f;
  Real y[2]=f(time);
end CheckData;
"#;

#[test]
fn an_assertion_can_use_the_same_boolean_field_at_every_loop_index() {
    let result = simulate(CHECK_DATA, "CheckData");
    for (name, factor) in [("y[1]", 2.0), ("y[2]", 3.0)] {
        for (time, y) in result.times.iter().zip(series(&result, name)) {
            assert!((y - factor * time).abs() < 1e-10);
        }
    }
}

#[test]
fn one_false_record_field_keeps_the_loop_assertion_active() {
    let source = CHECK_DATA
        .replace("Item(true,\"right\"", "Item(false,\"right\"")
        .replace("\"missing \" + items[i].label", "\"missing entry\"");
    let model = Compiler::new()
        .model("CheckData")
        .compile_str(&source, "CheckData.mo")
        .unwrap();
    let error = simulate_dae_with_diagnostics(&model.dae, &SimOptions::default()).unwrap_err();
    assert!(error.to_string().contains("missing entry"), "{error}");
}
