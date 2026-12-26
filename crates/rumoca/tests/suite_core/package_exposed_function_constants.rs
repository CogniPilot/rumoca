//! A function's constants take the values of the package that exposes it
//! (MLS 3.7 §7.3, SPEC_0040 FLAT-C02).
//!
//! `M` extends `PMix(names = {"a", "b"})` and redeclares its state record, so
//! `n = size(names, 1)` is two in `M` while the shared declaration defaults
//! to one. This is the shape of `Modelica.Media.Air.MoistAir`, whose
//! `substanceNames` sets the extent of every `ThermodynamicState.X`.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package PM
  constant String names[:] = {"unusable"};
  final constant Integer n = size(names, 1);
  constant String extra[:] = fill("", 0);
  replaceable record State
  end State;
  replaceable partial function f
    input State s;
    output Real y;
  end f;
end PM;
partial package PMix
  extends PM;
  redeclare replaceable record extends State
    Real p;
    Real T;
    Real X[n];
  end State;
end PMix;
package M
  extends PMix(names = {"a", "b"});
  redeclare record extends State
  end State;
  redeclare function extends f
  algorithm
    y := 2*s.T + s.X[n];
  end f;
end M;
model ExposedConstants
  package Medium = M(extra = {"c"});
  Medium.State s = Medium.State(p = 1, T = time, X = {0.25, 0.75});
  Real y = Medium.f(s);
end ExposedConstants;
"#;

#[test]
fn a_redeclared_record_and_function_use_the_exposing_package_constants() {
    let compiled = Compiler::new()
        .model("ExposedConstants")
        .compile_str(SOURCE, "ExposedConstants.mo")
        .unwrap_or_else(|error| panic!("ExposedConstants compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("ExposedConstants simulates");
    let y = result
        .names
        .iter()
        .position(|name| name == "y")
        .expect("y is recorded");
    for (sample, time) in result.times.iter().enumerate() {
        let expected = 2.0 * time + 0.75;
        let value = result.data[y][sample];
        assert!((value - expected).abs() < 1e-12, "y({time}) = {value}");
    }
}

/// A helper called without a prefix from functions of two packages reads
/// the value the exposing package gives its constant: packages that agree
/// share it, and packages that disagree each get their own (no package is
/// read through another). A single instance exposed through packages that
/// disagree is refused (EF034, `function_exposures` unit tests).
const SHARED_HELPER: &str = r#"
package Base
  constant Real k = 1;
  function h
    input Real x;
    output Real y;
  algorithm
    y := k*x;
  end h;
  function g
    input Real x;
    output Real y;
  algorithm
    y := h(x);
  end g;
end Base;
package A
  extends Base(k = 2);
end A;
package B
  extends Base(k = 2);
end B;
package C
  extends Base(k = 3);
end C;
model Agree
  Real ya = A.g(time);
  Real yb = B.g(time);
end Agree;
model Disagree
  Real ya = A.g(time);
  Real yc = C.g(time);
end Disagree;
"#;

#[test]
fn a_helper_shared_by_packages_that_agree_reads_their_value() {
    let compiled = Compiler::new()
        .model("Agree")
        .compile_str(SHARED_HELPER, "SharedHelper.mo")
        .unwrap_or_else(|error| panic!("Agree compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("Agree simulates");
    for name in ["ya", "yb"] {
        let column = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{name} is recorded"));
        let last = *result.data[column].last().expect("samples");
        assert!((last - 2.0).abs() < 1e-12, "{name}(1) = {last}");
    }
}

#[test]
fn packages_that_disagree_each_read_their_own_value() {
    let compiled = Compiler::new()
        .model("Disagree")
        .compile_str(SHARED_HELPER, "SharedHelper.mo")
        .unwrap_or_else(|error| panic!("Disagree compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("Disagree simulates");
    for (name, expected) in [("ya", 2.0), ("yc", 3.0)] {
        let column = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{name} is recorded"));
        let last = *result.data[column].last().expect("samples");
        assert!((last - expected).abs() < 1e-12, "{name}(1) = {last}");
    }
}

/// A model-level package constant whose binding reads other package
/// constants (`X_default = ref_X = fill(1/n, n)`, the shape of
/// `Modelica.Media.Interfaces.PartialMedium.X_default`) is evaluated in the
/// package that exposes it, and a record built by one function and read by
/// another keeps the extent that package gives its field.
const DEFAULTS_SOURCE: &str = r#"
package PM
  constant String names[:] = {"unusable"};
  final constant Integer n = size(names, 1);
  constant Real ref_X[n] = fill(1/n, n);
  constant Real X_default[n] = ref_X;
  constant String extra[:] = fill("", 0);
  replaceable record State
  end State;
  replaceable partial function setState
    input Real p;
    input Real X[:];
    output State state;
  end setState;
  replaceable partial function density
    input State state;
    output Real d;
  end density;
  replaceable function density_pX
    input Real p;
    input Real X[:];
    output Real d;
  algorithm
    d := density(setState(p, X));
  end density_pX;
end PM;
partial package PMix
  extends PM;
  redeclare replaceable record extends State
    Real p;
    Real X[n];
  end State;
end PMix;
package M
  extends PMix(names = {"a", "b"});
  redeclare record extends State
  end State;
  redeclare function extends setState
  algorithm
    state := State(p = p, X = X);
  end setState;
  redeclare function extends density
  algorithm
    d := state.p*sum(state.X) + state.X[2];
  end density;
end M;
model Exposed
  package Medium = M(extra = {"c"});
  parameter Real d0 = Medium.density_pX(2, Medium.X_default);
  Real d = Medium.density_pX(2 + time, Medium.X_default);
end Exposed;
"#;

#[test]
fn a_package_constant_and_record_field_take_the_exposing_package_extent() {
    let compiled = Compiler::new()
        .model("Exposed")
        .compile_str(DEFAULTS_SOURCE, "Exposed.mo")
        .unwrap_or_else(|error| panic!("Exposed compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("Exposed simulates");
    let column = |name: &str| {
        result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{name} is recorded"))
    };
    let d = column("d");
    for (sample, time) in result.times.iter().enumerate() {
        // X_default = {0.5, 0.5}: d = p*sum(X) + X[2] with p = 2 + time.
        let expected = 2.0 + time + 0.5;
        let value = result.data[d][sample];
        assert!((value - expected).abs() < 1e-12, "d({time}) = {value}");
    }
}

/// A function's signature extents take the value the package it is called
/// through gives the constant they read (MLS 3.7 §7.2 modifications of
/// extends, §7.3, §10.1): `M.f` of `package M extends PM(nS = 2)` returns
/// `y[2]`, directly, through a model-level alias, and through a component's
/// alias redeclared to the selected package. OpenModelica gives `w(1) = 4`
/// in every model and `v.z(1) = 2`.
const SHAPE_SOURCE: &str = r#"
package PMs
  constant Integer nS = 1;
  function f
    input Real x;
    output Real y[nS];
  algorithm
    y := fill(x, nS);
  end f;
end PMs;
package Ms
  extends PMs(nS = 2);
end Ms;
model Direct
  Real w = sum(Ms.f(2*time));
end Direct;
model ThroughAlias
  replaceable package Medium = Ms;
  Real w = sum(Medium.f(2*time));
end ThroughAlias;
model Vol
  replaceable package Medium = PMs;
  Real z = sum(Medium.f(time));
end Vol;
model ThroughComponent
  replaceable package Medium = Ms;
  Vol v(redeclare package Medium = Medium);
  Real w = sum(Medium.f(2*time));
end ThroughComponent;
"#;

#[test]
fn a_signature_extent_takes_the_calling_package_value() {
    for (model, expected) in [
        ("Direct", &[("w", 4.0)][..]),
        ("ThroughAlias", &[("w", 4.0)][..]),
        ("ThroughComponent", &[("w", 4.0), ("v.z", 2.0)][..]),
    ] {
        check_final_values(SHAPE_SOURCE, model, expected);
    }
}

fn check_final_values(source: &str, model: &str, expected: &[(&str, f64)]) {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, "Shapes.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error}"));
    for (name, value) in expected {
        let column = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{model}.{name} is recorded"));
        let last = *result.data[column].last().expect("samples");
        assert!((last - value).abs() < 1e-12, "{model}.{name}(1) = {last}");
    }
}

#[test]
fn unqualified_calls_in_inherited_equations_use_the_instance_type_package() {
    let source = r#"
    model MixedAlias
     partial package Base
      constant Real a;
      function f
       input Real x;
       output Real y;
      algorithm
       y := a*x;
      end f;
      model Props
       Real z;
      equation
       z = f(time);
      end Props;
     end Base;
     package A
      extends Base(a=2);
     end A;
     package B
      extends Base(a=3);
     end B;
     package One = A;
     package Two = B;
     One.Props left;
     Two.Props right;
    end MixedAlias;
    "#;
    check_final_values(source, "MixedAlias", &[("left.z", 2.0), ("right.z", 3.0)]);
}

#[test]
fn a_nested_helper_takes_the_extent_from_its_enclosing_package() {
    let source = r#"
    model NestedShapes
      partial package Base
        constant String names[:]={"x"};
        constant Integer n = size(names,1);
        constant Integer count=n;
      end Base;
      package Two
        extends Base(names={"a","b"});
        package Helpers
          function f
            input Real x[:];
            output Real y;
          protected
            Real z[count] = x;
          algorithm
            y := z[2];
          end f;
        end Helpers;
      end Two;
      package One
        extends Base(names={"c"});
        function g
          input Real x;
          output Real y;
        algorithm
          y := n*x;
        end g;
      end One;
      Real x=Two.Helpers.f({time,5});
      Real y=One.g(time);
    end NestedShapes;
    "#;
    check_final_values(source, "NestedShapes", &[("x", 5.0), ("y", 1.0)]);
}

const SIZED_STATES: &str = r"
model SizedStates
  partial package Base
    constant Integer n;
    record State
      Real X[n];
    end State;
    function setState
      input Real u;
      output State state;
    algorithm
      state.X := {i*u for i in 1:n};
    end setState;
  end Base;
  package A
    extends Base(n=2);
  end A;
  package B
    extends Base(n=3);
  end B;
  package One = A;
  package Two = B;
  One.State left;
  Two.State right;
equation
  left = One.setState(time);
  right = Two.setState(time);
end SizedStates;
";

#[test]
fn a_shared_record_declaration_keeps_both_package_instance_layouts() {
    check_final_values(
        SIZED_STATES,
        "SizedStates",
        &[("left.X[2]", 2.0), ("right.X[3]", 3.0)],
    );
}

#[test]
fn record_equations_reject_constructor_shapes_from_another_instance() {
    let source = SIZED_STATES.replace("Two.State right", "One.State right");
    let error = Compiler::new()
        .model("SizedStates")
        .compile_str(&source, "SizedStates.mo")
        .expect_err("right expects two elements and the function returns three");
    assert!(
        error
            .to_string()
            .contains("record field and constructor layouts disagree"),
        "{error}"
    );
}

/// The record instance's type is read by its bare name inside an inherited
/// model. Both the record and that model are redeclared in the extension.
#[test]
fn nested_redeclared_records_take_their_own_packages_start_values() {
    let source = r#"
model RedeclaredStart
  partial package Base
    constant String names[:]={"unknown"};
    final constant Integer n=size(names,1);
    constant Real defaults[n]=fill(1/n,n);
    replaceable record State
    end State;
    replaceable partial model Props
      State state;
    end Props;
  end Base;
  partial package Extended
    extends Base;
    redeclare record extends State
      Real X[n](start=defaults,each fixed=true);
    end State;
    redeclare model extends Props
    equation
      der(state.X)=zeros(n);
    end Props;
  end Extended;
  package A
    extends Extended(names={"a","b"},defaults={1,2});
  end A;
  package B
    extends Extended(names={"c","d","e"},defaults={4,5,6});
  end B;
  package One = A;
  package Two = B;
  One.Props left;
  Two.Props right;
end RedeclaredStart;
"#;
    check_final_values(
        source,
        "RedeclaredStart",
        &[
            ("left.state.X[1]", 1.0),
            ("left.state.X[2]", 2.0),
            ("right.state.X[1]", 4.0),
            ("right.state.X[3]", 6.0),
        ],
    );
}
