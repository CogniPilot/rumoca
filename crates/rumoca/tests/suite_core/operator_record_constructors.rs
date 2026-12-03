//! MLS 3.7 §14.3 operator-record constructors: a call `C(...)` of an operator
//! record that declares `'constructor'` is a call of the unique `'constructor'`
//! function it matches; the automatic record constructor exists only for a
//! record that declares none. Every expected value is OpenModelica's for the
//! same model.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const MAKE: &str = "function make
      import C;
      input Real x;
      input Real k = 3;
      output C r(a = 2*x, b = k*x);
    algorithm
    end make;";
const ONE: &str = "function one
      import C;
      input Real x;
      output C r(a = 2*x, b = 3*x);
    algorithm
    end one;";
const PAIR: &str = "function pair
      import C;
      input Real p;
      input Real q;
      output C r(a = 10*p, b = 10*q);
    algorithm
    end pair;";
const ALSO_PAIR: &str = "function alsoPair
      import C;
      input Real s;
      input Real t;
      output C r(a = s, b = t);
    algorithm
    end alsoPair;";

fn source(constructors: &[&str], rest: &str) -> String {
    format!(
        "operator record C
  Real a;
  Real b;
  encapsulated operator 'constructor'
    {}
  end 'constructor';
end C;
{rest}",
        constructors.join("\n    ")
    )
}

fn compile(source: &str) -> Result<rumoca::CompilationResult, String> {
    Compiler::new()
        .model("W")
        .compile_str(source, "W.mo")
        .map_err(|error| format!("{error:?}"))
}

#[track_caller]
fn assert_final(source: &str, name: &str, expected: f64) {
    let compiled = compile(source).expect("the model compiles");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.1,
            ..SimOptions::default()
        },
    )
    .expect("the model simulates");
    let column = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .expect("the result records the column");
    let actual = *result.data[column].last().expect("a sample");
    assert!(
        (actual - expected).abs() < 1e-9,
        "{name} = {actual}, expected {expected}"
    );
}

#[track_caller]
fn assert_refused(source: &str) {
    let Err(refusal) = compile(source) else {
        panic!("the call is refused");
    };
    assert!(
        refusal.contains("EF016") && refusal.contains("§14.3"),
        "{refusal}"
    );
}

#[test]
fn a_positional_call_calls_the_constructor_function_it_matches() {
    let model = "model W\n  C c = C(1, 2);\n  Real y = c.a;\n  Real z = c.b;\nend W;";
    assert_final(&source(&[ONE, PAIR], model), "y", 10.0);
    assert_final(&source(&[ONE, PAIR], model), "z", 20.0);
}

#[test]
fn a_constructor_default_fills_the_input_the_call_omits() {
    let model = "model W\n  C c = C(4);\n  Real y = c.b;\nend W;";
    assert_final(&source(&[MAKE], model), "y", 12.0);
}

#[test]
fn a_named_argument_names_the_constructor_function_input() {
    let both = "model W\n  C c = C(p = 1, q = 2);\n  Real y = c.a;\nend W;";
    assert_final(&source(&[ONE, PAIR], both), "y", 10.0);
    let mixed = "model W\n  C c = C(1, k = 5);\n  Real y = c.b;\nend W;";
    assert_final(&source(&[MAKE], mixed), "y", 5.0);
}

#[test]
fn a_parameter_calls_the_constructor_function() {
    let model = "model W\n  parameter C c = C(1, 2);\n  Real y = c.a + time;\nend W;";
    assert_final(&source(&[ONE, PAIR], model), "y", 10.1);
}

#[test]
fn an_equation_calls_the_constructor_function() {
    let model = "model W\n  C c;\n  Real y = c.a;\nequation\n  c = C(3 + time);\nend W;";
    assert_final(&source(&[MAKE], model), "y", 6.2);
}

#[test]
fn a_function_body_calls_the_constructor_function() {
    let model = "function f
  input Real u;
  output Real v;
protected
  C c;
algorithm
  c := C(u, 2);
  v := c.a;
end f;
model W\n  Real y = f(1);\nend W;";
    assert_final(&source(&[PAIR], model), "y", 10.0);
}

#[test]
fn a_short_definition_has_its_bases_constructors() {
    let model = "operator record D = C;\nmodel W\n  D c = D(1, 2);\n  Real y = c.a;\nend W;";
    assert_final(&source(&[PAIR], model), "y", 10.0);
}

#[test]
fn a_call_no_constructor_function_matches_is_refused() {
    let fields = "model W\n  C c = C(a = 5, b = 6);\n  Real y = c.a;\nend W;";
    assert_refused(&source(&[MAKE], fields));
    let three = "model W\n  C c = C(1, 2, 3);\n  Real y = c.a;\nend W;";
    assert_refused(&source(&[MAKE], three));
}

#[test]
fn a_call_several_constructor_functions_match_is_refused() {
    let model = "model W\n  C c = C(1, 2);\n  Real y = c.a;\nend W;";
    assert_refused(&source(&[PAIR, ALSO_PAIR], model));
}

/// Positions operator resolution does not visit: refused there, not built
/// field by field.
#[test]
fn a_constructor_call_that_is_not_resolved_is_refused() {
    let event = "model W
  C c;
equation
  when time > 0.05 then
    c = C(1, 2);
  end when;
end W;";
    assert!(compile(&source(&[PAIR], event)).is_err());
    let local = "function f
  input Real u;
  output Real v;
protected
  C c = C(u, 2);
algorithm
  v := c.a;
end f;
model W\n  Real y = f(1);\nend W;";
    assert_refused(&source(&[PAIR], local));
}

/// A dimension needs the value before the call is resolved: refused, not read
/// as the fields the arguments would fill.
#[test]
fn a_dimension_read_from_a_constructor_call_is_refused() {
    let model = "model W
  parameter C c = C(0.1, 0.2);
  Real x[integer(c.a) + 1] = ones(integer(c.a) + 1);
  Real y = sum(x);
end W;";
    assert!(compile(&source(&[PAIR], model)).is_err());
}

#[test]
fn a_record_that_declares_no_constructor_keeps_the_automatic_one() {
    let model = "operator record N\n  Real a;\n  Real b;\nend N;\nmodel W\n  N c = N(1, 2);\n  Real y = c.b;\nend W;";
    assert_final(model, "y", 2.0);
}
