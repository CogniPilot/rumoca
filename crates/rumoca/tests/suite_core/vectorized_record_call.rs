//! A record-returning function with scalar formals called with array actuals
//! is applied element by element (MLS §12.4.6), so it denotes a vector of
//! records. MSL's quasi-static `VfController` writes
//! `y = Modelica.ComplexMath.fromPolar(fill(amplitude, m), orientation + …)`;
//! that call was typed as one Complex, so the equation was stated as two
//! field rows each three wide, and counted as two equations instead of six.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, eval_dae_at};

const MODEL: &str = r#"
package Vectorized
  operator record Cx
    Real re;
    Real im;
    encapsulated operator 'constructor'
      function fromReal
        import Vectorized.Cx;
        input Real re;
        input Real im = 0;
        output Cx result(re = re, im = im);
      algorithm
      end fromReal;
    end 'constructor';
    encapsulated operator '*'
      function multiply
        import Vectorized.Cx;
        input Cx a;
        input Cx b;
        output Cx result;
      algorithm
        result := Cx(a.re*b.re - a.im*b.im, a.re*b.im + a.im*b.re);
      end multiply;
    end '*';
  end Cx;
  function polar
    input Real len;
    input Real phi;
    output Cx c;
  algorithm
    c := Cx(len*cos(phi), len*sin(phi));
  end polar;
  function twice
    input Real x[:];
    output Real y[size(x, 1)];
  algorithm
    y := 2*x;
  end twice;
  model BothVectors
    Cx y[3];
  equation
    y = polar(fill(2, 3), {0, time, 1});
  end BothVectors;
  model ScalarBesideVector "the scalar actual is passed to every element"
    Cx y[3];
  equation
    y = polar(2, {0, time, 1});
  end ScalarBesideVector;
  model OperatorOfVector "a record operator applied to a vectorized call"
    Cx u = Cx(0, 1);
    Cx y[3];
  equation
    y = u*polar(fill(1, 3), {0, time, 1});
  end OperatorOfVector;
  model ParameterLength
    parameter Integer m = 3;
    Cx y[m];
  equation
    y = polar(fill(2, m), {0, time, 1});
  end ParameterLength;
  model UnknownLength "no actual's length resolves at translation"
    Cx y[3];
  equation
    y = polar(twice({1, 1, 1}), twice({0, time, 1}));
  end UnknownLength;
  model ScalarProductActual "vector * vector is the scalar product (MLS §10.6.4)"
    Cx y[3];
  equation
    y = polar(fill(2, 3), {0, time, 1}*{1, 1, 1});
  end ScalarProductActual;
  model UnknownBesideVector "an actual of unknown shape beside a vector one"
    Cx y[3];
  equation
    y = polar(fill(2, 3), if time > 1 then {0, 0, 1} else {1, 1, 1});
  end UnknownBesideVector;
  model MatrixActual "a two-dimensional actual for a scalar formal"
    parameter Real lens[3, 1] = {{2}, {2}, {2}};
    Cx y[3];
  equation
    y = polar(lens, {0, time, 1});
  end MatrixActual;
end Vectorized;
"#;

fn values(model: &str) -> Vec<(String, f64)> {
    let compiled = Compiler::new()
        .model(&format!("Vectorized.{model}"))
        .compile_str(MODEL, "Vectorized.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .unwrap_or_else(|error| panic!("{model} evaluates: {error:?}"));
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    probe
        .report
        .solver_y
        .iter()
        .map(|slot| (slot.name.replace(' ', ""), slot.value))
        .collect()
}

fn check(model: &str, expected: [(f64, f64); 3]) {
    let values = values(model);
    for (index, (re, im)) in expected.iter().enumerate() {
        for (field, value) in [("re", re), ("im", im)] {
            let name = format!("y[{}].{field}", index + 1);
            let found = values
                .iter()
                .find(|(slot, _)| *slot == name)
                .unwrap_or_else(|| panic!("{model}: missing {name} in {values:?}"))
                .1;
            assert!(
                (found - value).abs() < 1e-12,
                "{model} {name}: {found} vs {value}"
            );
        }
    }
}

/// At time 0 the angles are {0, 0, 1}.
fn polar(len: f64, phi: f64) -> (f64, f64) {
    (len * phi.cos(), len * phi.sin())
}

#[test]
fn a_vectorized_record_call_is_one_record_per_element() {
    check(
        "BothVectors",
        [polar(2.0, 0.0), polar(2.0, 0.0), polar(2.0, 1.0)],
    );
}

#[test]
fn a_scalar_actual_beside_a_vector_is_not_indexed() {
    check(
        "ScalarBesideVector",
        [polar(2.0, 0.0), polar(2.0, 0.0), polar(2.0, 1.0)],
    );
}

#[test]
fn a_record_operator_applies_to_each_element_of_a_vectorized_call() {
    // u = j, so u*polar(1, phi) = (-sin(phi), cos(phi)).
    let turned = |phi: f64| (-phi.sin(), phi.cos());
    check("OperatorOfVector", [turned(0.0), turned(0.0), turned(1.0)]);
}

#[test]
fn a_vectorized_length_may_be_a_structural_parameter() {
    check(
        "ParameterLength",
        [polar(2.0, 0.0), polar(2.0, 0.0), polar(2.0, 1.0)],
    );
}

#[test]
fn a_vectorized_record_call_of_unknown_length_is_refused_by_name() {
    let error = Compiler::new()
        .model("Vectorized.UnknownLength")
        .compile_str(MODEL, "Vectorized.mo")
        .expect_err("an unresolved vectorized length is refused");
    let message = format!("{error:?}");
    assert_unsupported(&message, "its length is not known at translation");
}

#[test]
fn a_vector_product_actual_is_the_scalar_product() {
    // {0, time, 1}*{1, 1, 1} = time + 1, the same angle for every element.
    check("ScalarProductActual", [polar(2.0, 1.0); 3]);
}

/// A refused call is reported as unsupported (EF040): each refused form is
/// valid Modelica this compiler does not expand, not an invalid call.
#[track_caller]
fn assert_unsupported(message: &str, reason: &str) {
    assert!(message.contains("EF040"), "{message}");
    assert!(message.contains("is not supported"), "{message}");
    assert!(!message.contains("EF016"), "{message}");
    assert!(message.contains(reason), "{message}");
}

fn refusal(model: &str) -> String {
    let error = Compiler::new()
        .model(&format!("Vectorized.{model}"))
        .compile_str(MODEL, "Vectorized.mo")
        .expect_err("the call is refused");
    format!("{error:?}")
}

#[test]
fn an_actual_of_unknown_shape_beside_a_vector_is_refused_by_name() {
    let message = refusal("UnknownBesideVector");
    assert_unsupported(
        &message,
        "an actual's shape is not known at translation beside a vectorized one",
    );
}

#[test]
fn a_matrix_actual_for_a_scalar_formal_is_refused() {
    let message = refusal("MatrixActual");
    assert_unsupported(
        &message,
        "an actual has two or more dimensions for a scalar formal",
    );
}
