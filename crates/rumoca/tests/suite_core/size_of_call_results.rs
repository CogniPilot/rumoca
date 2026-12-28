//! `size` of a function call result (MLS 3.7 §10.3.1).
//!
//! `size(a, k)` reads only the shape of `a`, which the checked type of a call
//! result fixes, so it is that Integer and the call is not evaluated for it.
//! `Media.Incompressible.TableBased.specificEntropy` declares
//! `Integer npol = size(poly_Cp, 1) - 1` over a coefficient vector bound to
//! a least-squares fit whose body carries an assertion.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model SizeOfCall
  function coefficients
    input Integer k;
    output Real y[k + 1];
  algorithm
    y := fill(1.0, k + 1);
    assert(sum(y) > 0, "empty coefficients");
  end coefficients;
  function degreeOffset
    input Real t;
    output Real d;
  protected
    Integer n = size(coefficients(2), 1) - 1;
  algorithm
    d := t + n;
  end degreeOffset;
  Real x = degreeOffset(time);
end SizeOfCall;
"#;

#[test]
fn size_of_a_call_result_is_its_static_extent() {
    let compiled = Compiler::new()
        .model("SizeOfCall")
        .compile_str(SOURCE, "SizeOfCall.mo")
        .unwrap_or_else(|error| panic!("SizeOfCall compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("SizeOfCall simulates");
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == "x")
        .expect("x is recorded");
    for (sample, time) in result.times.iter().enumerate() {
        assert!((result.data[index][sample] - (time + 2.0)).abs() < 1e-12);
    }
}

#[test]
fn a_colon_result_uses_the_specialized_shapes_of_concatenated_calls() {
    let source = r#"
function twice
  input Real x[:];
  output Real y[size(x,1)];
algorithm
  y := x + x;
end twice;

function pack
  input Real x[:];
  output Real y[:];
algorithm
  y := cat(1, {1.0}, twice(x), x);
end pack;

model PackedValues
  Real a[3] = pack({time});
  Real b[5] = pack({time, time + 1});
end PackedValues;
"#;
    let compiled = Compiler::new()
        .model("PackedValues")
        .compile_str(source, "PackedValues.mo")
        .expect("each call sizes its own concatenation");
    let result = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
        .expect("the fixed concatenations should simulate");
    for (name, scale, offset) in [("a[2]", 2.0, 0.0), ("b[3]", 2.0, 2.0), ("b[5]", 1.0, 1.0)] {
        let index = result
            .names
            .iter()
            .position(|v| v == name)
            .expect("visible element");
        for (time, value) in result.times.iter().zip(&result.data[index]) {
            assert!((value - (scale * time + offset)).abs() < 1e-12, "{name}");
        }
    }
}

#[test]
fn a_colon_result_can_read_entry_bindings_before_result_dependent_locals() {
    let source = r#"
function twice
  input Real x[:];
  output Real y[size(x,1)];
algorithm
  y := x + x;
end twice;
function pack
  input Real x[:];
  output Real y[:];
protected
  Real localCopy[:] = twice(x);
  Real before[size(localCopy, 1)] = twice(localCopy);
  Real after[size(y, 1)] = fill(1.0, size(y, 1));
algorithm
  y := cat(1, localCopy, before, x);
end pack;
model EntryShapes
  Real a[3] = pack({time});
  Real b[6] = pack({time, time + 1});
end EntryShapes;
"#;
    let compiled = Compiler::new()
        .model("EntryShapes")
        .compile_str(source, "EntryShapes.mo")
        .expect("only after depends on the output");
    let result = simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
        .expect("the two specializations should simulate");
    for (name, offset) in [("a[2]", 0.), ("b[4]", 1.)] {
        let index = result.names.iter().position(|v| v == name).unwrap();
        for (time, value) in result.times.iter().zip(&result.data[index]) {
            assert!((value - 4. * (time + offset)).abs() < 1e-12, "{name}");
        }
    }
}
