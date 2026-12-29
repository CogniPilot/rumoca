//! MLS 3.7 §10.4.2: `cat(k, A, B, ..)` has the operands' extents summed
//! along axis `k`. An equation whose left side is a `cat` of known operands
//! has that many scalar equations even when its right side's size is known
//! only from an argument value, as `unpack(6, p) * a` in
//! `Rumoca.MultiBodyLie` frames: counting only the first operand left
//! `RumPakStd.Worlds.Ocean.MicroDuckRollerSystem` three equations short per
//! frame. Every element has its own value, so a row also fails when the
//! operands land in the wrong place; for package `P` the expected values are
//! OpenModelica's.
//!
//! An operand of unknown size leaves the `cat`'s shape unknown, never a
//! partial sum. The equation's count then comes from the other side. When
//! neither side has a known shape, the count still falls back to the first
//! array reference on the left, which these rows do not cover.
//! A user's own function named `cat` or `skew` is not the built-in and gets
//! no shape from the built-in's rules (MLS §5.3). For these two,
//! OpenModelica confirms the equation count; their values follow by hand
//! from the equations.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package P
  function grid "Element (i, j) is (10 i + j) x, in sizes given as arguments"
    input Integer rows;
    input Integer columns;
    input Real x;
    output Real M[rows, columns];
  algorithm
    for i in 1:rows loop
      for j in 1:columns loop
        M[i, j] := (10 * i + j) * x;
      end for;
    end for;
  end grid;
  function ramp "Element i is i x, in a size given as an argument"
    input Integer n;
    input Real x;
    output Real y[n];
  algorithm
    for i in 1:n loop
      y[i] := i * x;
    end for;
  end ramp;
  model Rows
    Real a[4](start = {1, 2, 3, 4}, each fixed = true);
    Real t[2], f[2];
  equation
    der(a) = -a;
    cat(1, t, f) = grid(4, 4, 1.0) * a;
  end Rows;
  model Axes
    Real x(start = 1, fixed = true);
    Real A[2, 1], B[2, 2], C[1, 3], D[2, 3];
  equation
    der(x) = -x;
    cat(2, A, B) = grid(2, 3, x);
    cat(1, C, D) = grid(3, 3, 2 * x);
  end Axes;
  model Nested
    Real x(start = 1, fixed = true);
    Real g[2], h[2], k[1];
  equation
    der(x) = -x;
    cat(1, cat(1, g, h), k) = ramp(5, x);
  end Nested;
  model Unknown
    Real x(start = 1, fixed = true);
    Real t[2], w[4];
  equation
    der(x) = -x;
    t = {x, 2 * x};
    cat(1, t, ramp(2, 3 * x)) = w;
  end Unknown;
end P;
"#;

const OWN_NAMES: &str = r#"
package Q
  function cat "A user's own function named cat: the elementwise sum of two vectors"
    input Integer k;
    input Real a[:];
    input Real b[size(a, 1)];
    output Real y[size(a, 1)];
  algorithm
    y := a + b;
  end cat;
  function skew "A user's own function named skew: twice its argument"
    input Real v[:];
    output Real y[size(v, 1)];
  algorithm
    y := 2 * v;
  end skew;
  function ramp "Element i is i x, in a size given as an argument"
    input Integer n;
    input Real x;
    output Real y[n];
  algorithm
    for i in 1:n loop
      y[i] := i * x;
    end for;
  end ramp;
  model Own
    Real x(start = 1, fixed = true);
    Real t[2], f[2];
  equation
    der(x) = -x;
    f = {3 * x, 5 * x};
    cat(1, t, f) = {x, 2 * x};
  end Own;
  model Shadow
    Real x(start = 1, fixed = true);
    Real v[3], y[3];
  equation
    der(x) = -x;
    v = {x, 4 * x, 9 * x};
    skew(v) = ramp(3, 1.0) .* y;
  end Shadow;
end Q;
"#;

fn simulate(model: &str) -> SimResult {
    simulate_source(model, SOURCE)
}

fn simulate_source(model: &str, source: &str) -> SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:#}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error}"))
}

fn column<'result>(result: &'result SimResult, name: &str) -> &'result [f64] {
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    &result.data[index]
}

/// Every sample of `name` is `scale` times `reference`.
fn assert_follows(result: &SimResult, name: &str, reference: &str, scale: f64) {
    let reference = column(result, reference);
    for (sample, value) in column(result, name).iter().enumerate() {
        let expected = scale * reference[sample];
        assert!(
            (value - expected).abs() < 1e-9,
            "{name} = {value} at sample {sample}, expected {expected}"
        );
    }
}

#[test]
fn a_cat_receiver_has_the_rows_of_all_its_operands() {
    // a decays as exp(-t) from {1, 2, 3, 4}, so row i of grid * a is
    // (10 i + 1) + 2 (10 i + 2) + 3 (10 i + 3) + 4 (10 i + 4) = 100 i + 30
    // times a[1]: 130, 230, 330, 430 at t = 0.
    let result = simulate("P.Rows");
    for (name, scale) in [
        ("t[1]", 130.0),
        ("t[2]", 230.0),
        ("f[1]", 330.0),
        ("f[2]", 430.0),
    ] {
        assert_follows(&result, name, "a[1]", scale);
    }
}

#[test]
fn a_cat_receiver_sums_along_its_own_axis() {
    let result = simulate("P.Axes");
    for (name, scale) in [
        ("A[1,1]", 11.0),
        ("A[2,1]", 21.0),
        ("B[1,1]", 12.0),
        ("B[1,2]", 13.0),
        ("B[2,1]", 22.0),
        ("B[2,2]", 23.0),
        ("C[1,1]", 22.0),
        ("C[1,2]", 24.0),
        ("C[1,3]", 26.0),
        ("D[1,1]", 42.0),
        ("D[1,2]", 44.0),
        ("D[1,3]", 46.0),
        ("D[2,1]", 62.0),
        ("D[2,2]", 64.0),
        ("D[2,3]", 66.0),
    ] {
        assert_follows(&result, name, "x", scale);
    }
}

#[test]
fn a_nested_cat_receiver_counts_every_operand() {
    let result = simulate("P.Nested");
    for (name, scale) in [
        ("g[1]", 1.0),
        ("g[2]", 2.0),
        ("h[1]", 3.0),
        ("h[2]", 4.0),
        ("k[1]", 5.0),
    ] {
        assert_follows(&result, name, "x", scale);
    }
}

#[test]
fn a_cat_with_an_operand_of_unknown_size_takes_its_rows_from_the_other_side() {
    let result = simulate("P.Unknown");
    for (name, scale) in [("w[1]", 1.0), ("w[2]", 2.0), ("w[3]", 3.0), ("w[4]", 6.0)] {
        assert_follows(&result, name, "x", scale);
    }
}

#[test]
fn a_users_own_function_named_cat_keeps_its_own_shape() {
    // t + f = {x, 2 x} with f = {3 x, 5 x}: two equations, not four.
    let result = simulate_source("Q.Own", OWN_NAMES);
    for (name, scale) in [("t[1]", -2.0), ("t[2]", -3.0)] {
        assert_follows(&result, name, "x", scale);
    }
}

#[test]
fn a_users_own_function_named_skew_is_not_the_built_in() {
    // 2 v = {1, 2, 3} .* y: three equations, not the built-in skew's nine.
    let result = simulate_source("Q.Shadow", OWN_NAMES);
    for (name, scale) in [("y[1]", 2.0), ("y[2]", 4.0), ("y[3]", 6.0)] {
        assert_follows(&result, name, "x", scale);
    }
}
