//! Function-valued arguments (MLS 3.7 §12.4.2.1), as
//! `Modelica.Media.Incompressible.TableBased.T_ph` passes
//! `function f_nonlinear(p = p, h = h)` to `solveOneNonlinearEquation`.
//! A bare function name (`solve(square, ...)`) and a partial application with no
//! bindings (`function square()`) denote the same function. Flattening specializes the callee once per distinct function argument:
//! calls of the formal function call the argument's function directly, and
//! the formals a partial application binds become extra inputs the call site
//! passes, so no function value reaches the executable IR. A formal function
//! passed on to another function is specialized in turn. A value that is not a
//! function (a time-varying Real) at a function input is refused.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package FunctionArgs
  partial function Equation
    input Real u;
    output Real y;
  end Equation;
  function solve
    input Equation f;
    input Real u_min;
    input Real u_max;
    input Real tolerance = 1e-12;
    output Real u;
  protected
    Real a = u_min;
    Real b = u_max;
    Real fa;
    Real m;
  algorithm
    fa := f(a);
    for i in 1:60 loop
      m := (a + b)/2;
      if fa*f(m) <= 0 then
        b := m;
      else
        a := m;
        fa := f(m);
      end if;
    end for;
    u := (a + b)/2;
  end solve;
  function residual
    extends Equation;
    input Real p;
    input Real h;
  algorithm
    y := p*u*u - h;
  end residual;
  function T_ph
    input Real p;
    input Real h;
    output Real T;
  algorithm
    T := solve(function residual(p = p, h = h), 0, 10);
  end T_ph;
  function square
    extends Equation;
  algorithm
    y := u*u - 4;
  end square;
  function nested
    input Equation g;
    input Real hi;
    output Real u;
  algorithm
    u := solve(g, 0, hi);
  end nested;
  model Top
    Real T = T_ph(2, 8 + time);
    Real r = solve(square, 0, 10) + time;
    Real e = solve(function square(), 0, 10) + time;
    Real n = nested(function residual(p = 1, h = 9 + time), 10);
  end Top;
end FunctionArgs;
"#;

#[test]
fn partial_applications_specialize_their_callees() {
    let compiled = Compiler::new()
        .model("FunctionArgs.Top")
        .compile_str(SOURCE, "FunctionArgs.mo")
        .unwrap_or_else(|error| panic!("FunctionArgs.Top compiles: {error:?}"));
    assert!(
        compiled.flat.functions.values().all(|function| function
            .inputs
            .iter()
            .all(|input| input.type_class != Some(rumoca_core::ClassType::Function))),
        "no function value survives flattening"
    );
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("FunctionArgs.Top simulates: {error}"));
    let column = |name: &str| {
        let index = result.names.iter().position(|n| n == name).expect(name);
        &result.data[index]
    };
    for (row, &time) in result.times.iter().enumerate() {
        // 2*T^2 = 8 + time; root of u^2 - 4 is 2; n^2 = 9 + time.
        assert!((column("T")[row] - ((8.0 + time) / 2.0).sqrt()).abs() < 1e-9);
        assert!((column("r")[row] - (2.0 + time)).abs() < 1e-9);
        assert!((column("e")[row] - (2.0 + time)).abs() < 1e-9);
        assert!((column("n")[row] - (9.0 + time).sqrt()).abs() < 1e-9);
    }
}

#[test]
fn a_non_function_value_at_a_function_input_is_refused() {
    let source = SOURCE.replace(
        "    Real T = T_ph(2, 8 + time);",
        "    Real T = solve(2.0 + time, 0, 10);",
    );
    let error = Compiler::new()
        .model("FunctionArgs.Top")
        .compile_str(&source, "FunctionArgs.mo")
        .expect_err("a time-varying Real is not a function argument");
    assert!(
        error.to_string().contains("partial application"),
        "unexpected diagnostic: {error}"
    );
}

const TUPLE_CALLS: &str = r#"
package FunctionalTuple
  partial function Pair
    input Real x;
    output Real a;
    output Real b;
  end Pair;
  function shifted
    extends Pair;
    input Real offset;
  algorithm
    a := x + offset;
    b := 2*x - offset;
  end shifted;
  function unshifted
    extends Pair;
  algorithm
    a := x;
    b := 2*x;
  end unshifted;
  function apply
    input Pair f;
    input Real x;
    output Real a;
    output Real b;
  algorithm
    (a, b) := f(x);
  end apply;
  function evaluate
    input Real x;
    input Real offset;
    output Real a;
    output Real b;
  protected
    Real baseA, baseB;
  algorithm
    (a, b) := apply(function shifted(offset = offset), x);
    (baseA, baseB) := apply(unshifted, x);
    a := a + baseA;
    b := b + baseB;
  end evaluate;
  model Probe
    output Real a, b;
  equation
    (a, b) = evaluate(time, 0.25 + time);
  end Probe;
end FunctionalTuple;
"#;

#[test]
fn function_values_specialize_through_algorithm_tuple_calls() {
    let compiled = Compiler::new()
        .model("FunctionalTuple.Probe")
        .compile_str(TUPLE_CALLS, "FunctionalTuple.mo")
        .expect("algorithm tuple calls specialize");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("both tuple outputs evaluate");
    for (name, expected) in [("a", 3.25), ("b", 2.75)] {
        let index = result.names.iter().position(|n| n == name).unwrap();
        let actual = result.data[index].last().unwrap();
        assert!((actual - expected).abs() < 1e-12, "{name}: {actual}");
    }
}

/// Specializations are identified by callee, argument function, and bound
/// formals, never by their generated spelling: `P.f_g` and `P_f.g`, and the
/// bindings `{a_b}` and `{a, b}`, spell alike once joined with `_`.
const COLLIDING: &str = r#"
package Colliding
  partial function Eq
    input Real u;
    output Real y;
  end Eq;
  function apply
    input Eq f;
    input Real x;
    output Real y;
  algorithm
    y := f(x);
  end apply;
  package P
    function f_g
      extends Eq;
    algorithm
      y := 2*u;
    end f_g;
  end P;
  package P_f
    function g
      extends Eq;
    algorithm
      y := 3*u;
    end g;
  end P_f;
  function r
    extends Eq;
    input Real a_b = 0;
    input Real a = 0;
    input Real b = 0;
  algorithm
    y := u + 10*a_b + 100*a + 1000*b;
  end r;
  model Top
    Real y1 = apply(P.f_g, 1 + 0*time);
    Real y2 = apply(P_f.g, 1 + 0*time);
    Real y3 = apply(function r(a_b = 1), 1 + 0*time);
    Real y4 = apply(function r(a = 1, b = 1), 1 + 0*time);
  end Top;
end Colliding;
"#;

#[test]
fn specializations_with_colliding_spellings_stay_distinct() {
    let compiled = Compiler::new()
        .model("Colliding.Top")
        .compile_str(COLLIDING, "Colliding.mo")
        .unwrap_or_else(|error| panic!("Colliding.Top compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.1,
            ..SimOptions::default()
        },
    )
    .expect("Colliding.Top simulates");
    for (name, expected) in [("y1", 2.0), ("y2", 3.0), ("y3", 11.0), ("y4", 1101.0)] {
        let column = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{name} is recorded"));
        assert_eq!(result.data[column][0], expected, "{name}");
    }
}

/// A generic step that takes the right-hand side, in the
/// three places a model calls it: a binding, an equation and a when-equation.
const GENERIC_STEP: &str = r#"
package Generic
  partial function Rhs
    input Real t;
    input Real x[:];
    output Real dx[size(x, 1)];
  end Rhs;
  function decay
    extends Rhs;
  algorithm
    dx := -x;
  end decay;
  function eulerStep
    input Rhs f;
    input Real t;
    input Real x[:];
    input Real h;
    output Real y[size(x, 1)];
  algorithm
    y := x + h * f(t, x);
  end eulerStep;
  model Top
    Real bound[2] = eulerStep(decay, time, {1, 2}, 0.1);
    Real equated[2];
    discrete Real sampled[2](start = {1, 2}, each fixed = true);
  equation
    equated = eulerStep(decay, time, {1 + time, 2}, 0.1);
    when sample(0.1, 0.1) then
      sampled = eulerStep(f = decay, t = time, x = pre(sampled), h = 0.1);
    end when;
  end Top;
end Generic;
"#;

#[test]
fn a_generic_step_takes_the_right_hand_side_in_a_binding_and_in_equations() {
    let compiled = Compiler::new()
        .model("Generic.Top")
        .compile_str(GENERIC_STEP, "Generic.mo")
        .unwrap_or_else(|error| panic!("Generic.Top compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.35,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("Generic.Top simulates: {error}"));
    let last = |name: &str| {
        let index = result.names.iter().position(|n| n == name).expect(name);
        *result.data[index].last().expect(name)
    };
    let end = *result.times.last().expect("a final time");
    for (name, expected) in [
        ("bound[1]", 0.9),
        ("bound[2]", 1.8),
        ("equated[1]", 0.9 * (1.0 + end)),
        ("equated[2]", 1.8),
        // Ticks at 0.1, 0.2 and 0.3.
        ("sampled[1]", 0.9f64.powi(3)),
        ("sampled[2]", 2.0 * 0.9f64.powi(3)),
    ] {
        assert!(
            (last(name) - expected).abs() < 1e-12,
            "{name}: {}",
            last(name)
        );
    }
}

const REPLACEABLE_SOURCE: &str = r#"
package ReplaceableArg
  partial function Shape
    input Real x;
    output Real y;
  end Shape;
  function square
    extends Shape;
  algorithm
    y := x * x;
  end square;
  function cube
    extends Shape;
  algorithm
    y := x * x * x;
  end cube;
  function apply
    input Shape f;
    input Real x;
    output Real y;
  algorithm
    y := f(x);
  end apply;
  model Recorder
    replaceable function shape = square constrainedby Shape;
    Real z = apply(shape, time + 2);
  end Recorder;
  model Plain
    function shape = square;
    Real z = apply(shape, time + 2);
  end Plain;
  model LongForm
    replaceable function shape
      extends Shape;
    algorithm
      y := 0;
    end shape;
    Real z = apply(shape, time + 2);
  end LongForm;
  model Top
    Recorder byDefault;
    Recorder redeclared(redeclare function shape = cube);
    Plain plain;
    LongForm longDefault;
    LongForm longRedeclared(redeclare function shape = cube);
  end Top;
end ReplaceableArg;
"#;

/// A replaceable local function is a function name (MLS 12.4.2.1), so it can be
/// passed to a functional input like any other, with or without a redeclare;
/// the argument is the function the instance selects.
#[test]
fn a_replaceable_local_function_is_a_function_argument() {
    let compiled = Compiler::new()
        .model("ReplaceableArg.Top")
        .compile_str(REPLACEABLE_SOURCE, "ReplaceableArg.mo")
        .unwrap_or_else(|error| panic!("ReplaceableArg.Top compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("ReplaceableArg.Top simulates: {error}"));
    let column = |name: &str| {
        let index = result.names.iter().position(|n| n == name).expect(name);
        &result.data[index]
    };
    for (row, &time) in result.times.iter().enumerate() {
        let x = time + 2.0;
        assert!(
            (column("byDefault.z")[row] - x * x).abs() < 1e-9,
            "default shape is square"
        );
        assert!(
            (column("redeclared.z")[row] - x * x * x).abs() < 1e-9,
            "redeclared shape is cube"
        );
        assert!(
            (column("plain.z")[row] - x * x).abs() < 1e-9,
            "non-replaceable local function"
        );
        assert!(
            column("longDefault.z")[row].abs() < 1e-9,
            "long-form default body"
        );
        assert!(
            (column("longRedeclared.z")[row] - x * x * x).abs() < 1e-9,
            "a redeclared long-form function runs the redeclaration, not the base body"
        );
    }
}
