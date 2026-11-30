//! `delay(u, d)` before `time.start + d` is `u(time.start)` (MLS §3.7.2).
//!
//! The start value of `u` is the one the initial event iteration settles, so
//! a delay of an algebraic source reads the reconstructed source rather than
//! its declaration seed, and a discrete row reading the delay reads the value
//! the iteration settles. The transport delay of
//! `Modelica.Electrical.Digital.Delay.TransportDelay` indexes a Logic table
//! with `integer(delay(Integer(pre(x)), d))`. A loop through a delay identity
//! settles to its initial solution within the event iteration tolerance,
//! the same change test every other settle step uses. An initial equation
//! that reads a delay reads its source, settled with the rest of the
//! initialization.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae};

const SOURCE: &str = r#"
package P
  type Logic = enumeration('U', 'X', '0', '1');
  model AlgebraicSource
    Real xr;
    Real xd;
    Integer k;
  equation
    xr = 3 + 0.1 * time;
    xd = delay(xr, 0.1);
    k = integer(xd);
  end AlgebraicSource;
  model TransportIndex
    constant Logic values[:] = Logic.'U':Logic.'1';
    Logic x(start = Logic.'U', fixed = true);
    Logic delayed;
    Integer k;
    Real xr;
  equation
    x = if time < 0.3 then Logic.'0' else Logic.'1';
    xr = Integer(pre(x));
    k = integer(delay(xr, 0.1));
    delayed = values[k];
  end TransportIndex;
  model IdentityLoop
    Real x;
    Integer k;
  equation
    x = 1 + 0.5 * delay(x, 0.1);
    k = if x > 1.5 then 1 else 0;
  end IdentityLoop;
end P;
"#;

fn value_at(model: &str, name: &str, time: f64) -> f64 {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "DelayInitialValues.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 0.6,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"));
    let column = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{model} exposes {name}"));
    let row = result
        .times
        .iter()
        .rposition(|sample| *sample <= time)
        .expect("a sample at or before the requested time");
    result.data[column][row]
}

#[test]
fn a_delay_of_an_algebraic_starts_at_its_settled_value() {
    assert_eq!(value_at("P.AlgebraicSource", "k", 0.05), 3.0);
}

#[test]
fn a_discrete_row_reads_the_delay_the_initial_event_settles() {
    assert_eq!(value_at("P.TransportIndex", "k", 0.05), 3.0);
    assert_eq!(value_at("P.TransportIndex", "delayed", 0.05), 3.0);
    assert_eq!(value_at("P.TransportIndex", "k", 0.55), 4.0);
}

#[test]
fn initialization_solves_a_loop_through_a_delay_identity() {
    // delay(x, d) = x at the start, so x = 1 + 0.5 * x gives x = 2.
    assert!((value_at("P.IdentityLoop", "x", 0.05) - 2.0).abs() < 1.0e-6);
    assert_eq!(value_at("P.IdentityLoop", "k", 0.05), 1.0);
}

const INITIAL_EQUATIONS: &str = r#"
package Q
  model DelayedState
    parameter Real g = 3;
    parameter Real k(fixed = false, start = 1);
    Real x(start = 1, fixed = true);
    Real w;
    Real d;
    Real gain;
  initial equation
    w = g + 0.5 * x;
  equation
    gain = k;
    d = delay(x, 0.2);
    w = k * k * k + k + d;
    der(x) = -k * x;
  end DelayedState;
  model DelayedAlgebraic
    parameter Real g = 3.25;
    parameter Real k(fixed = false, start = 1);
    Real x(start = 0.5);
    Real y;
    Real w;
    Real d;
    Real gain;
  initial equation
    y = 2;
    w = g;
  equation
    gain = k;
    y = x + x * x * x;
    d = delay(y, 0.1);
    w = k * k * k + k + d;
    der(x) = -k * x;
  end DelayedAlgebraic;
end Q;
"#;

/// The values of `names` at the start of `model` of `INITIAL_EQUATIONS`.
fn initial_values<const N: usize>(model: &str, names: [&str; N]) -> [f64; N] {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(INITIAL_EQUATIONS, "DelayInitialEquations.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 0.05,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"));
    names.map(|name| {
        let column = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{model} exposes {name}"));
        result.data[column][0]
    })
}

/// `delay(x, 0.2) = x = 1` while initializing, so `k^3 + k = 3 + 0.5 - 1`.
#[test]
fn an_initial_equation_reads_a_delay_through_its_source() {
    let [k, d] = initial_values("Q.DelayedState", ["gain", "d"]);
    assert_eq!(d, 1.0);
    assert!((k * k * k + k - 2.5).abs() <= 1e-6, "k = {k}");
}

/// The initial equations give `y = 2`, so `delay(y, 0.1)` is 2, not the
/// value of `y` at its seed, and `k^3 + k = 3.25 - 2`.
#[test]
fn a_delayed_algebraic_initializes_at_its_settled_value() {
    let [k, d] = initial_values("Q.DelayedAlgebraic", ["gain", "d"]);
    assert!((d - 2.0).abs() <= 1e-6, "d = {d}");
    assert!((k * k * k + k - 1.25).abs() <= 1e-6, "k = {k}");
}
