//! MLS §3.7.4.2: the derivative of an array expression is the array of its
//! elements' derivatives. `der` therefore distributes over an array
//! constructor, and over a reference through an array of components
//! (`mediums.h`), which denotes the array of the elements' members (MLS §10.5).
//!
//! `Modelica.Fluid` writes the second form in an initial equation selected by
//! a parameter of its `outer System` (`der(mediums.h) = zeros(n)` under
//! `SteadyStateInitial`).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const COMPONENT_ARRAY_MEMBER: &str = r#"
model ComponentArrayMember
  model Sys
    parameter Integer mode = 1;
  end Sys;
  inner Sys system(mode = 2);
  model Props
    Real h(start = 1);
  equation
    der(h) = 3 - h;
  end Props;
  model Pipe
    outer Sys system;
    parameter Integer mode = system.mode;
    parameter Integer n = 2;
    Props mediums[n];
  initial equation
    if mode == 1 then
      mediums.h = fill(2.0, n);
    elseif mode == 2 then
      der(mediums.h) = zeros(n);
    end if;
  end Pipe;
  Pipe p;
end ComponentArrayMember;
"#;

const ARRAY_CONSTRUCTOR: &str = r#"
model ArrayConstructor
  Real x(start = 1, fixed = true);
  Real y(start = 2, fixed = true);
equation
  der({x, y}) = {-x, -2*y};
end ArrayConstructor;
"#;

fn simulate(model: &str, source: &str) -> SimResult {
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

fn column<'result>(result: &'result SimResult, name: &str) -> &'result [f64] {
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    &result.data[index]
}

/// `der(h) = 3 - h` starts at rest only from `h = 3`, so the steady-state
/// initial equation holds each element there for the whole run.
#[test]
fn der_of_a_member_through_a_component_array_is_each_elements_derivative() {
    let result = simulate("ComponentArrayMember", COMPONENT_ARRAY_MEMBER);
    for name in ["p.mediums[1].h", "p.mediums[2].h"] {
        for (sample, value) in column(&result, name).iter().enumerate() {
            assert!((value - 3.0).abs() < 1e-6, "{name}[{sample}] = {value}");
        }
    }
}

#[test]
fn der_of_an_array_constructor_is_each_elements_derivative() {
    let result = simulate("ArrayConstructor", ARRAY_CONSTRUCTOR);
    let (x, y) = (column(&result, "x"), column(&result, "y"));
    for (sample, time) in result.times.iter().enumerate() {
        assert!(
            (x[sample] - (-time).exp()).abs() < 1e-4,
            "x({time}) = {}",
            x[sample]
        );
        assert!(
            (y[sample] - 2.0 * (-2.0 * time).exp()).abs() < 1e-4,
            "y({time}) = {}",
            y[sample]
        );
    }
}

/// The Tellinen hysteresis law selects between the derivatives of two
/// linear combinations of field coordinates. The coefficient is a parameter.
#[test]
fn der_of_a_linear_combination_keeps_invariant_scales_in_both_branches() {
    let source = r#"
model Linear
  type Field = Real;
  parameter Real k = 4;
  Field x(start = 0, fixed = true);
  Field y(start = 1, fixed = true);
  Real rate;
equation
  der(x) = 2;
  der(y) = 3;
  if time < 0.5 then
    rate = der(y - k*x);
  else
    rate = der(x + y*k);
  end if;
end Linear;
"#;
    let result = simulate("Linear", source);
    let rate = column(&result, "rate");
    assert!((rate[0] + 5.0).abs() < 1e-8);
    assert!((rate.last().expect("final sample") - 14.0).abs() < 1e-8);
}

#[test]
fn der_distributes_over_linear_array_elements_before_state_discovery() {
    let source = r#"
model ArrayRates
  Real x(start = 2, fixed = true);
  Real y(start = 1, fixed = true);
equation
  der({x - 2*y, y}) = {1, 3};
end ArrayRates;
"#;
    let result = simulate("ArrayRates", source);
    for (index, time) in result.times.iter().enumerate() {
        assert!((column(&result, "x")[index] - (2.0 + 7.0 * time)).abs() < 1e-6);
        assert!((column(&result, "y")[index] - (1.0 + 3.0 * time)).abs() < 1e-6);
    }
}

#[test]
fn a_time_varying_multiplier_is_not_an_invariant_scale() {
    let source = r#"
model Product
  Real x(start = 1, fixed = true);
  Real k(start = 1, fixed = true);
equation
  der(k) = 1;
  der(k*x) = 2;
end Product;
"#;
    let Err(error) = Compiler::new()
        .model("Product")
        .compile_str(source, "Product.mo")
    else {
        panic!("a varying scale requires the product rule");
    };
    assert!(
        format!("{error:?}").contains("derivative expression"),
        "{error:?}"
    );
}
