//! An array of records equated with an array of record values.
//!
//! MLS §10.6.1 defines array equality element-wise and §8.3.1 expands a
//! record equality member-wise, so `y = {Pair(1, time), Pair(time, 2)}` over
//! `Pair y[2]` is the four field equations `y[k].f = (k-th value).f`. Only an
//! equation between two arrays of record *references* was expanded; with
//! record values on one side the equation counted as one record's worth
//! (2 equations for 4 unknowns, ED001).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package V
  record Pair
    Real re;
    Real im;
  end Pair;
  function polar
    input Real len;
    input Real phi;
    output Pair c;
  algorithm
    c := Pair(len*cos(phi), len*sin(phi));
  end polar;
  model ConstructorArray
    Pair y[2];
  equation
    y = {Pair(1, time), Pair(3*time, 2)};
  end ConstructorArray;
  model CallArray
    Pair y[3];
  equation
    y = {polar(2, 0), polar(3, time), polar(4, 1)};
  end CallArray;
  model ValuesOnTheLeft
    Pair y[2];
  equation
    {Pair(1, time), Pair(3*time, 2)} = y;
  end ValuesOnTheLeft;
  model MixedList
    Pair a;
    Pair y[2];
  equation
    a = Pair(5, time);
    y = {Pair(1, time), a};
  end MixedList;
  model FilledValues
    Pair y[3];
  equation
    y = fill(Pair(2, time), 3);
  end FilledValues;
  model ComprehendedValues
    Pair y[3];
  equation
    y = {Pair(i, i*time) for i in 1:3};
  end ComprehendedValues;
  model Compact
    parameter Real lengths[:] = {2,3,4};
    Pair y[size(lengths,1)];
    Real x = sum(y.re);
    Real z = sum(y.im);
  equation
    y = {polar(i*time,0) for i in 1:size(lengths,1)};
  end Compact;
end V;
"#;

fn final_values(model: &str, names: &[&str]) -> Vec<f64> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "record_array_values.mo")
        .unwrap_or_else(|error| panic!("{model}: {error:#}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..Default::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model}: {error}"));
    names
        .iter()
        .map(|name| {
            let column = result
                .names
                .iter()
                .position(|n| n == name)
                .unwrap_or_else(|| panic!("{model}: no {name} in {:?}", result.names));
            *result.data[column].last().expect("a sample")
        })
        .collect()
}

fn assert_close(model: &str, actual: &[f64], expected: &[f64]) {
    for (index, (actual, expected)) in actual.iter().zip(expected).enumerate() {
        assert!(
            (actual - expected).abs() <= 1e-9,
            "{model}: value {index} is {actual}, expected {expected} (all: {actual:?})"
        );
    }
}

#[test]
fn an_array_of_record_constructors_equates_each_element_field_by_field() {
    let names = ["y[1].re", "y[1].im", "y[2].re", "y[2].im"];
    let values = final_values("V.ConstructorArray", &names);
    assert_close("V.ConstructorArray", &values, &[1.0, 1.0, 3.0, 2.0]);
}

#[test]
fn an_array_of_record_function_results_equates_each_element_field_by_field() {
    let names = [
        "y[1].re", "y[1].im", "y[2].re", "y[2].im", "y[3].re", "y[3].im",
    ];
    let values = final_values("V.CallArray", &names);
    let one = 1.0_f64;
    assert_close(
        "V.CallArray",
        &values,
        &[
            2.0,
            0.0,
            3.0 * one.cos(),
            3.0 * one.sin(),
            4.0 * one.cos(),
            4.0 * one.sin(),
        ],
    );
}

#[test]
fn record_values_on_the_left_equate_each_element_field_by_field() {
    let names = ["y[1].re", "y[1].im", "y[2].re", "y[2].im"];
    let values = final_values("V.ValuesOnTheLeft", &names);
    assert_close("V.ValuesOnTheLeft", &values, &[1.0, 1.0, 3.0, 2.0]);
}

#[test]
fn a_list_mixing_record_values_and_records_equates_each_element() {
    let names = ["y[1].re", "y[1].im", "y[2].re", "y[2].im"];
    let values = final_values("V.MixedList", &names);
    assert_close("V.MixedList", &values, &[1.0, 1.0, 5.0, 1.0]);
}

#[test]
fn a_filled_record_value_equates_every_element() {
    let names = [
        "y[1].re", "y[1].im", "y[2].re", "y[2].im", "y[3].re", "y[3].im",
    ];
    let values = final_values("V.FilledValues", &names);
    assert_close("V.FilledValues", &values, &[2.0, 1.0, 2.0, 1.0, 2.0, 1.0]);
}

#[test]
fn a_comprehension_of_record_values_equates_each_element() {
    let names = [
        "y[1].re", "y[1].im", "y[2].re", "y[2].im", "y[3].re", "y[3].im",
    ];
    let values = final_values("V.ComprehendedValues", &names);
    assert_close(
        "V.ComprehendedValues",
        &values,
        &[1.0, 1.0, 2.0, 2.0, 3.0, 3.0],
    );
}

#[test]
fn a_compact_record_family_projects_each_field_across_the_call_array() {
    assert_eq!(final_values("V.Compact", &["x", "z"]), [6.0, 0.0]);
}
