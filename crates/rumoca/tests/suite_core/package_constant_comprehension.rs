//! A package constant bound to an array comprehension over a constant range
//! is a constant array (MLS 3.7 §10.4.1), read like a literal one. It was left
//! unresolved, so every read of it failed with ED008.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package S
  package L
    constant Integer n = 4;
    constant Real w = 3;
    constant Real lit[4,3] = {{1.5,-12,0},{4.5,-12,0},{1.5,-19,0},{4.5,-19,0}};
    constant Real comp[n,3] = {{w*k, 0-(9+w), 0} for k in 1:n};
    constant Real md[n,3] = {{w*(0.5+mod(k-1,2)), 0-(9+w+7*div(k-1,2)), 0} for k in 1:n};
  end L;
  model LitFixed Real x[3] = L.lit[2,:]; end LitFixed;
  model LitParam parameter Integer i = 2; Real x[3] = L.lit[i,:]; end LitParam;
  model LitCat parameter Integer i = 2; parameter Real s[5] = cat(1, L.lit[i,:], zeros(2)); Real x = s[1]; end LitCat;
  model CompFixed Real x[3] = L.comp[2,:]; end CompFixed;
  model MdFixed Real x[3] = L.md[2,:]; end MdFixed;
  model MdParam parameter Integer i = 2; Real x[3] = L.md[i,:]; end MdParam;
end S;
"#;

/// The values of `model`'s x at t = 0.
fn x(model: &str) -> Vec<f64> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "S.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error}"));
    (1..=3)
        .map(|k| {
            let name = format!("x[{k}]");
            let column = result
                .names
                .iter()
                .position(|column| *column == name)
                .unwrap_or_else(|| panic!("{model}: no {name} in {:?}", result.names));
            result.data[column][0]
        })
        .collect()
}

#[test]
fn a_comprehension_package_constant_reads_like_a_literal_one() {
    assert_eq!(x("S.LitFixed"), vec![4.5, -12.0, 0.0]);
    // comp[k, :] = {w*k, -(9 + w), 0} with w = 3.
    assert_eq!(x("S.CompFixed"), vec![6.0, -12.0, 0.0]);
}

#[test]
fn a_comprehension_using_mod_and_div_reads_by_constant_and_parameter_index() {
    // md[2, :] = {3*(0.5 + mod(1, 2)), -(9 + 3 + 7*div(1, 2)), 0}.
    assert_eq!(x("S.MdFixed"), vec![4.5, -12.0, 0.0]);
    assert_eq!(x("S.MdParam"), vec![4.5, -12.0, 0.0]);
}
