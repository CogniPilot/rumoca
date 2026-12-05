//! A matrix product over an empty extent is zero, and the transpose of an
//! empty matrix is empty: `transpose(M) * q` with `n = 0` rows contributes
//! nothing (the shape of an optional forcing whose count is zero).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model ZeroSizeProduct
  parameter Integer n = 0;
  parameter Real M[n, 2] = fill(1.0, n, 2);
  input Real q[n];
  Real x[2](each start = 1, each fixed = true);
  Real d[2];
equation
  d = transpose(M) * q;
  der(x) = -x + d;
end ZeroSizeProduct;
"#;

#[test]
fn a_product_over_an_empty_extent_is_zero() {
    let compiled = Compiler::new()
        .model("ZeroSizeProduct")
        .compile_str(SOURCE, "zero_size_product.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.1),
            ..Default::default()
        },
    )
    .unwrap();
    let column = |name: &str| {
        let index = result.names.iter().position(|n| n == name).unwrap();
        &result.data[index]
    };
    for (k, &t) in result.times.iter().enumerate() {
        for (name, expected) in [("x[1]", (-t).exp()), ("x[2]", (-t).exp()), ("d[1]", 0.0)] {
            let actual = column(name)[k];
            assert!(
                (actual - expected).abs() < 1e-4,
                "{name}({t}) = {actual}, expected {expected}"
            );
        }
    }
}
