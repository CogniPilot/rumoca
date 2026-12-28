//! A matrix specified in shuffled element order is read as a whole in a
//! differentiated product. Both its value and its rate have the source shape.

use rumoca::Compiler;
use rumoca_phase_structural::prepare_for_solve;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

#[test]
fn the_reducer_preserves_row_major_derivatives_of_indexed_matrix_definitions() {
    let source = r#"
model IndexedTensor
  Real x(start=1, fixed=true);
  Real a[2,2];
  Real y[2];
  Real v[2];
equation
  der(x) = 1;
  a[2,1] = x*x;
  a[1,2] = x;
  a[2,2] = time;
  a[1,1] = 3.0;
  y = a*{x,2.0};
  v = der(y);
end IndexedTensor;
"#;
    let compiled = Compiler::new()
        .model("IndexedTensor")
        .compile_str(source, "IndexedTensor.mo")
        .unwrap();
    let prepared = prepare_for_solve(&compiled.dae).unwrap();
    let result = simulate_dae_with_diagnostics(
        prepared.as_dae(),
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.1),
            ..Default::default()
        },
    )
    .unwrap();
    let column = |name: &str| &result.data[result.names.iter().position(|n| n == name).unwrap()];
    assert_eq!(result.times.last(), Some(&1.0));
    for (i, &t) in result.times.iter().enumerate() {
        let x = 1.0 + t;
        assert!((column("y[1]")[i] - 5.0 * x).abs() < 1e-8);
        assert!((column("y[2]")[i] - (x * x * x + 2.0 * t)).abs() < 1e-8);
        assert!((column("v[1]")[i] - 5.0).abs() < 1e-8);
        assert!((column("v[2]")[i] - (3.0 * x * x + 2.0)).abs() < 1e-8);
    }
}
