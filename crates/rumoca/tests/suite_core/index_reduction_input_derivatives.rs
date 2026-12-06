//! Index reduction that differentiates an input reads it from a derivative
//! input `der(u)`, as OpenModelica's `--fmiInputDerivatives` exports it.
//!
//! `H = Hset` fixes the level by an input, while the balance reads `der(A)`
//! with `A` a function of `H`: reducing the index needs `der(Hset)`, which the
//! environment supplies. This is the shape of a channel whose boundary level
//! is given.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model InputDerivative
  Real H(start = 1);
  Real A;
  Real Qout;
  input Real q = 1;
  input Real Hset = 2;
equation
  A = (0.5 * H + 3) * H;
  der(A) = q - Qout;
  H = Hset;
end InputDerivative;
"#;

/// With the inputs held at their defaults the derivative input is zero:
/// `H = 2`, `A = 8` and `Qout = q = 1`.
#[test]
fn a_level_fixed_by_an_input_is_not_a_state() {
    let compiled = Compiler::new()
        .model("InputDerivative")
        .compile_str(SOURCE, "input_derivative.mo")
        .unwrap();
    for solver_mode in [SimSolverMode::Bdf, SimSolverMode::RkLike] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 1.0,
                dt: Some(0.1),
                solver_mode,
                ..Default::default()
            },
        )
        .unwrap_or_else(|error| panic!("{solver_mode:?}: {error}"));
        let column = |name: &str| {
            let index = result.names.iter().position(|n| n == name).unwrap();
            &result.data[index]
        };
        for (name, expected) in [("H", 2.0), ("A", 8.0), ("Qout", 1.0)] {
            for &actual in column(name) {
                assert!(
                    (actual - expected).abs() < 1e-6,
                    "{solver_mode:?}: {name} = {actual}, expected {expected}"
                );
            }
        }
    }
}

/// The formal-derivative recovery differentiates `Q[1] = qin`, and `qin` has
/// no derivative input (the reduction of the level constraint does not read
/// it). The input stays undifferentiable there: the model is refused, not
/// differentiated through a derivative input that does not exist.
#[test]
fn an_input_without_a_derivative_input_stays_undifferentiable() {
    let source = r#"
model PartlyDifferentiatedChannel
  parameter Integer n = 3;
  Real H[n](each start = 1);
  Real A[n];
  Real Q[n + 1](each start = 0);
  input Real qin = 1;
  input Real Hset = 2;
equation
  A = (0.5 * H .+ 3) .* H;
  for i in 1:n loop
    der(A[i]) = Q[i] - Q[i + 1];
  end for;
  for i in 2:n loop
    der(Q[i]) = H[i - 1] - H[i] - Q[i];
  end for;
  Q[1] = qin;
  H[n] = Hset;
end PartlyDifferentiatedChannel;
"#;
    let compiled = Compiler::new()
        .model("PartlyDifferentiatedChannel")
        .compile_str(source, "partly_differentiated_channel.mo")
        .unwrap();
    let error = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.1,
            ..Default::default()
        },
    )
    .expect_err("an array of which only some elements are differentiated stays singular");
    assert!(error.to_string().contains("singular"), "{error}");
}
