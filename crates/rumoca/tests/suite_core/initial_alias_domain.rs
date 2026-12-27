//! MLS §8.6: a fixed alias determines the coordinate before dependent evaluation.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model InitialAliasDomain
  Real a;
  Real b(start=0.6, fixed=true);
  Real g;
equation
  a = b;
  g = -1/a;
  der(a) = g;
end InitialAliasDomain;
"#;

fn check_initial_alias(solver_mode: SimSolverMode) {
    let compiled = Compiler::new()
        .model("InitialAliasDomain")
        .compile_str(SOURCE, "initial_alias_domain.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.001,
            dt: Some(0.0001),
            rtol: 1e-6,
            atol: 1e-6,
            solver_mode,
            ..SimOptions::default()
        },
    )
    .unwrap();
    for name in ["a", "b"] {
        let values = &result.data[result.names.iter().position(|n| n == name).unwrap()];
        assert_eq!(values[0], 0.6, "the fixed alias owns the initial value");
        assert!(values.iter().all(|value| value.is_finite()));
    }
    assert_eq!(*result.times.last().unwrap(), 0.001);
}

#[test]
fn bdf_fixed_alias_precedes_domain_restricted_algebraic() {
    check_initial_alias(SimSolverMode::Bdf);
}

#[test]
fn rk_fixed_alias_precedes_domain_restricted_algebraic() {
    check_initial_alias(SimSolverMode::RkLike);
}

#[test]
fn preferred_coordinate_uses_the_initial_equation_before_evaluating_its_logarithm() {
    let source = r#"
    model ConstrainedPressure
      parameter Real p0 = 2;
      Real p(stateSelect=StateSelect.prefer);
      Real d;
      Real m(start=1);
    initial equation
      p = p0;
    equation
      d = log(p);
      m = 3*d;
      der(m) = 1;
    end ConstrainedPressure;
    "#;
    for equation in ["p = p0", "p0 = p"] {
        let compiled = Compiler::new()
            .model("ConstrainedPressure")
            .compile_str(
                &source.replace("p = p0", equation),
                "ConstrainedPressure.mo",
            )
            .unwrap();
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 0.1,
                dt: Some(0.01),
                ..Default::default()
            },
        )
        .unwrap();
        assert_eq!(result.n_states, 1);
        let p = result.names.iter().position(|name| name == "p").unwrap();
        assert_eq!(p, 0, "the preferred coordinate must be retained");
        assert!((result.data[p][0] - 2.0).abs() < 1e-9);
        for (time, actual) in result.times.iter().zip(&result.data[p]) {
            assert!((actual - 2.0 * (time / 3.0).exp()).abs() < 1e-5);
        }
    }
}

#[test]
fn an_unfixed_alias_start_seeds_the_state_without_pinning_it() {
    let source = r#"
    model SignedGuess
      Real x(stateSelect=StateSelect.prefer);
      Real a;
      Real b(start=-4);
    initial equation
      (if x < 1 then 1 else x) = 5;
    equation
      der(x) = -x;
      a = x;
      b = -a;
    end SignedGuess;
    "#;
    let compiled = Compiler::new()
        .model("SignedGuess")
        .compile_str(source, "signed_guess.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.001,
            ..SimOptions::default()
        },
    )
    .expect("a signed guess leaves the constant branch before projection");
    for (name, expected) in [("x", 5.0), ("a", 5.0), ("b", -5.0)] {
        let column = result.names.iter().position(|n| n == name).unwrap();
        assert!((result.data[column][0] - expected).abs() < 1e-9);
    }
}

#[test]
fn a_preferred_coordinate_borrows_an_alias_guess_for_formal_selection() {
    let source = r#"
    model AliasTrial
      Real p(stateSelect=StateSelect.prefer);
      Real q(start=2);
      Real d;
      Real m(start=1);
    initial equation
      p*p = 9;
    equation
      p = q;
      d = log(p);
      m = 3*d;
      der(m) = 1;
    end AliasTrial;
    "#;
    let compiled = Compiler::new()
        .model("AliasTrial")
        .compile_str(source, "AliasTrial.mo")
        .unwrap();
    let withheld = rumoca_phase_solve::withheld_state_preferences(&compiled.dae).unwrap();
    assert!(withheld.is_empty(), "{withheld:?}");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.01,
            dt: Some(0.001),
            ..Default::default()
        },
    )
    .unwrap();
    assert_eq!(result.names[0], "p");
    assert!((result.data[0][0] - 3.0).abs() < 1e-6);
}

#[test]
fn a_signed_identity_uses_the_current_parameter_value_only_for_the_start_guess() {
    use rumoca_ir_solve::ScalarSlot;
    let source = r#"
    model GainTrial
      parameter Real k=1;
      Real x;
      Real y(start=4);
    equation
      der(x) = -x;
      y = x / k;
    end GainTrial;
    "#;
    for equation in ["x / k", "x * k", "k * x"] {
        let compiled = Compiler::new()
            .model("GainTrial")
            .compile_str(&source.replace("x / k", equation), "GainTrial.mo")
            .unwrap();
        for (k, expected) in [
            (1.0, 4.0),
            (-1.0, -4.0),
            (2.0, 0.0),
            (1.0 + f64::EPSILON, 0.0),
        ] {
            let overrides = std::collections::HashMap::from([("k".to_owned(), k)]);
            let lowered =
                rumoca_phase_solve::lower_solve_model(&compiled.dae, &overrides, |_| {}).unwrap();
            let model = lowered.model();
            let Some(ScalarSlot::Y { index, .. }) = model.problem.layout.binding("x") else {
                panic!("missing state x")
            };
            assert_eq!(
                model.initial_y.value(index),
                Some(expected),
                "{equation}, k={k}"
            );
        }
    }
}
