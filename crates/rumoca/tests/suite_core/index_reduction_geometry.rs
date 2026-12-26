use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

#[test]
fn atan_and_tanh_constraints_preserve_velocity_and_acceleration() {
    for function in ["atan", "tanh"] {
        let source = format!(
            r#"
model Curved
  Real h(start=0.5, fixed=true, stateSelect=StateSelect.always);
  Real v(start=-1, fixed=true, stateSelect=StateSelect.always);
  Real y;
  Real rate;
  Real acceleration;
equation
  der(h) = v;
  der(v) = 1;
  y = {function}(h);
  rate = der(y);
  acceleration = der(rate);
end Curved;
"#
        );
        let compiled = Compiler::new()
            .model("Curved")
            .compile_str(&source, "Curved.mo")
            .unwrap();
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 0.5,
                dt: Some(0.05),
                ..Default::default()
            },
        )
        .unwrap();
        for (row, &time) in result.times.iter().enumerate() {
            let v = time - 1.0;
            let h = 0.5 * v * v;
            let (rate, acceleration) = if function == "atan" {
                let g = 1.0 / (1.0 + h * h);
                (v * g, g - 2.0 * h * (v * g).powi(2))
            } else {
                let g = 1.0 / h.cosh().powi(2);
                (v * g, g - 2.0 * h.tanh() * v * v * g)
            };
            for (name, expected) in [("rate", rate), ("acceleration", acceleration)] {
                let column = result.names.iter().position(|n| n == name).unwrap();
                let actual = result.data[column][row];
                assert!(
                    (actual - expected).abs() < 1e-4,
                    "{function} {name} at {time}: {actual} != {expected}"
                );
            }
        }
    }
}

#[test]
fn clipped_argument_has_zero_rate_outside_both_active_branches() {
    let source = r#"
model Clipped
  Real h(start=0, fixed=true);
  Real z;
  Real r;
  Real f;
  Real rate;
equation
  der(h) = 1;
  z = if h < 0.2 then 0.2 elseif h > 0.8 then 0.8 else h;
  r = atan(z);
  f = tanh(z-1);
  rate = if h < 0.5 then der(r) else der(f);
end Clipped;
"#;
    let compiled = Compiler::new()
        .model("Clipped")
        .compile_str(source, "Clipped.mo")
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
    let column = result.names.iter().position(|n| n == "rate").unwrap();
    for (time, expected) in [
        (0.1, 0.0),
        (0.3, 1.0 / 1.09),
        (0.6, 1.0 / 0.4_f64.cosh().powi(2)),
        (0.9, 0.0),
    ] {
        let row = result
            .times
            .iter()
            .position(|t| (t - time).abs() < 1e-8)
            .unwrap();
        let actual = result.data[column][row];
        assert!(
            (actual - expected).abs() < 1e-6,
            "rate at {time}: {actual} != {expected}"
        );
    }
}

#[test]
fn atan2_constraint_preserves_angular_acceleration() {
    check_angular_motion(0.0, false);
}

#[test]
fn atan2_constraint_differentiates_both_changing_arguments() {
    check_angular_motion(1.0, false);
}

#[test]
fn atan2_constraint_rejects_singular_initial_orientation() {
    let source = include_str!("../fixtures/index_reduction/Atan2Constraint.mo")
        .replace("start={1,0}", "start={0,0}")
        .replace("q[1] = 1", "q[1] = 0");
    let compiled = Compiler::new()
        .model("Atan2Constraint")
        .compile_str(&source, "singular_atan2.mo")
        .unwrap();
    for solver_mode in [SimSolverMode::Bdf, SimSolverMode::RkLike] {
        simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                solver_mode,
                t_end: 0.1,
                ..Default::default()
            },
        )
        .expect_err("the angular derivative is undefined when both arguments vanish");
    }
}

fn check_angular_motion(speed: f64, observed: bool) {
    let mut source = include_str!("../fixtures/index_reduction/Atan2Constraint.mo")
        .replace("radialSpeed = 0", &format!("radialSpeed = {speed}"));
    if observed {
        source = source
            .replace("Real force;", "Real observed[2]; Real force;")
            .replace(
                "0 = atan2(q[2],q[1])-time;",
                "observed = 2*q; 0 = atan2(observed[2],observed[1])-time;",
            );
    }
    let compiled = Compiler::new()
        .model("Atan2Constraint")
        .compile_str(&source, "Atan2Constraint.mo")
        .unwrap();
    for solver_mode in [SimSolverMode::Bdf, SimSolverMode::RkLike] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                solver_mode,
                t_end: 0.1,
                dt: Some(0.01),
                ..Default::default()
            },
        )
        .unwrap();
        for (row, &time) in result.times.iter().enumerate() {
            let radius = 1.0 + speed * time;
            let tangent = time.tan();
            let secant_squared = 1.0 / time.cos().powi(2);
            let mut expected = vec![
                ("q[1]", radius),
                ("q[2]", radius * tangent),
                ("v[1]", speed),
                ("v[2]", speed * tangent + radius * secant_squared),
                ("force", 2.0 * secant_squared * (speed + radius * tangent)),
            ];
            if observed {
                expected.extend([
                    ("observed[1]", 2.0 * radius),
                    ("observed[2]", 2.0 * radius * tangent),
                ]);
            }
            for (name, expected) in expected {
                let column = result.names.iter().position(|n| n == name).unwrap();
                let actual = result.data[column][row];
                assert!(
                    (actual - expected).abs() < 1e-6,
                    "{name} at {time}, speed {speed}, {solver_mode:?}: {actual} != {expected}"
                );
            }
        }
    }
}

#[test]
fn atan2_constraint_through_one_observed_state_tensor() {
    check_angular_motion(0.0, true);
    check_angular_motion(1.0, true);
}

#[test]
fn invariant_observation_keeps_its_exact_causal_value() {
    for sign in ["", "-"] {
        let source = format!(
            "model InvariantObservation
             parameter Real p=2;
             Real x(start=2,fixed=true);
             Real velocity;
             Real offset;
             equation
             offset={sign}(p+p);
             der(x)=velocity;
             x*x={sign}offset;
             end InvariantObservation;"
        );
        let compiled = Compiler::new()
            .model("InvariantObservation")
            .compile_str(&source, "InvariantObservation.mo")
            .unwrap();
        for solver_mode in [SimSolverMode::Bdf, SimSolverMode::RkLike] {
            let result = simulate_dae_with_diagnostics(
                &compiled.dae,
                &SimOptions {
                    solver_mode,
                    t_end: 0.1,
                    ..Default::default()
                },
            )
            .unwrap();
            for (name, value) in [
                ("x", 2.0),
                ("velocity", 0.0),
                ("offset", if sign.is_empty() { 4.0 } else { -4.0 }),
            ] {
                let column = result.names.iter().position(|n| n == name).unwrap();
                assert!(
                    result.data[column]
                        .iter()
                        .all(|actual| (actual - value).abs() < 1e-9),
                    "{name} must retain its exact invariant value"
                );
            }
        }
    }
}
