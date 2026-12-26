//! FLAT-C09. The two host inputs are supplied at initialization and survive
//! replay through checked DAE and Solve declarations.

use rumoca_compile::Session;
use rumoca_sim::{SimOptions, simulate_dae};
use rumoca_solver::SimExecutionPolicy;

const SOURCE: &str = r#"
model SeedChoice
  impure function draw
    output Integer answer;
    external "C" answer = ModelicaRandom_automaticGlobalSeed(0.0);
  end draw;
  parameter Integer fixedValue = 713;
  parameter Boolean automatic = false;
  parameter Integer chosen(fixed=false);
  parameter Integer another(fixed=false);
  Real observed = chosen+time;
  Real other = another+time;
initial equation
  chosen = if automatic then draw() else fixedValue;
  another = draw();
end SeedChoice;
"#;

fn milliseconds() -> u128 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_millis()
}

#[test]
fn host_parameters_are_stable_inside_one_initialization_and_follow_the_guard() {
    let mut session = Session::default();
    session.add_document("SeedChoice.mo", SOURCE).unwrap();
    let model = session.compile_model("SeedChoice").unwrap();
    assert_eq!(model.flat.initialization_inputs.len(), 2);
    assert!(!model.flat.has_unbound_fixed_parameters());
    let encoded = serde_json::to_string(&model.dae).unwrap();
    let dae: rumoca_ir_dae::Dae = serde_json::from_str(&encoded).unwrap();
    let problem = rumoca_sim::lower_solve_problem(&dae).unwrap();
    let inputs = problem
        .solve_layout
        .variable_declarations
        .iter()
        .filter_map(|declaration| declaration.initialization_input())
        .collect::<Vec<_>>();
    assert_eq!(inputs.len(), 2);
    assert_ne!(inputs[0], inputs[1]);
    for execution_policy in [SimExecutionPolicy::Interpreter, SimExecutionPolicy::Auto] {
        for automatic in [false, true] {
            let before = milliseconds();
            let result = simulate_dae(
                &dae,
                &SimOptions {
                    t_end: 1.0,
                    dt: Some(0.5),
                    execution_policy,
                    param_overrides: vec![("automatic".into(), f64::from(automatic))],
                    ..SimOptions::default()
                },
            )
            .unwrap();
            let after = milliseconds();
            let column = |name| &result.data[result.names.iter().position(|n| n == name).unwrap()];
            let observed = column("observed");
            let other = column("other");
            let seed = other[0];
            // Invert the MSL formula modulo 2^32. Compare the recovered time
            // to the interval containing the actual call, including midnight.
            let sample = (seed as i32 as u32)
                .wrapping_sub(1)
                .wrapping_sub(std::process::id().wrapping_mul(6007));
            let day = 86_400_000;
            let elapsed = (u128::from(sample) + day - before % day) % day;
            assert!(
                u128::from(sample) < day && elapsed <= after - before,
                "seed {seed} implies {sample} ms outside [{before}, {after}]"
            );
            for (index, &time) in result.times.iter().enumerate() {
                assert_eq!(other[index], seed + time);
                assert_eq!(observed[index], if automatic { seed } else { 713.0 } + time);
            }
        }
    }
}

#[test]
fn only_the_declared_initialization_interface_gets_host_parameters() {
    for (before, after) in [
        ("impure function", "function"),
        ("(0.0);", "(1.0);"),
        ("(0.0);", "(0.0) annotation(Library=\"other\");"),
        ("ModelicaRandom_automaticGlobalSeed", "other"),
    ] {
        let mut session = Session::default();
        session
            .add_document("SeedChoice.mo", &SOURCE.replace(before, after))
            .unwrap();
        let flat = session
            .compile_model_flat_strict_reachable_uncached_with_recovery("SeedChoice")
            .unwrap();
        assert!(flat.initialization_inputs.is_empty());
        assert!(
            flat.functions
                .values()
                .any(|function| function.external.is_some())
        );
    }
}
