//! ME-EVENT-008. Two switching relations exchange their sides after
//! t = 0.5. Four more read the same coordinates. The first joint mode
//! settles the exchange only if every neighbor also agrees with it.
use rumoca_compile::Session;
use rumoca_sim::{SimExecutionPolicy, SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model SwapCycle
  Real x(start=0,fixed=true);
  Boolean b1,b2,c1,c2,c3,c4;
  Real y1,y2;
equation
  der(x) = 1;
  y1 = if x < 0.5 then 1 else (if b2 then 1 else -1);
  y2 = if x < 0.5 then -1 else (if b1 then 1 else -1);
  b1 = y1 > 0;
  b2 = y2 > 0;
  c1 = y1 > 9;
  c2 = y1 > 10;
  c3 = y2 > 11;
  c4 = y2 > 12;
end SwapCycle;
"#;

fn simulate(source: &str, policy: SimExecutionPolicy) -> Result<rumoca_sim::SimResult, String> {
    let mut session = Session::default();
    session.add_document("SwapCycle.mo", source).unwrap();
    let model = session.compile_model("SwapCycle").unwrap();
    simulate_dae_with_diagnostics(
        &model.dae,
        &SimOptions {
            t_end: 1.0,
            execution_policy: policy,
            ..Default::default()
        },
    )
    .map_err(|error| error.to_string())
}

#[test]
fn a_consistent_first_mode_settles_the_whole_neighborhood() {
    for policy in [SimExecutionPolicy::Interpreter, SimExecutionPolicy::Auto] {
        let result = simulate(SOURCE, policy).unwrap();
        assert_eq!(result.times.last().copied(), Some(1.0));
        for name in ["b1", "b2", "c1", "c2", "c3", "c4"] {
            let index = result.names.iter().position(|n| n == name).unwrap();
            assert_eq!(result.data[index].last().copied(), Some(0.0), "{name}");
        }
    }
}

#[test]
fn disagreement_even_outside_the_cycle_cannot_license_a_surface_settle() {
    let source = SOURCE.replace("y2 > 12", "y2 > -12");
    for policy in [SimExecutionPolicy::Interpreter, SimExecutionPolicy::Auto] {
        let error = simulate(&source, policy).expect_err("the sixth side disagrees");
        assert!(
            error.contains("mode search") && error.contains("cannot cover"),
            "{error}"
        );
    }
}
