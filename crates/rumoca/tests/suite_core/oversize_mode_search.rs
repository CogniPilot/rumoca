//! ME-EVENT-008. Two switching relations exchange their sides after
//! t = 0.5. The joint mode settles the exchange only if every neighbor
//! reading those coordinates also agrees with it.
use rumoca_compile::Session;
use rumoca_ir_solve::EventIterationSchedule;
use rumoca_sim::{SimExecutionPolicy, SimOptions, simulate_dae_with_diagnostics};
use std::fmt::Write;

fn swap_cycle(relations: usize, last_threshold: i32) -> String {
    let mut guards = String::new();
    for i in 3..relations {
        let y = if i % 2 == 0 { "y2" } else { "y1" };
        writeln!(guards, "  Boolean c{i} = {y} > {i};").unwrap();
    }
    format!(
        r#"
model SwapCycle
  Real x(start=0,fixed=true);
  Boolean b1,b2;
  Real y1,y2;
{guards}  Boolean lastGuard = y2 > {last_threshold};
equation
  der(x) = 1;
  y1 = if x < 0.5 then 1 else (if b2 then 1 else -1);
  y2 = if x < 0.5 then -1 else (if b1 then 1 else -1);
  b1 = y1 > 0;
  b2 = y2 > 0;
end SwapCycle;
"#
    )
}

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

fn assert_settles(relations: usize, last_threshold: i32, last_value: f64) {
    let source = swap_cycle(relations, last_threshold);
    for policy in [SimExecutionPolicy::Interpreter, SimExecutionPolicy::Auto] {
        let result = simulate(&source, policy).unwrap();
        assert_eq!(result.times.last().copied(), Some(1.0));
        let check = |name: &str, expected| {
            let index = result.names.iter().position(|n| n == name).unwrap();
            assert_eq!(result.data[index].last().copied(), Some(expected), "{name}");
        };
        check("b1", 0.0);
        check("b2", 0.0);
        for i in 3..relations {
            check(&format!("c{i}"), 0.0);
        }
        check("lastGuard", last_value);
    }
}

#[test]
fn a_consistent_first_mode_settles_the_whole_neighborhood() {
    let limit = EventIterationSchedule::standard().mode_search_relations();
    assert_settles(limit + 1, 12, 0.0);
}

#[test]
fn ten_relations_can_settle_in_a_nonzero_mode() {
    assert_settles(10, -12, 1.0);
}

#[test]
fn a_joint_mode_can_resolve_fourteen_relations_after_the_first_mode_fails() {
    assert_settles(14, -12, 1.0);
}

#[test]
fn disagreement_even_outside_the_cycle_cannot_license_a_surface_settle() {
    let limit = EventIterationSchedule::standard().mode_search_relations();
    let source = swap_cycle(limit + 1, -12);
    for policy in [SimExecutionPolicy::Interpreter, SimExecutionPolicy::Auto] {
        let error = simulate(&source, policy).expect_err("the final side disagrees");
        assert!(
            error.contains("mode search") && error.contains("cannot cover"),
            "{error}"
        );
    }
}
