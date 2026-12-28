//! A source when-equation fixes the target even if its right-hand side
//! is another discrete Real that already has a definition.

use rumoca::Compiler;
use rumoca_ir_dae as dae;
use rumoca_phase_structural::CausalDiscretePlan;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
model BranchCopy
  discrete Real saved(start=0, fixed=true);
  discrete Real held(start=0, fixed=true);
  Real x(start=0, fixed=true);
equation
  der(x) = 1;
  when time >= 0.25 then
    held = 2;
  end when;
  when sample(0.5, 0.5) then
    if time < 0.75 then
      saved = held;
    else
      saved = 4;
    end if;
  end when;
end BranchCopy;
"#;

fn encoded() -> serde_json::Value {
    let compiled = Compiler::new()
        .model("BranchCopy")
        .compile_str(SOURCE, "BranchCopy.mo")
        .expect("conditional discrete assignments compile");
    serde_json::to_value(&*compiled.dae).unwrap()
}

#[test]
fn guarded_alias_keeps_the_source_target_across_replay_and_state_selection() {
    let model: dae::Dae = serde_json::from_value(encoded()).unwrap();
    model.inspect(|view| {
        let plan = CausalDiscretePlan::derive(view).unwrap();
        let targets: Vec<_> = (0..view.discrete_real_equation_count())
            .map(|index| {
                let assignment = view.discrete_real_equation(index).unwrap();
                assert!(assignment.assignment_target().is_some());
                let row = plan.discrete_real_definition(index).unwrap();
                view.variable(row.target().into()).unwrap().name().as_str()
            })
            .collect();
        assert_eq!(targets.iter().filter(|&&name| name == "saved").count(), 2);
        assert_eq!(targets.iter().filter(|&&name| name == "held").count(), 1);
    });
    let result = simulate_dae_with_diagnostics(
        &model,
        &SimOptions {
            t_end: 1.25,
            dt: Some(0.125),
            ..SimOptions::default()
        },
    )
    .unwrap();
    let i = result
        .names
        .iter()
        .position(|name| name == "saved")
        .unwrap();
    for (at, expected) in [(0.125, 0.), (0.625, 2.), (1.125, 4.)] {
        let point = result
            .times
            .iter()
            .position(|&t| (t - at).abs() < 1e-9)
            .unwrap();
        assert_eq!(result.data[i][point], expected);
    }
}

#[test]
fn a_replayed_assignment_cannot_substitute_another_target() {
    let mut wire = encoded();
    let rows = wire["storage"]["discrete_real_equations"]
        .as_array_mut()
        .unwrap();
    let target = rows[0]["activation"]["when_assignment"]["target"].clone();
    let other = rows
        .iter_mut()
        .find(|r| r["activation"]["when_assignment"]["target"] != target)
        .unwrap();
    other["activation"]["when_assignment"]["target"] = target;
    let error = serde_json::from_value::<dae::Dae>(wire).unwrap_err();
    assert!(
        error.to_string().contains("discrete Real target"),
        "{error}"
    );
}
