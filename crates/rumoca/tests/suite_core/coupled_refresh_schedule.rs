use rumoca::Compiler;
use rumoca_ir_solve::RefreshStage;
use rumoca_sim::{
    SimOptions, SimSolverMode, lower_dae_for_simulation, simulate_dae_with_diagnostics,
};
use rumoca_solver::SimExecutionPolicy;

const SOURCE: &str = r#"
model CoupledRefresh
  Real x(start=1, fixed=true);
  Real input_value;
  Real a;
  Real b;
  Real sum_value;
  Real result;
equation
  der(x) = -x;
  input_value = sin(x);
  a = input_value + b;
  b = 0.25*a;
  sum_value = a + b;
  result = sum_value + cos(x);
end CoupledRefresh;
"#;

const AFFINE_SOURCE: &str = r#"
package BlockAffine
  function transform
    input Real R[2,2];
    input Real v[2];
    output Real w[2];
  algorithm
    w := transpose(R)*v;
    annotation(Inline=false);
  end transform;
  model Probe
    Real x(start=1, fixed=true);
    Real a[2];
    Real b[2];
    Real R[2,2];
  equation
    der(x) = -x;
    R = [x,0;0,2];
    a = transform(R,b) + {x,1};
    b = {0.25*a[1],0.125*a[2]};
  end Probe;
end BlockAffine;
"#;

/// Two equal models with the unknowns `a` and `f` in one linear block. `half`
/// divides an array, which has no affinity rule. `InBlock` calls it in a row of
/// the block and `OwnVariable` outside it, both with an argument that reads
/// only the state. `OfUnknown` calls it with an unknown of the block, and
/// `Checked` is `InBlock` with a function that asserts its input.
const KNOWN_CALL_SOURCE: &str = r#"
package KnownCall
  function half
    input Real r[2];
    output Real g[2];
  algorithm
    g := r/2;
    annotation(Inline=false);
  end half;
  model InBlock
    Real x(start=1, fixed=true);
    Real r[2] = {x,1};
    Real a[2];
    Real f[2];
  equation
    der(x) = -a[1];
    a = {1,2} - x*f;
    f = a - half(r);
  end InBlock;
  model OwnVariable
    Real x(start=1, fixed=true);
    Real r[2] = {x,1};
    Real a[2];
    Real f[2];
    Real g[2] = half(r);
  equation
    der(x) = -a[1];
    a = {1,2} - x*f;
    f = a - g;
  end OwnVariable;
  function checkedHalf
    input Real r[2];
    output Real g[2];
  algorithm
    assert(r[1] > 0.5, "checkedHalf needs r[1] > 0.5");
    g := r/2;
    annotation(Inline=false);
  end checkedHalf;
  model Checked
    Real x(start=1, fixed=true);
    Real r[2] = {x,1};
    Real a[2];
    Real f[2];
  equation
    der(x) = -a[1];
    a = {1,2} - x*f;
    f = a - checkedHalf(r);
  end Checked;
  model OfUnknown
    Real x(start=1, fixed=true);
    Real a[2];
    Real f[2];
  equation
    der(x) = -a[1];
    a = {1,2} - x*f;
    f = a - half(a);
  end OfUnknown;
end KnownCall;
"#;

const ZERO_SOURCE: &str = r#"
model ZeroRefresh
  connector Port
    Real driven[3];
    flow Real force[3](start={7,11,13});
  end Port;
  Port port;
  Real x(start=1, fixed=true);
equation
  port.driven = {x,2*x,3*x};
  der(x) = -x + sum(port.force);
end ZeroRefresh;
"#;

#[test]
fn zero_array_equation_issues_complete_seeds_and_rejects_forged_wire() {
    let compiled = Compiler::new()
        .model("ZeroRefresh")
        .compile_str(ZERO_SOURCE, "zero_refresh.mo")
        .unwrap();
    let model = lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
    let plan = model.problem.continuous.refresh_owners.algebraic();
    for name in ["port.force[1]", "port.force[2]", "port.force[3]"] {
        let row = plan
            .causal_rows()
            .iter()
            .find(|row| model.problem.solver_name(row.target_index()).unwrap() == name)
            .unwrap_or_else(|| panic!("{name} must have a causal assignment"));
        assert!(row.direct_assignment_certified());
        assert!(matches!(
            row.assignment_shape(),
            Some(rumoca_ir_solve::TargetAssignmentShape::Zero { .. })
        ));
    }
    let mut wire = serde_json::to_value(rumoca_sim::solve_model_wire(&model).unwrap()).unwrap();
    let bytes = serde_json::to_vec(&wire).unwrap();
    rumoca_sim::deserialize_solve_model(&mut serde_json::Deserializer::from_slice(&bytes)).unwrap();
    let rows = wire["problem"]["continuous"]["refresh_owners"]["algebraic"]["rows"]
        .as_array_mut()
        .unwrap();
    let shape = rows
        .iter_mut()
        .find_map(|row| row["assignment_shape"].get_mut("Zero"))
        .unwrap();
    shape["expr_eval_len"] = serde_json::json!(0);
    let forged = serde_json::to_vec(&wire).unwrap();
    assert!(
        rumoca_sim::deserialize_solve_model(&mut serde_json::Deserializer::from_slice(&forged))
            .is_err()
    );
}

#[test]
fn zero_array_equation_preserves_all_analytic_channels() {
    let compiled = Compiler::new()
        .model("ZeroRefresh")
        .compile_str(ZERO_SOURCE, "zero_refresh.mo")
        .unwrap();
    for (solver_mode, execution_policy) in [
        (SimSolverMode::Bdf, SimExecutionPolicy::Auto),
        (SimSolverMode::Bdf, SimExecutionPolicy::Interpreter),
        (SimSolverMode::RkLike, SimExecutionPolicy::Auto),
        (SimSolverMode::RkLike, SimExecutionPolicy::Interpreter),
    ] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 0.1,
                dt: Some(0.01),
                rtol: 1e-8,
                atol: 1e-8,
                solver_mode,
                execution_policy,
                ..Default::default()
            },
        )
        .unwrap();
        assert_eq!(result.names.len(), 7);
        for (row, &time) in result.times.iter().enumerate() {
            let x = (-time).exp();
            for (name, expected) in [
                ("x", x),
                ("port.force[1]", 0.0),
                ("port.force[2]", 0.0),
                ("port.force[3]", 0.0),
                ("port.driven[1]", x),
                ("port.driven[2]", 2.0 * x),
                ("port.driven[3]", 3.0 * x),
            ] {
                let column = result.names.iter().position(|value| value == name).unwrap();
                assert!(
                    (result.data[column][row] - expected).abs() < 1e-6,
                    "{solver_mode:?}/{execution_policy:?}: {name}({time})"
                );
            }
        }
    }
}

#[test]
fn state_dependent_tensor_coefficients_issue_block_affinity() {
    let compiled = Compiler::new()
        .model("BlockAffine.Probe")
        .compile_str(AFFINE_SOURCE, "block_affine.mo")
        .unwrap();
    let model = lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
    let coupled = model
        .problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
        .iter()
        .enumerate()
        .filter(|(_, block)| block.y_indices.len() > 1)
        .collect::<Vec<_>>();
    assert!(!coupled.is_empty());
    for (index, _) in coupled {
        assert!(
            model
                .problem
                .continuous
                .refresh_owners
                .algebraic_projection_block_is_affine(index)
        );
    }
}

/// Whether each block of more than one unknown is certified affine.
fn coupled_block_flags(source: &str, model: &str) -> Vec<bool> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, "known_call.mo")
        .unwrap();
    let model = lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
    let continuous = &model.problem.continuous;
    continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks()
        .iter()
        .enumerate()
        .filter(|(_, block)| block.y_indices.len() > 1)
        .map(|(index, _)| {
            continuous
                .refresh_owners
                .algebraic_projection_block_is_affine(index)
        })
        .collect()
}

#[test]
fn a_call_with_known_arguments_is_a_coefficient_of_its_block() {
    let in_block = coupled_block_flags(KNOWN_CALL_SOURCE, "KnownCall.InBlock");
    assert!(!in_block.is_empty() && in_block.iter().all(|&affine| affine));
    assert_eq!(
        in_block,
        coupled_block_flags(KNOWN_CALL_SOURCE, "KnownCall.OwnVariable")
    );
    let of_unknown = coupled_block_flags(KNOWN_CALL_SOURCE, "KnownCall.OfUnknown");
    assert!(!of_unknown.is_empty() && of_unknown.iter().all(|&affine| !affine));
}

#[test]
fn a_coefficient_call_still_checks_its_assertion() {
    let flags = coupled_block_flags(KNOWN_CALL_SOURCE, "KnownCall.Checked");
    assert!(!flags.is_empty() && flags.iter().all(|&affine| affine));
    let compiled = Compiler::new()
        .model("KnownCall.Checked")
        .compile_str(KNOWN_CALL_SOURCE, "known_call.mo")
        .unwrap();
    let run = |t_end: f64| {
        simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end,
                dt: Some(0.05),
                ..Default::default()
            },
        )
    };
    // x falls from 1 and passes 0.5 between the two end times.
    let result = run(0.4).unwrap();
    let x = result.names.iter().position(|name| name == "x").unwrap();
    assert!(result.data[x].iter().all(|&value| value > 0.5));
    let error = run(2.0).expect_err("the assertion must stop the run");
    assert!(
        format!("{error:?}").contains("checkedHalf needs r[1] > 0.5"),
        "{error:?}"
    );
}

#[test]
fn a_call_with_known_arguments_keeps_the_solution() {
    let run = |model: &str| {
        let compiled = Compiler::new()
            .model(model)
            .compile_str(KNOWN_CALL_SOURCE, "known_call.mo")
            .unwrap();
        simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 0.5,
                dt: Some(0.05),
                rtol: 1e-9,
                atol: 1e-9,
                ..Default::default()
            },
        )
        .unwrap()
    };
    let (in_block, own_variable) = (run("KnownCall.InBlock"), run("KnownCall.OwnVariable"));
    let at = |result: &rumoca_sim::SimResult, name: &str, row: usize| {
        let column = result.names.iter().position(|value| value == name).unwrap();
        result.data[column][row]
    };
    assert_eq!(in_block.times, own_variable.times);
    for row in 0..in_block.times.len() {
        let x = at(&in_block, "x", row);
        // a = c - x*(a - r/2), for c = {1, 2} and r = {x, 1}.
        for (index, c, r) in [(1, 1.0, x), (2, 2.0, 1.0)] {
            let a = (c + x * r / 2.0) / (1.0 + x);
            for (name, expected) in [
                (format!("a[{index}]"), a),
                (format!("f[{index}]"), a - r / 2.0),
            ] {
                let actual = at(&in_block, &name, row);
                assert!(
                    (actual - expected).abs() < 1e-9,
                    "{name} = {actual}, expected {expected}"
                );
                assert!((actual - at(&own_variable, &name, row)).abs() < 1e-8);
            }
        }
    }
}

#[test]
fn state_dependent_linear_tensor_solve_matches_all_analytic_channels() {
    let compiled = Compiler::new()
        .model("BlockAffine.Probe")
        .compile_str(AFFINE_SOURCE, "block_affine.mo")
        .unwrap();
    for (solver_mode, execution_policy) in [
        (SimSolverMode::Bdf, SimExecutionPolicy::Auto),
        (SimSolverMode::Bdf, SimExecutionPolicy::Interpreter),
        (SimSolverMode::RkLike, SimExecutionPolicy::Auto),
        (SimSolverMode::RkLike, SimExecutionPolicy::Interpreter),
    ] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 0.1,
                dt: Some(0.01),
                rtol: 1e-8,
                atol: 1e-8,
                solver_mode,
                execution_policy,
                ..Default::default()
            },
        )
        .unwrap();
        assert_eq!(result.names.len(), 9);
        for (row, &time) in result.times.iter().enumerate() {
            let x = (-time).exp();
            let a = x / (1.0 - 0.25 * x);
            for (name, expected) in [
                ("x", x),
                ("a[1]", a),
                ("a[2]", 4.0 / 3.0),
                ("b[1]", 0.25 * a),
                ("b[2]", 1.0 / 6.0),
                ("R[1,1]", x),
                ("R[1,2]", 0.0),
                ("R[2,1]", 0.0),
                ("R[2,2]", 2.0),
            ] {
                let column = result.names.iter().position(|value| value == name).unwrap();
                let actual = result.data[column][row];
                assert!(
                    (actual - expected).abs() < 1e-6,
                    "{solver_mode:?}/{execution_policy:?}: {name}({time}) = {actual}, expected {expected}"
                );
            }
        }
    }
}

#[test]
fn model_wire_rederives_block_affinity_without_a_wire_claim() {
    let compiled = Compiler::new()
        .model("BlockAffine.Probe")
        .compile_str(AFFINE_SOURCE, "block_affine.mo")
        .unwrap();
    let model = lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
    let wire = serde_json::to_value(rumoca_sim::solve_model_wire(&model).unwrap()).unwrap();
    let original = serde_json::to_vec(&wire).unwrap();
    let restored =
        rumoca_sim::deserialize_solve_model(&mut serde_json::Deserializer::from_slice(&original))
            .unwrap();
    for index in 0..model
        .problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .len()
    {
        assert_eq!(
            model
                .problem
                .continuous
                .refresh_owners
                .algebraic_projection_block_is_affine(index),
            restored
                .problem
                .continuous
                .refresh_owners
                .algebraic_projection_block_is_affine(index)
        );
    }
    super::record_output_dependencies::assert_owner_claims_are_derived(&wire, &model, &restored);
}

#[test]
fn coupled_refresh_projects_only_the_coupled_equations() {
    let compiled = Compiler::new()
        .model("CoupledRefresh")
        .compile_str(SOURCE, "coupled_refresh.mo")
        .unwrap();
    let model = lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
    let plan = model.problem.continuous.refresh_owners.algebraic();
    assert!(!plan.causal_solution_certified);
    let projected = plan
        .value_stages
        .iter()
        .filter_map(|stage| match stage {
            RefreshStage::ProjectionBlock { plan, .. } => Some(plan),
            _ => None,
        })
        .flat_map(|plan| plan.blocks.scalar_blocks())
        .flat_map(|block| &block.y_indices)
        .map(|&index| model.problem.solver_name(index).unwrap())
        .collect::<std::collections::BTreeSet<_>>();
    assert_eq!(
        projected,
        std::collections::BTreeSet::from(["a".to_owned(), "b".to_owned()])
    );
}

#[test]
fn coupled_refresh_preserves_values_before_and_after_the_coupled_solve() {
    let compiled = Compiler::new()
        .model("CoupledRefresh")
        .compile_str(SOURCE, "coupled_refresh.mo")
        .unwrap();
    for (solver_mode, execution_policy) in [
        (SimSolverMode::Bdf, SimExecutionPolicy::Auto),
        (SimSolverMode::Bdf, SimExecutionPolicy::Interpreter),
        (SimSolverMode::RkLike, SimExecutionPolicy::Auto),
        (SimSolverMode::RkLike, SimExecutionPolicy::Interpreter),
    ] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 0.1,
                dt: Some(0.01),
                solver_mode,
                execution_policy,
                ..Default::default()
            },
        )
        .unwrap();
        assert_eq!(result.names.len(), 6);
        for (index, &time) in result.times.iter().enumerate() {
            let x = (-time).exp();
            for (name, expected) in [
                ("x", x),
                ("input_value", x.sin()),
                ("a", 4.0 * x.sin() / 3.0),
                ("b", x.sin() / 3.0),
                ("sum_value", 5.0 * x.sin() / 3.0),
                ("result", 5.0 * x.sin() / 3.0 + x.cos()),
            ] {
                let column = result.names.iter().position(|value| value == name).unwrap();
                let actual = result.data[column][index];
                assert!(
                    (actual - expected).abs() < 1e-6,
                    "{solver_mode:?}/{execution_policy:?}: {name}({time}) = {actual}, expected {expected}"
                );
            }
        }
    }
}

#[test]
fn loop_index_conditionals_use_the_same_cell_for_incidence_and_execution() {
    let compiled = Compiler::new()
        .model("OrderedSweep")
        .compile_str(
            include_str!("../fixtures/solve/OrderedSweep.mo"),
            "OrderedSweep.mo",
        )
        .unwrap();
    let options = SimOptions {
        t_end: 0.1,
        dt: Some(0.05),
        ..Default::default()
    };
    let report = rumoca_sim::structural_report_for_dae(&compiled.dae, &options).unwrap();
    assert!(report.blocks.iter().all(|block| !block.is_coupled()));

    let result = simulate_dae_with_diagnostics(&compiled.dae, &options).unwrap();
    for (name, expected) in [("y[1]", 917.0), ("y[2]", 1838.0), ("y[3]", 3680.0)] {
        let idx = result.names.iter().position(|value| value == name).unwrap();
        assert!(!result.data[idx].is_empty());
        assert!(result.data[idx].iter().all(|&actual| actual == expected));
    }
}

#[test]
fn runtime_index_conditionals_keep_coupled_dependencies() {
    let compiled = Compiler::new()
        .model("RuntimeSelection")
        .compile_str(
            r#"model RuntimeSelection
  input Real choose = 0;
  Real q[2,2];
equation
  for i in 1:2 loop
    q[i,1] = 0;
    q[i,2] = i + sum(q[j, if choose < 0 then 2 else 1] for j in 1:2);
  end for;
end RuntimeSelection;"#,
            "RuntimeSelection.mo",
        )
        .unwrap();
    let report =
        rumoca_sim::structural_report_for_dae(&compiled.dae, &SimOptions::default()).unwrap();
    assert!(report.blocks.iter().any(|block| block.is_coupled()));
}
