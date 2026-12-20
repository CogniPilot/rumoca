//! SPEC_0043 §6a: a closed-input pure call that many refresh rows read runs
//! once per refresh, and the shared result equals each row's own call bit for
//! bit. Rows that read only parameters and inputs refresh in the static causal
//! sequence; rows that also read time refresh in the dynamic one. Both share
//! the call.

use rumoca::Compiler;
use rumoca_eval_solve::PreparedComputeBlock;
use rumoca_sim::{SimOptions, lower_dae_for_simulation};
use rumoca_solver::SolveRuntime;

fn model(n: usize, reads_time: bool) -> rumoca_ir_solve::SolveModel {
    let scale = if reads_time { "s + time" } else { "s" };
    let source = format!(
        "
function Spread
  input Real a[:];
  input Real s;
  output Real b[size(a, 1)];
  output Real c[size(a, 1)];
  output Real total;
algorithm
  total := 0;
  for i in 1:size(a, 1) loop
    b[i] := sin(a[i]) * s;
    c[i] := a[i] / s;
    total := total + a[i];
  end for;
end Spread;

model ManyRowsOneCall
  input Real a[{n}] = {{0.1 * i for i in 1:{n}}};
  input Real s = 3.0;
  output Real b[{n}];
  output Real c[{n}];
  output Real total;
equation
  (b, c, total) = Spread(a, {scale});
end ManyRowsOneCall;
"
    );
    let compiled = Compiler::new()
        .model("ManyRowsOneCall")
        .compile_str(&source, "ManyRowsOneCall.mo")
        .unwrap_or_else(|error| panic!("compile ManyRowsOneCall: {error:#}"));
    lower_dae_for_simulation(&compiled.dae, &SimOptions::default())
        .unwrap_or_else(|error| panic!("lower ManyRowsOneCall: {error:#}"))
}

/// Calls the issued algebraic refresh schedule executes per refresh: the
/// static causal sequence when the rows read only parameters and inputs, the
/// dynamic one when they also read time.
fn scheduled_calls(model: &rumoca_ir_solve::SolveModel, reads_time: bool) -> usize {
    let continuous = &model.problem.continuous;
    let owners = &continuous.refresh_owners;
    let algebraic = owners.algebraic();
    let sequence = if reads_time {
        algebraic.dynamic_causal_sequence
    } else {
        algebraic.static_causal_sequence
    };
    let schedule = owners
        .exact_assignment_schedule(sequence)
        .expect("the causal refresh issues an exact assignment schedule");
    let shared = schedule
        .shared_segments(&continuous.implicit_rhs, owners)
        .expect("the schedule's segments prove");
    shared
        .segments()
        .segments()
        .iter()
        .flat_map(|segment| segment.ops())
        .filter(|op| matches!(op, rumoca_ir_solve::LinearOp::PureCall { .. }))
        .count()
}

#[test]
fn every_row_of_a_tuple_call_reads_one_call_at_any_width() {
    // 3000 elements put each row program past the shared-value register cap.
    for (n, reads_time) in [(4, false), (3000, false), (4, true), (3000, true)] {
        let model = model(n, reads_time);
        let rows = model
            .problem
            .continuous
            .refresh_owners
            .algebraic()
            .rows
            .len();
        assert_eq!(rows, 2 * n + 1);
        assert_eq!(
            scheduled_calls(&model, reads_time),
            1,
            "n = {n}, reads_time = {reads_time}"
        );
    }
}

#[test]
fn the_shared_call_equals_every_row_call_bit_for_bit() {
    let model = model(3000, false);
    let runtime = SolveRuntime::new(&model).expect("the runtime builds");
    let mut y = model.initial_y.to_vec();
    runtime
        .refresh_algebraic_and_output_slots_certified(0.0, &mut y, &model.parameters, 1e-10, 20)
        .expect("the refresh runs");
    // Each residual program runs its own call; `y - f` is zero exactly when
    // the shared value has the bits of that row's call.
    let residual = PreparedComputeBlock::new(&model.problem.continuous.implicit_rhs).unwrap();
    let mut out = vec![f64::NAN; residual.len()];
    residual
        .eval_with_context(
            &y,
            &model.parameters,
            0.0,
            runtime.row_eval_context(),
            &mut out,
        )
        .unwrap();
    assert!(out.iter().all(|value| *value == 0.0), "{out:?}");
    assert!(y.iter().any(|value| *value != 0.0));
}

fn projects(plan: &rumoca_ir_solve::RefreshPlan, index: usize) -> bool {
    plan.value_stages.iter().any(|stage| {
        matches!(
            stage,
            rumoca_ir_solve::RefreshStage::ProjectionBlock { plan, .. }
                if plan.blocks.scalar_blocks().iter().any(|block| block.y_indices.contains(&index))
        )
    })
}

/// A call with array outputs is one structurally coupled block. The algebraic
/// refresh assigns it from the call; a derivative that reads one output must
/// assign the whole group too, with every row's inputs, not project the block
/// holding only the row it reached.
#[test]
fn a_derivative_reading_one_call_output_assigns_the_whole_call_group() {
    let source = "
model OneOutputDemand
  function Spread
    input Real u;
    output Real p[2];
    output Real q[2];
  algorithm
    p := {sin(u), cos(u)};
    q := {u * u, u + 1};
  end Spread;
  Real x(start = 1, fixed = true);
  Real p[2], q[2];
  Real y(start = 1);
equation
  (p, q) = Spread(x);
  der(x) = -q[2];
  y * y * y = x + p[1] + q[1];
end OneOutputDemand;
";
    let compiled = Compiler::new()
        .model("OneOutputDemand")
        .compile_str(source, "OneOutputDemand.mo")
        .unwrap_or_else(|error| panic!("compile OneOutputDemand: {error:#}"));
    let model = lower_dae_for_simulation(&compiled.dae, &SimOptions::default())
        .unwrap_or_else(|error| panic!("lower OneOutputDemand: {error:#}"));
    let owners = &model.problem.continuous.refresh_owners;
    for name in ["p[1]", "p[2]", "q[1]", "q[2]"] {
        let index = model.problem.solver_index(name).unwrap();
        for (owner, plan) in [
            ("algebraic", owners.algebraic()),
            ("derivative", owners.derivative()),
        ] {
            assert!(
                !projects(plan, index),
                "the {owner} refresh projects {name}"
            );
        }
    }
    let runtime = SolveRuntime::new(&model).unwrap();
    let mut guess = vec![0.; model.solver_scalar_count()];
    let mut output = [0.];
    runtime
        .eval_state_derivatives_with_guess_into(
            0.,
            &[1.],
            &model.parameters,
            &mut guess,
            1e-10,
            20,
            &mut output,
        )
        .unwrap();
    assert_eq!(output, [-2.]);
}
