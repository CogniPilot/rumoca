//! MLS §8.5: equations in one when body consume the current event's values.
//! A pure scalar function does not turn an acyclic equation chain into a
//! simultaneous discrete loop or correlate independent Integer assignments.

use rumoca::Compiler;

#[test]
fn a_sampled_consumer_reads_every_matched_component_of_its_array() {
    let source = r#"
model MatchedSliceEvent
  discrete Real effort(start=0,fixed=true);
  Real arm[3,2];
  discrete output Real load(start=0,fixed=true);
equation
  arm[1,:] = {1,2};
  for i in 2:3 loop
    arm[i,:] = {effort*i,effort*i+4};
  end for;
  when sample(0.125,0.125) then
    effort = pre(effort) + 1;
    load = sum(arm[:,2]);
  end when;
end MatchedSliceEvent;
"#;
    let compiled = Compiler::new()
        .model("MatchedSliceEvent")
        .compile_str(source, "MatchedSliceEvent.mo")
        .unwrap();
    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.375,
            dt: Some(0.125),
            ..Default::default()
        },
    )
    .unwrap();
    assert_eq!(session.state().unwrap().values["load"], 0.0);
    for (time, load) in [(0.125, 15.0), (0.25, 20.0), (0.375, 25.0)] {
        session.advance_to(time).unwrap();
        assert_eq!(session.state().unwrap().values["load"], load);
    }
}

const SAMPLED_INPUT_ALIAS: &str = r#"
  model SampledChild
    input Boolean enabled;
    discrete output Real total(start=1, fixed=true);
    function advanceTick
      input Real before;
      input Boolean enabled;
      output Real after;
    algorithm
      after := before + (if enabled then 1 else 0);
    end advanceTick;
  equation
    when sample(0.02, 0.02) then
      total = advanceTick(pre(total), enabled);
    end when;
  end SampledChild;

  model SampledStage
    input Boolean enabled;
    SampledChild child(enabled=enabled);
    output Real total = child.total;
  end SampledStage;

  model NestedSampledInput
    input Boolean requested = false;
    SampledStage stage(enabled=requested);
    output Real total = stage.total;
  end NestedSampledInput;
"#;

fn nested_input_source(source: &str) -> rumoca::CompilationResult {
    Compiler::new()
        .model("NestedSampledInput")
        .compile_str(source, "nested_sampled_input.mo")
        .expect("the nested sampled source elaborates")
}

#[test]
fn nested_sampled_input_reads_the_current_external_value() {
    let compiled = nested_input_source(SAMPLED_INPUT_ALIAS);
    let problem = rumoca_phase_solve::lower_solve_problem(&compiled.dae).unwrap();
    assert!(problem.discrete.clock_partition_intermediates.is_empty());
    rumoca_ir_solve::fmi::scalar_event_profile(&problem)
        .expect("the scalar target admits the tick");

    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.1,
            dt: Some(0.01),
            ..Default::default()
        },
    )
    .unwrap();
    assert_eq!(session.state().unwrap().values["total"], 1.0);
    for (input, before, after, time) in [
        (1.0, 1.0, 2.0, 0.02),
        (0.0, 2.0, 2.0, 0.04),
        (1.0, 2.0, 3.0, 0.06),
    ] {
        session.set_input("requested", input).unwrap();
        assert_eq!(session.state().unwrap().values["total"], before);
        session.advance_to(time).unwrap();
        assert_eq!(session.state().unwrap().values["total"], after);
    }
}

#[test]
fn a_computed_discrete_input_still_requires_its_tick_refresh() {
    let compiled = nested_input_source(
        &SAMPLED_INPUT_ALIAS.replace("child(enabled=enabled)", "child(enabled=not enabled)"),
    );
    let problem = rumoca_phase_solve::lower_solve_problem(&compiled.dae).unwrap();
    assert!(!problem.discrete.clock_partition_intermediates.is_empty());
    assert_eq!(problem.seeded_clock_literals().unwrap(), None);
    assert!(rumoca_ir_solve::fmi::scalar_event_profile(&problem).is_err());
    assert!(
        rumoca_sim::lower_fmi_c_export_component(&compiled.dae)
            .unwrap()
            .into_codegen_view()
            .try_c()
            .is_err()
    );
}

#[test]
fn nested_sampled_input_accepts_its_seeded_literal_binding() {
    let compiled = nested_input_source(
        &SAMPLED_INPUT_ALIAS
            .replace("child(enabled=enabled)", "child(enabled=true)")
            .replace("sample(0.02, 0.02)", "sample(0, 0.02)"),
    );
    let problem = rumoca_phase_solve::lower_solve_problem(&compiled.dae).unwrap();
    assert_eq!(
        problem.discrete.clock_partition_intermediate_targets.len(),
        1
    );
    let rumoca_ir_solve::ScalarSlot::P { index, .. } =
        problem.discrete.clock_partition_intermediate_targets[0]
    else {
        panic!("expected a parameter-backed clock intermediate");
    };
    assert_eq!(
        problem.seeded_clock_literals().unwrap(),
        Some(vec![rumoca_ir_solve::SeededClockLiteral {
            target: index,
            value: 1.0
        }])
    );
    let mut shared = problem.clone();
    shared.events.delays.value_parameter_indices.push(index);
    assert_eq!(shared.seeded_clock_literals().unwrap(), None);
    // Generic profile consumers do not necessarily seed their storage before
    // the first event (which may include a sample at the start time).
    assert!(rumoca_ir_solve::fmi::scalar_event_profile(&problem).is_err());
    rumoca_sim::lower_fmi_c_export_component(&compiled.dae)
        .unwrap()
        .into_codegen_view()
        .try_c()
        .expect("the same unconditional initialization literal satisfies the clock read");

    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.1,
            dt: Some(0.01),
            ..Default::default()
        },
    )
    .unwrap();
    assert_eq!(session.state().unwrap().values["total"], 2.0);
    session.advance_to(0.02).unwrap();
    assert_eq!(session.state().unwrap().values["total"], 3.0);
}

const MIXED_TUPLE: &str = r#"
  model SampledTuple
    input Boolean enabled;
    output Real position;
    discrete output Integer counter(start=0, fixed=true);
    discrete output Boolean valid(start=false, fixed=true);
  protected
    discrete Boolean stepped(start=false, fixed=true);
    discrete Real q(start=0, fixed=true);
    function tick
      input Real previous;
      input Boolean active;
      output Real position;
      output Integer counter;
      output Boolean valid;
    algorithm
      assert(previous >= 0, "invalid previous value");
      position := previous + (if active then 1 else .5);
      counter := if active then 1 else 0;
      valid := active;
    end tick;
  equation
    position = if stepped then q else 1;
    when sample(.02, .02) then
      stepped = true;
      (q, counter, valid) = tick(if pre(stepped) then pre(q) else 1, enabled);
    end when;
  end SampledTuple;

  model NestedSampledTuple
    input Boolean requested = true;
    SampledTuple child(enabled=requested);
    output Real position = child.position;
    output Integer counter = child.counter;
    output Boolean valid = child.valid;
  end NestedSampledTuple;
"#;

fn compile_mixed_tuple(source: &str) -> rumoca::CompilationResult {
    Compiler::new()
        .model("NestedSampledTuple")
        .compile_str(source, "nested_sampled_tuple.mo")
        .unwrap()
}

/// The pure calls the guarded programs issue: in the program itself (an
/// activation with no dynamic branch), in each arm, and in the fallback.
fn guarded_call_count(problem: &rumoca_ir_solve::SolveProblem) -> usize {
    use rumoca_ir_solve::LinearOp;

    fn calls(ops: &[LinearOp]) -> usize {
        ops.iter()
            .map(|op| match op {
                LinearOp::PureCall { .. } => 1,
                LinearOp::FunctionConditional { program, .. } => {
                    program
                        .arms
                        .iter()
                        .map(|arm| calls(&arm.condition) + calls(&arm.result))
                        .sum::<usize>()
                        + calls(&program.fallback)
                }
                _ => 0,
            })
            .sum()
    }
    problem
        .discrete
        .guarded_assignments
        .iter()
        .map(|group| calls(group.program()))
        .sum()
}

#[test]
fn mixed_sampled_tuple_issues_one_pure_call_across_literal_boolean_assignment() {
    let compiled = compile_mixed_tuple(MIXED_TUPLE);
    let problem = rumoca_phase_solve::lower_solve_problem(&compiled.dae).unwrap();
    assert_eq!(problem.discrete.guarded_assignments.len(), 2);
    assert_eq!(guarded_call_count(&problem), 1);
    rumoca_ir_solve::fmi::scalar_event_profile(&problem).unwrap();

    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.1,
            dt: Some(0.01),
            ..Default::default()
        },
    )
    .unwrap();
    assert_eq!(session.state().unwrap().values["position"], 1.0);
    for (time, input, position) in [(0.02, 1.0, 2.0), (0.04, 0.0, 2.5), (0.06, 1.0, 3.5)] {
        session.set_input("requested", input).unwrap();
        session.advance_to(time).unwrap();
        let state = session.state().unwrap();
        assert_eq!(state.values["position"], position);
        assert_eq!(state.values["counter"], input);
        assert_eq!(state.values["valid"], input);
    }
}

#[test]
fn mixed_sampled_tuple_issues_one_pure_call_across_a_computed_boolean() {
    // `stepped` neither reads nor writes a projection of `tick` on the tick,
    // so the Integer and Boolean projections move up beside the Real one.
    let compiled = compile_mixed_tuple(&MIXED_TUPLE.replace("stepped = true", "stepped = enabled"));
    let problem = rumoca_phase_solve::lower_solve_problem(&compiled.dae).unwrap();
    assert_eq!(problem.discrete.guarded_assignments.len(), 2);
    assert_eq!(guarded_call_count(&problem), 1);
}

/// A periodic when whose only equation is an `if` on a Real input, like the
/// sailboat's lattice solve: the tuple's Real and Integer projections arrive
/// in separate families, with another clock's updates between them.
const GUARDED_TUPLE: &str = r#"
  model GuardedTuple
    input Real level = 1;
    discrete output Real q(start=0, fixed=true);
    discrete output Integer counter(start=0, fixed=true);
    discrete output Integer mode(start=0, fixed=true);
    discrete output Real other(start=0, fixed=true);
    discrete output Integer ticks(start=0, fixed=true);
    function solve
      input Real previous;
      input Integer count;
      output Real next;
      output Integer counted;
      output Integer used;
    algorithm
      next := previous + 0.5;
      counted := count + 1;
      used := if previous > 1 then 2 else 1;
    end solve;
  equation
    when sample(.02, .02) then
      if level > 0.5 then
        (q, counter, mode) = solve(pre(q), pre(counter));
      else
        q = pre(q);
        counter = 0;
        mode = 0;
      end if;
    end when;
    when sample(.01, .01) then
      other = pre(other) + 1;
      ticks = pre(ticks) + 1;
    end when;
  end GuardedTuple;
"#;

/// The compiled model and its guarded call count; `c_profile` also requires
/// the scalar C target to admit the tick (it refuses algorithm transactions).
fn guarded_tuple(source: &str, c_profile: bool) -> (rumoca::CompilationResult, usize) {
    let compiled = Compiler::new()
        .model("GuardedTuple")
        .compile_str(source, "guarded_tuple.mo")
        .unwrap();
    let problem = rumoca_phase_solve::lower_solve_problem(&compiled.dae).unwrap();
    if c_profile {
        rumoca_ir_solve::fmi::scalar_event_profile(&problem).unwrap();
    }
    (compiled, guarded_call_count(&problem))
}

/// One step of a schedule: the `level` set first, if any, the time reached,
/// and (q, counter, mode) there.
type GuardedStep = (Option<f64>, f64, (f64, f64, f64));

/// Simulate with `level` set before the given ticks, checking
/// (q, counter, mode) on the tuple's ticks and `ticks` on every one.
fn check_guarded_tuple(compiled: &rumoca::CompilationResult, schedule: &[GuardedStep]) {
    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.12,
            dt: Some(0.01),
            ..Default::default()
        },
    )
    .unwrap();
    for &(level, time, expected) in schedule {
        if let Some(level) = level {
            session.set_input("level", level).unwrap();
        }
        session.advance_to(time).unwrap();
        let state = session.state().unwrap();
        assert_eq!(
            (
                (
                    state.values["q"],
                    state.values["counter"],
                    state.values["mode"]
                ),
                state.values["ticks"],
            ),
            (expected, (time / 0.01_f64).round()),
            "at {time}"
        );
    }
}

const GUARDED_SCHEDULE: [GuardedStep; 5] = [
    (None, 0.02, (0.5, 1.0, 1.0)),
    (None, 0.04, (1.0, 2.0, 1.0)),
    (Some(0.0), 0.06, (1.0, 0.0, 0.0)),
    (Some(1.0), 0.08, (1.5, 1.0, 1.0)),
    (None, 0.1, (2.0, 2.0, 2.0)),
];

#[test]
fn guarded_sampled_tuple_issues_one_pure_call() {
    // The Integer projections move up past the other clock's independent
    // updates beside the Real one, so the call is issued once (main: twice).
    let (compiled, calls) = guarded_tuple(GUARDED_TUPLE, true);
    assert_eq!(calls, 1);
    check_guarded_tuple(&compiled, &GUARDED_SCHEDULE);
}

#[test]
fn guarded_sampled_tuple_keeps_a_crossed_transaction_in_place() {
    // An algorithm's updates form one transaction, which the projections do
    // not move past: two calls, the same values.
    let source = GUARDED_TUPLE
        .replace("  equation\n", "  algorithm\n    when sample(.01, .01) then\n      other := pre(other) + 1;\n      ticks := pre(ticks) + 1;\n    end when;\n  equation\n")
        .replace("    when sample(.01, .01) then\n      other = pre(other) + 1;\n      ticks = pre(ticks) + 1;\n    end when;\n", "");
    let (compiled, calls) = guarded_tuple(&source, false);
    assert_eq!(calls, 2);
    check_guarded_tuple(&compiled, &GUARDED_SCHEDULE);
}

#[test]
fn guarded_sampled_tuple_keeps_a_crossed_producer_first() {
    // The else branch reads `other` as this tick writes it, so the Integer
    // projections may not move above that update: two calls, and the
    // disabled tick reads the current value (12 > 5, so counter is 1).
    let source = GUARDED_TUPLE
        .replace(
            "        (q, counter, mode) = solve(pre(q), pre(counter));\n",
            "        (q, counter, mode) = solve(pre(q), pre(counter));\n        other = pre(other) + 1;\n",
        )
        .replace(
            "        counter = 0;\n",
            "        counter = if other > 5 then 1 else 0;\n        other = pre(other) + 10;\n",
        )
        .replace("      other = pre(other) + 1;\n      ticks", "      ticks");
    let (compiled, calls) = guarded_tuple(&source, true);
    assert_eq!(calls, 2);
    check_guarded_tuple(
        &compiled,
        &[
            (None, 0.02, (0.5, 1.0, 1.0)),
            (None, 0.04, (1.0, 2.0, 1.0)),
            (Some(0.0), 0.06, (1.0, 1.0, 0.0)),
        ],
    );
}

pub(super) const REFINE_FUNCTION: &str = r#"
  function refine
    input Real x;
    output Real y;
  protected
    Real lower;
    Real upper;
    Real middle;
  algorithm
    lower := 0;
    upper := 10;
    for j in 1:60 loop
      middle := (lower + upper)/2;
      if middle*middle < x then
        lower := middle;
      else
        upper := middle;
      end if;
    end for;
    y := (lower + upper)/2;
  end refine;
"#;

#[test]
fn independent_when_assignments_still_reject_current_value_cycles() {
    let source = r#"
model CurrentCycle
  discrete Integer first(start=0, fixed=true);
  discrete Integer second(start=0, fixed=true);
equation
  when sample(0, 1) then
    first = second + 1;
    second = first + 1;
  end when;
end CurrentCycle;
"#;
    let Err(error) = Compiler::new()
        .model("CurrentCycle")
        .compile_str(source, "same_tick_current_cycle.mo")
    else {
        panic!("a current-value Integer assignment cycle must remain rejected");
    };
    assert!(format!("{error:?}").contains("current-value dependency cycle"));
}

#[test]
fn independent_integer_equations_can_straddle_a_real_function_producer() {
    let source = format!(
        r#"
model RefineChain
{REFINE_FUNCTION}
  discrete Integer count(start=0, fixed=true);
  discrete Real requested;
  discrete Real root;
  discrete Integer mode(start=0, fixed=true);
equation
  when sample(0, 1) then
    count = pre(count) + 1;
    requested = 2*count;
    root = refine(requested);
    mode = if root > 2 then 1 else pre(mode);
  end when;
end RefineChain;
"#
    );
    let compiled = Compiler::new()
        .model("RefineChain")
        .compile_str(&source, "same_tick_function_chain.mo")
        .expect("the acyclic mixed-type when equations compile");
    let result = rumoca_sim::simulate_dae_with_diagnostics(
        &compiled.dae,
        &rumoca_sim::SimOptions {
            t_end: 2.0,
            dt: Some(0.25),
            ..Default::default()
        },
    )
    .expect("independent equations schedule through the pure function producer");
    for (name, first, last) in [
        ("count", 1.0, 3.0),
        ("requested", 2.0, 6.0),
        ("root", 2_f64.sqrt(), 6_f64.sqrt()),
        ("mode", 0.0, 1.0),
    ] {
        let index = result.names.iter().position(|entry| entry == name).unwrap();
        let actual = &result.data[index];
        assert!((actual.first().unwrap() - first).abs() < 1e-12, "{name}");
        assert!((actual.last().unwrap() - last).abs() < 1e-12, "{name}");
    }
}

// MLS §8.5: independent when equations consume current-event values; an
// unrelated selected array equation must not fuse index with its consumer.
#[test]
fn selected_real_array_does_not_fuse_independent_integer_owners() {
    let source = r#"model TupleAccumulator
function pair
input Integer i;
output Real a; output Real b;
algorithm a:=i; b:=i+1;
end pair;
discrete Integer index(start=0,fixed=true);
discrete Integer status;
discrete Real a; discrete Real b;
discrete Real energy[12](each start=0,each fixed=true);
equation
when sample(0,1) then
index=min(pre(index)+1,2);
(a,b)=pair(index);
status=if a<b then 1 else 0;
for m in 1:12 loop
energy[m]=pre(energy[m])+(if index==m then a else 0);
end for;
end when;
end TupleAccumulator;
"#;
    let compiled = Compiler::new()
        .model("TupleAccumulator")
        .compile_str(source, "selected_array_owners.mo")
        .expect("acyclic mixed-type equations compile");
    compiled.dae.inspect(|view| {
        assert_eq!(view.discrete_value_owner_count(), 2,
            "independent index/status equations retain separate owners despite the Real array update");
    });
    let result = rumoca_sim::simulate_dae_with_diagnostics(
        &compiled.dae,
        &rumoca_sim::SimOptions {
            t_end: 2.0,
            dt: Some(1.0),
            ..Default::default()
        },
    )
    .expect("array selection preserves independent current-event producers");
    for (name, expected) in [
        ("index", 2.0),
        ("status", 1.0),
        ("a", 2.0),
        ("b", 3.0),
        ("energy[1]", 1.0),
        ("energy[2]", 4.0),
    ] {
        let index = result.names.iter().position(|entry| entry == name).unwrap();
        assert!(
            (result.data[index].last().unwrap() - expected).abs() < 1e-12,
            "{name}"
        );
    }
}

// MLS §8.5: derived continuous array values observe their current-event inputs.
#[test]
fn selected_derived_array_reads_current_accumulator_values() {
    let source = r#"model DerivedArray
  discrete Integer index(start=0,fixed=true);
  discrete Real total[2](each start=0,each fixed=true);
  Real daily[2];
  discrete Real observed;
  discrete Real history;
equation
  for m in 1:2 loop daily[m]=total[m]/10; end for;
  when sample(0,1) then
    index=min(pre(index)+1,2);
    for m in 1:2 loop
      total[m]=pre(total[m])+(if index==m then 1 else 0);
    end for;
    observed=daily[index];
    history=pre(total[2])/10;
  end when;
end DerivedArray;"#;
    let compiled = Compiler::new()
        .model("DerivedArray")
        .compile_str(source, "same_tick_derived_array.mo")
        .unwrap();
    let result = rumoca_sim::simulate_dae_with_diagnostics(
        &compiled.dae,
        &rumoca_sim::SimOptions {
            t_end: 2.0,
            dt: Some(1.0),
            ..Default::default()
        },
    )
    .unwrap();
    let column = |name: &str| result.names.iter().position(|entry| entry == name).unwrap();
    for time in [0.0, 1.0, 2.0] {
        let row = result
            .times
            .iter()
            .rposition(|&value| value == time)
            .unwrap();
        let index = result.data[column("index")][row] as usize;
        let expected = result.data[column(&format!("total[{index}]"))][row] / 10.0;
        assert_eq!(result.data[column("total[1]")][row], 1.0);
        assert_eq!(result.data[column("total[2]")][row], time);
        assert!((result.data[column("history")][row] - (time - 1.0).max(0.0) / 10.0).abs() < 1e-12);
        assert!(
            (result.data[column("observed")][row] - expected).abs() < 1e-12,
            "current derived array at {time}: expected {expected}, received {}",
            result.data[column("observed")][row]
        );
    }
}

#[test]
fn selected_derived_matrix_retains_each_binder_point() {
    let source = r#"model DerivedMatrix
  discrete Integer index(start=0,fixed=true);
  discrete Real total[2,2](each start=0,each fixed=true);
  Real daily[2,2];
  discrete Real observed;
equation
  for r in 1:2, c in 1:2 loop daily[r,c]=total[r,c]/(10*r+c); end for;
  when sample(0,1) then
    index=min(pre(index)+1,2);
    for r in 1:2, c in 1:2 loop total[r,c]=pre(total[r,c])+10*r+c; end for;
    observed=daily[2,index];
  end when;
end DerivedMatrix;"#;
    let compiled = Compiler::new()
        .model("DerivedMatrix")
        .compile_str(source, "same_tick_derived_matrix.mo")
        .unwrap();
    let result = rumoca_sim::simulate_dae_with_diagnostics(
        &compiled.dae,
        &rumoca_sim::SimOptions {
            t_end: 2.0,
            dt: Some(1.0),
            ..Default::default()
        },
    )
    .unwrap();
    let column = result
        .names
        .iter()
        .position(|name| name == "observed")
        .unwrap();
    for time in [0.0, 1.0, 2.0] {
        let row = result
            .times
            .iter()
            .rposition(|&value| value == time)
            .unwrap();
        assert!(
            (result.data[column][row] - (time + 1.0)).abs() < 1e-12,
            "matrix family at {time}: expected {}, received {}",
            time + 1.0,
            result.data[column][row]
        );
    }
}

#[test]
fn derived_family_with_matched_derivative_reads_current_accumulator() {
    let source = r#"model DerivedDerivative
 Real x[2](each start=0,each fixed=true);
 discrete Integer index(start=0,fixed=true);
 discrete Real total[2](each start=0,each fixed=true);
 Real daily[2];
 discrete Real observed;
equation
 der(x)={1,2};
 for m in 1:2 loop daily[m]=der(x[m])+total[m]/10; end for;
 when sample(0,1) then
 index=min(pre(index)+1,2);
 for m in 1:2 loop total[m]=pre(total[m])+(if index==m then 1 else 0); end for;
 observed=daily[index];
 end when;
end DerivedDerivative;"#;
    let compiled = Compiler::new()
        .model("DerivedDerivative")
        .compile_str(source, "derived_family_derivative.mo")
        .unwrap();
    compiled.dae.inspect(|view| {
        let plan = rumoca_phase_structural::CausalDiscretePlan::derive(view).unwrap();
        let definitions =
            rumoca_phase_structural::SameTickDefinitions::derive(view, &plan).unwrap();
        let daily = view
            .variables()
            .find(|(_, variable)| variable.name().as_str() == "daily")
            .unwrap()
            .0;
        assert!(
            definitions.definition_domain(view, daily.index()).is_some(),
            "a derivative coordinate must preserve the source family's complete binder domain"
        );
    });
    let result = rumoca_sim::simulate_dae_with_diagnostics(
        &compiled.dae,
        &rumoca_sim::SimOptions {
            t_end: 2.0,
            dt: Some(1.0),
            ..Default::default()
        },
    )
    .unwrap();
    let column = result
        .names
        .iter()
        .position(|name| name == "observed")
        .unwrap();
    for (time, expected) in [(0.0, 1.1), (1.0, 2.1), (2.0, 2.2)] {
        let row = result
            .times
            .iter()
            .rposition(|&value| value == time)
            .unwrap();
        assert!(
            (result.data[column][row] - expected).abs() < 1e-12,
            "derived family with derivative at {time}: expected {expected}, received {}",
            result.data[column][row]
        );
    }
}

/// A clock intermediate that is constant only by folding (`noEvent(c > .5 and
/// v*v > .01)` with a constant `c = 0`) lowers to a literal row, so the C
/// profile's seeded-literal check admits it (the Ocean world's `hasExternalGate`).
#[test]
fn a_constant_clock_intermediate_folds_to_the_literal_the_c_profile_admits() {
    let source = r#"
model ConstantGate
  constant Real externalCourse = 0;
  discrete Real gate[2](each start=0, each fixed=true);
  Boolean hasGate;
  discrete Real count(start=0, fixed=true);
equation
  hasGate = noEvent(externalCourse > .5 and gate*gate > .01);
  when sample(0, .05) then
    gate = {pre(gate[1]) + 1, 0};
    count = pre(count) + (if hasGate then 1 else 0);
  end when;
end ConstantGate;
"#;
    let compiled = Compiler::new()
        .model("ConstantGate")
        .compile_str(source, "ConstantGate.mo")
        .unwrap();
    let problem = rumoca_phase_solve::lower_solve_problem(&compiled.dae).unwrap();
    let intermediates = &problem.discrete.clock_partition_intermediates;
    assert_eq!(
        problem.discrete.clock_partition_intermediate_targets.len(),
        1
    );
    assert_eq!(intermediates.finite_literal_output(0), Some(0.0));
    rumoca_sim::lower_fmi_c_export_component(&compiled.dae)
        .unwrap()
        .into_codegen_view()
        .try_c()
        .expect("a folded constant intermediate is a seeded literal");

    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.2,
            dt: Some(0.05),
            ..Default::default()
        },
    )
    .unwrap();
    session.advance_to(0.2).unwrap();
    assert_eq!(session.state().unwrap().values["count"], 0.0);
}

/// A sampled read of a definition chain that depends on the event's own
/// target derives each definition once, even when sibling conditional
/// contexts read it (`wet`'s if/elseif, `arm`'s if, `orb`'s sum): the Ocean
/// world's foil family, which grew past cranelift's function limit.
#[test]
fn a_current_definition_read_from_sibling_conditionals_is_derived_once() {
    let source = r#"
model Foil
  parameter Real top[2] = {0.5, 0.4};
  parameter Real bottom[2] = {-0.5, -0.6};
  Real heave(start=0.1, fixed=true);
  discrete Real lift(start=0, fixed=true);
  discrete Real d(start=0, fixed=true);
  Real depth[2,2], wet[2], arm[2], orb[2];
equation
  der(heave) = -heave + 0.01*sum(orb);
  for k in 1:2 loop
    for tip in 1:2 loop
      depth[k,tip] = d - heave + (if tip==1 then top[k] else bottom[k]) + 0.1*sin(heave + k);
    end for;
    wet[k] = if min(depth[k,:]) >= 0 then 1 elseif max(depth[k,:]) <= 0 then 0
      else max(depth[k,:])/max(1e-9, abs(depth[k,1]-depth[k,2]));
    arm[k] = if depth[k,1] > depth[k,2] then top[k] + .5*wet[k]*(bottom[k]-top[k])
      else bottom[k] + .5*wet[k]*(top[k]-bottom[k]);
    orb[k] = exp(-max(0, .5*sum(depth[k,:])))*sin(heave + arm[k]);
  end for;
  when sample(0, 0.1) then
    d = pre(d) + 0.05;
    lift = sum(orb);
  end when;
end Foil;
"#;
    let compiled = Compiler::new()
        .model("Foil")
        .compile_str(source, "Foil.mo")
        .unwrap();
    let problem = rumoca_phase_solve::lower_solve_problem(&compiled.dae).unwrap();
    // Two depths per foil (one `sin` each) and one `sin` in orb: 3 per foil.
    let sines = problem
        .discrete
        .guarded_assignments
        .iter()
        .flat_map(|group| serde_json::to_string(group.program()).ok())
        .map(|program| program.matches("\"Sin\"").count())
        .sum::<usize>();
    assert_eq!(sines, 6);

    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.3,
            dt: Some(0.1),
            ..Default::default()
        },
    )
    .unwrap();
    for time in [0.1, 0.2, 0.3] {
        session.advance_to(time).unwrap();
        let values = &session.state().unwrap().values;
        // The sample reads the definitions at the new d, as the same instant's
        // continuous equations do.
        let orb = values["orb[1]"] + values["orb[2]"];
        assert_eq!(values["lift"].to_bits(), orb.to_bits(), "t={time}");
    }
}

const BOUND_INPUT_GUARD: &str = r#"
  model BoundInputGuard
    input Boolean enabled = true;
    discrete Real q(start=0, fixed=true);
    discrete Real other(start=0, fixed=true);
  equation
    when sample(0.02, 0.02) then
      other = pre(other) + 1;
      if enabled then
        q = pre(q) + 1;
      else
        q = pre(q);
      end if;
    end when;
  end BoundInputGuard;
"#;

/// MLS §4.4.2.2: a top-level input's declaration binding is the default the
/// importer overrides, so an `if` on it in a when body stays dynamic.
#[test]
fn a_bound_top_level_input_guard_reads_the_set_value() {
    let compiled = Compiler::new()
        .model("BoundInputGuard")
        .compile_str(BOUND_INPUT_GUARD, "bound_input_guard.mo")
        .unwrap();
    let mut session = rumoca_sim::SimulationSession::new(
        &compiled.dae,
        rumoca_sim::SimOptions {
            t_end: 0.12,
            dt: Some(0.01),
            ..Default::default()
        },
    )
    .unwrap();
    // Unset, the binding holds; set before a tick, that tick reads the value.
    for (input, time, q) in [
        (None, 0.02, 1.0),
        (Some(0.0), 0.04, 1.0),
        (None, 0.06, 1.0),
        (Some(1.0), 0.08, 2.0),
        (None, 0.1, 3.0),
    ] {
        if let Some(input) = input {
            session.set_input("enabled", input).unwrap();
        }
        session.advance_to(time).unwrap();
        let state = session.state().unwrap();
        assert_eq!(
            (state.values["q"], state.values["other"]),
            (q, (time / 0.02_f64).round()),
            "at {time}"
        );
    }
}

/// A top-level input with a binding is not a structural value: its binding is
/// the importer's default, so it can size neither an array nor a for-equation
/// range, and the refusal points at the use.
const STRUCTURAL_INPUT: &str = r#"
model SizedByInput
  input Integer n = 3;
  Real x[n](each start = 1, each fixed = true);
equation
  der(x) = -x;
end SizedByInput;
model RangedByInput
  input Integer n = 3;
  Real x[3](each start = 1, each fixed = true);
equation
  for i in 1:n loop
    der(x[i]) = -x[i];
  end for;
end RangedByInput;
"#;

#[test]
fn a_bound_top_level_input_is_refused_where_a_structural_value_is_needed() {
    for (model, code) in [("SizedByInput", "EF010"), ("RangedByInput", "EF004")] {
        let error = Compiler::new()
            .model(model)
            .compile_str(STRUCTURAL_INPUT, "StructuralInput.mo")
            .err()
            .map(|error| format!("{error:?}"))
            .unwrap_or_else(|| panic!("{model} compiled with its input folded"));
        assert!(error.contains(code), "{model}: {error}");
        assert!(
            error.contains("anchor: At("),
            "{model} is not located: {error}"
        );
    }
}

#[test]
fn projected_call_reused_by_short_circuit_guards_keeps_its_assertion() {
    let source = r#"
model GuardedSample
  function checked
    input Real u;
    output Real v;
  algorithm
    assert(u < 3, "sample out of range");
    v := u;
  end checked;
  discrete Real u(start=0,fixed=true);
  Real w=checked(u);
  output Real a(start=0,fixed=true);
equation
  when sample(.25,.25) then u=pre(u)+1; end when;
  when sample(.125,.125) then
    a=if w<.5 or 1<w then 1 elseif w>.7 and w<1.2 then -1 else pre(a);
  end when;
end GuardedSample;
"#;
    let model = Compiler::new()
        .model("GuardedSample")
        .compile_str(source, "GuardedSample.mo")
        .unwrap();
    let mut session = rumoca_sim::SimulationSession::new(
        &model.dae,
        rumoca_sim::SimOptions {
            solver_mode: rumoca_sim::SimSolverMode::RkLike,
            t_end: 1.,
            dt: Some(0.125),
            ..Default::default()
        },
    )
    .unwrap();
    for (time, expected) in [(0.125, 1.), (0.25, -1.), (0.375, -1.), (0.5, 1.)] {
        session.advance_to(time).unwrap();
        assert_eq!(session.state().unwrap().values["a"], expected);
    }
    let err = session.advance_to(0.875).unwrap_err();
    assert!(err.to_string().contains("sample out of range"), "{err}");
}
