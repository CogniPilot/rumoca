//! A discrete Integer defined by an equation is read by a continuous row at
//! initialization. MLS 3.7 §8.6: every equation holds at the initial instant,
//! so the index equation must be settled before the algebraic row reads it.
use rumoca::Compiler;
use rumoca_ir_solve::{PreParamSource, ScalarSlot};
use rumoca_sim::{SimOptions, eval_dae_at, simulate_dae_with_diagnostics};
use rumoca_solver::{SimExecutionPolicy, SolveRuntime};

const SOURCE: &str = r#"
model Selected
  parameter Real p[4] = {1, 2, 3, 4};
  input Integer k(start = 1);
  Integer k2;
  output Real y;
equation
  k2 = k;
  y = p[k2];
end Selected;
"#;

/// A chain of discrete aliases: `k3` reads `k2`, not a parameter or input.
const CHAINED: &str = r#"
model Chained
  parameter Real p[4] = {1, 2, 3, 4};
  input Integer k(start = 1);
  Integer k2;
  Integer k3;
  output Real y;
equation
  k2 = k;
  k3 = k2 + 1;
  y = p[k3];
end Chained;
"#;

/// The seeded equation `a = 1` has a start that depends on a parameter. The
/// `pre` kept through initialization is the start the run's parameters give,
/// not the one the model was constructed with.
const START_FROM_PARAMETER: &str = r#"
model StartFromParameter
  parameter Integer n = 1;
  Integer a(start = n, fixed = true);
  Integer x;
  Integer first;
  Integer cnt(start = 0, fixed = true);
equation
  a = 1;
  x = pre(a);
  when initial() then
    first = x;
  end when;
  when {initial(), change(x) and not initial()} then
    cnt = pre(cnt) + 1;
  end when;
end StartFromParameter;
"#;

/// A discrete Integer defined by a call of a pure function of constants,
/// read as an index by a continuous row: once directly, once through a
/// second call, and once as the first result of a tuple-valued call.
const CALLED: &str = r#"
package Called
  function pick1
    input Real a;
    output Integer i;
  algorithm
    i := if a > 2.0 then 3 else 1;
  end pick1;
  function pick
    input Real a;
    output Integer i;
    output Real y;
  algorithm
    i := if a > 2.0 then 3 else 1;
    y := a;
  end pick;
  function read
    input Real v[3];
    input Integer i;
    output Real r;
  algorithm
    r := v[i];
  end read;
  model Direct
    constant Real v[3] = {10.0, 20.0, 30.0};
    Integer i;
    Real r;
  equation
    i = pick1(2.5);
    r = v[i];
  end Direct;
  model ThroughCall
    Integer i;
    Real r;
  equation
    i = pick1(2.5);
    r = read({10.0, 20.0, 30.0}, i);
  end ThroughCall;
  function checked
    input Real a;
    output Integer i;
  algorithm
    assert(a < 2.0, "checked needs a below 2");
    i := 1;
  end checked;
  model Faulting
    Integer i;
    Real r;
  equation
    i = checked(2.5);
    r = 1.0*i;
  end Faulting;
  model FromParameter
    constant Real v[3] = {10.0, 20.0, 30.0};
    parameter Real a = 2.5;
    Integer i;
    Real r;
  equation
    i = pick1(a);
    r = v[i];
  end FromParameter;
  model TupleCall
    Integer i;
    Real y;
    Real r;
  equation
    (i, y) = pick(2.5);
    r = read({10.0, 20.0, 30.0}, i);
  end TupleCall;
end Called;
"#;

fn solver_value(report: &rumoca_sim::EvalAtReport, name: &str) -> f64 {
    report
        .solver_y
        .iter()
        .find(|slot| slot.name.replace(' ', "") == name)
        .unwrap_or_else(|| panic!("missing solver value {name}"))
        .value
}

#[test]
fn eval_at_preserves_discrete_history_after_an_event() {
    let source = r#"
model InitialPre
  discrete Integer d;
  Integer k;
  output Real y;
initial algorithm
  d := if time < 0.25 then 1 else 2;
equation
  when sample(0.5, 0.5) then
    d = 3;
  end when;
  k = pre(d);
  y = k;
end InitialPre;
"#;
    let compiled = Compiler::new()
        .model("InitialPre")
        .compile_str(source, "InitialPre.mo")
        .unwrap();
    let opts = SimOptions {
        t_end: 1.25,
        dt: Some(0.25),
        ..SimOptions::default()
    };
    let result = simulate_dae_with_diagnostics(&compiled.dae, &opts).unwrap();
    assert_eq!(result.times.last(), Some(&1.25));
    let final_value = |name| {
        let index = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap();
        *result.data[index].last().unwrap()
    };
    for name in ["d", "k", "y"] {
        assert_eq!(final_value(name), 3.0, "{name} at t = 1.25");
    }

    let model = rumoca_sim::lower_dae_for_simulation(&compiled.dae, &opts).unwrap();
    let parameter = |name| match model.problem.layout.binding(name).unwrap() {
        ScalarSlot::P { index, .. } => index,
        slot => panic!("unexpected storage for {name}: {slot:?}"),
    };
    let d = parameter("d");
    let history = model
        .problem
        .solve_layout
        .pre_param_bindings
        .iter()
        .find(|binding| matches!(binding.source, PreParamSource::P { index } if index == d))
        .unwrap();
    let mut settled = model.parameters.to_vec();
    settled[d] = final_value("d");
    settled[parameter("k")] = final_value("k");
    settled[history.dest_p_index] = final_value("d");

    let runtime = SolveRuntime::new(&model).unwrap();
    let report = runtime.eval_at(1.25, &[], &settled, 1e-10, 32);
    assert!(report.error.is_none(), "{:?}", report.error);
    assert_eq!(solver_value(&report, "y"), final_value("y"));
}

fn initial_value(result: &rumoca_sim::SimResult, name: &str) -> f64 {
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded by the simulation"));
    result.data[index][0]
}

fn options(k: f64) -> SimOptions {
    SimOptions {
        t_end: 0.01,
        dt: Some(0.01),
        initial_inputs: vec![("k".into(), k)],
        ..SimOptions::default()
    }
}

fn check(source: &str, model: &str, cases: &[(f64, f64)]) {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap();
    for &(k, expected) in cases {
        // the simulation initializes the model before its first output row
        let result = simulate_dae_with_diagnostics(&compiled.dae, &options(k))
            .unwrap_or_else(|error| panic!("{model} with k = {k} initializes: {error}"));
        assert_eq!(
            initial_value(&result, "k2"),
            k,
            "{model} k2 at t = 0 for k = {k}"
        );
        assert_eq!(
            initial_value(&result, "y"),
            expected,
            "{model} y at t = 0 for k = {k}"
        );
        // the probe evaluates the same initial point
        let probe = eval_dae_at(&compiled.dae, &options(k), &[], 0.0).unwrap();
        assert!(
            probe.report.error.is_none(),
            "{model} probe with k = {k}: {:?}",
            probe.report.error
        );
        assert_eq!(
            solver_value(&probe.report, "y"),
            expected,
            "{model} probe y for k = {k}"
        );
    }
}

/// The discrete index equation `k2 = k` holds at t = 0, so `y = p[k2]` reads
/// `p[3]` when the input is 3, not the declaration default `p[0]`, which the
/// one-based check refuses.
#[test]
fn a_continuous_row_reads_a_discrete_integer_index_settled_at_initialization() {
    check(SOURCE, "Selected", &[(1.0, 1.0), (3.0, 3.0)]);
}

/// `k3 = k2 + 1` reads a discrete value a seeded row defines, so it is seeded
/// after `k2`, and `y = p[k3]` reads `p[k + 1]`.
#[test]
fn a_chain_of_discrete_index_equations_is_settled_in_dependency_order() {
    check(CHAINED, "Chained", &[(1.0, 2.0), (3.0, 4.0)]);
}

#[test]
fn a_discrete_selector_reads_its_initialization_binding_before_state_projection() {
    let source = r#"
model InitialSwitch
  block TimedSwitch
    parameter Real switchTime = 0;
    output Boolean enabled;
  equation
    enabled = time >= switchTime;
  end TimedSwitch;
  parameter Real switchDelay = 0.1;
  TimedSwitch timedSwitch(switchTime = switchDelay);
  Boolean off;
  output Real x;
initial equation
  x = if off then 7 else -3;
equation
  off = not timedSwitch.enabled;
  der(x) = 0;
end InitialSwitch;
"#;
    let compiled = Compiler::new()
        .model("InitialSwitch")
        .compile_str(source, "InitialSwitch.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.01,
            ..SimOptions::default()
        },
    )
    .unwrap();
    assert_eq!(initial_value(&result, "off"), 1.0);
    assert_eq!(initial_value(&result, "x"), 7.0);
}

/// `x = pre(a)` at the initialization pass is the start of `a`, which the
/// parameter `n` gives: with `n` overridden to 5 the initial pass reads 5 and
/// the event iteration after it sees `change(x)` (5 to the seeded 1) as an
/// event of its own, so `cnt` counts two activations; with the default 1 the
/// seeded value equals the start and `cnt` counts the initial one. The
/// generated C saves the value it overwrites at seed time (the live instance
/// value); the solver must take the start from the same place.
#[test]
fn the_pre_of_a_seeded_target_keeps_the_start_an_overridden_parameter_gives() {
    let compiled = Compiler::new()
        .model("StartFromParameter")
        .compile_str(START_FROM_PARAMETER, "StartFromParameter.mo")
        .unwrap();
    for (n, first, cnt) in [(None, 1.0, 1.0), (Some(5.0), 5.0, 2.0)] {
        let options = SimOptions {
            t_end: 0.01,
            dt: Some(0.01),
            param_overrides: n.map(|n| ("n".into(), n)).into_iter().collect(),
            ..SimOptions::default()
        };
        let result = simulate_dae_with_diagnostics(&compiled.dae, &options)
            .unwrap_or_else(|error| panic!("n = {n:?} initializes: {error}"));
        assert_eq!(
            initial_value(&result, "first"),
            first,
            "first for n = {n:?}"
        );
        assert_eq!(initial_value(&result, "cnt"), cnt, "cnt for n = {n:?}");
    }
}

/// `i = pick1(2.5)` reads no coordinate, so it holds at t = 0 like `k2 = k`
/// (MLS 3.7 §8.6): the first algebraic refresh reads `v[3]`, not the
/// declaration default `v[0]`, which the one-based check refuses.
#[test]
fn a_discrete_index_defined_by_a_pure_call_is_settled_at_initialization() {
    for model in ["Direct", "ThroughCall", "TupleCall"] {
        let qualified = format!("Called.{model}");
        let compiled = Compiler::new()
            .model(&qualified)
            .compile_str(CALLED, "Called.mo")
            .unwrap_or_else(|error| panic!("{qualified} compiles: {error:?}"));
        // the compiled backend (Cranelift) and the Solve-IR interpreter both
        // run the seeded call
        for execution_policy in [
            SimExecutionPolicy::NativeRequired,
            SimExecutionPolicy::Interpreter,
        ] {
            let options = SimOptions {
                t_end: 0.01,
                dt: Some(0.01),
                execution_policy,
                ..SimOptions::default()
            };
            let result =
                simulate_dae_with_diagnostics(&compiled.dae, &options).unwrap_or_else(|error| {
                    panic!("{qualified} initializes ({execution_policy:?}): {error}")
                });
            assert_eq!(
                initial_value(&result, "i"),
                3.0,
                "{qualified} i at t = 0 ({execution_policy:?})"
            );
            assert_eq!(
                initial_value(&result, "r"),
                30.0,
                "{qualified} r at t = 0 ({execution_policy:?})"
            );
        }
        let options = SimOptions {
            t_end: 0.01,
            dt: Some(0.01),
            ..SimOptions::default()
        };
        let probe = eval_dae_at(&compiled.dae, &options, &[], 0.0).unwrap();
        assert!(
            probe.report.error.is_none(),
            "{qualified} probe: {:?}",
            probe.report.error
        );
        assert_eq!(
            solver_value(&probe.report, "r"),
            30.0,
            "{qualified} probe r"
        );
    }
}

/// A seeded call whose callee asserts fails initialization with the callee's
/// own message, on both executors, as the event pass reports it when the row
/// is not seeded.
#[test]
fn a_seeded_call_that_asserts_reports_the_callee_message() {
    let compiled = Compiler::new()
        .model("Called.Faulting")
        .compile_str(CALLED, "Called.mo")
        .unwrap_or_else(|error| panic!("Called.Faulting compiles: {error:?}"));
    for execution_policy in [
        SimExecutionPolicy::NativeRequired,
        SimExecutionPolicy::Interpreter,
    ] {
        let options = SimOptions {
            t_end: 0.01,
            dt: Some(0.01),
            execution_policy,
            ..SimOptions::default()
        };
        let Err(error) = simulate_dae_with_diagnostics(&compiled.dae, &options) else {
            panic!("Called.Faulting must fail its assertion ({execution_policy:?})");
        };
        let message = format!("{error:#}");
        eprintln!("Called.Faulting ({execution_policy:?}): {message}");
        assert!(
            message.contains("checked needs a below 2"),
            "({execution_policy:?}) {message}"
        );
    }
}

/// The seeded call reads a parameter: its read set is the parameter's slot,
/// so the run's value (`a = 1.0` selects index 1), not the declared default,
/// decides the seed.
#[test]
fn a_seeded_call_reads_the_run_parameter() {
    let compiled = Compiler::new()
        .model("Called.FromParameter")
        .compile_str(CALLED, "Called.mo")
        .unwrap_or_else(|error| panic!("Called.FromParameter compiles: {error:?}"));
    for (a, i, r) in [(None, 3.0, 30.0), (Some(1.0), 1.0, 10.0)] {
        let options = SimOptions {
            t_end: 0.01,
            dt: Some(0.01),
            param_overrides: a.map(|a| ("a".into(), a)).into_iter().collect(),
            ..SimOptions::default()
        };
        let result = simulate_dae_with_diagnostics(&compiled.dae, &options)
            .unwrap_or_else(|error| panic!("a = {a:?} initializes: {error}"));
        assert_eq!(initial_value(&result, "i"), i, "i at t = 0 for a = {a:?}");
        assert_eq!(initial_value(&result, "r"), r, "r at t = 0 for a = {a:?}");
    }
}

#[test]
fn integer_addition_never_rounds_at_a_binary64_boundary() {
    let source = r#"
model M
  discrete Integer k(start=9007199254740992,fixed=true);
  discrete Integer k2(start=0,fixed=true);
  discrete Integer k3(start=0,fixed=true);
  output Boolean equal;
equation
  when sample(0,1) then
    k=pre(k);
    k2=k;
    k3=k2+1;
  end when;
  equal=k3==k2;
end M;
"#;
    let compiled = Compiler::new()
        .model("M")
        .compile_str(source, "integer_boundary.mo")
        .unwrap();
    let opts = SimOptions {
        t_end: 1.0,
        dt: Some(0.1),
        ..Default::default()
    };
    match simulate_dae_with_diagnostics(&compiled.dae, &opts) {
        Ok(trace) => {
            let equal = trace.names.iter().position(|name| name == "equal").unwrap();
            assert!(
                trace.data[equal].iter().all(|x| *x == 0.0),
                "{:?}",
                trace.data[equal]
            );
        }
        Err(error) => {
            let message = error.to_string();
            assert!(
                message.contains("Integer") || message.contains("integer"),
                "{message}"
            );
        }
    }
}

#[test]
fn scalar_integer_defaults_admit_exact_wide_values_and_refuse_rounded_values() {
    let opts = SimOptions {
        t_end: 0.1,
        dt: Some(0.1),
        ..Default::default()
    };
    for (integer, expected) in [
        (18_014_398_509_481_984i64, true),
        (9_007_199_254_740_993i64, false),
    ] {
        let source = format!(
            "model M parameter Integer k={integer} annotation(Evaluate=false); Real x(start=0,fixed=true); output Boolean b; equation der(x)=1; b=k>0; end M;"
        );
        let compiled = Compiler::new()
            .model("M")
            .compile_str(&source, "integer_default.mo")
            .unwrap();
        let result = rumoca_sim::lower_dae_for_simulation(&compiled.dae, &opts);
        if expected {
            let solve =
                result.expect("wide representable Integer needs no artificial 53-bit ceiling");
            if let Some(ScalarSlot::P { index, .. }) = solve.problem.layout.binding("k") {
                assert_eq!(
                    solve.parameters.to_vec()[index] as i128,
                    i128::from(integer)
                );
            }
        } else if let Ok(solve) = result {
            // An eliminated constant has no runtime Integer representation to
            // round. The only other admissible outcome is an exact payload.
            if let Some(ScalarSlot::P { index, .. }) = solve.problem.layout.binding("k") {
                assert_eq!(
                    solve.parameters.to_vec()[index] as i128,
                    i128::from(integer)
                );
            }
        }
    }
}
