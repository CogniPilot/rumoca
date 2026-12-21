//! A step loop written as `for k in 1:maxSteps loop if done then break; ...`
//! (MLS §11.2.2) with a large `maxSteps`, repeated by an outer loop over
//! `repeats`. A `repeats` that stays a settable parameter bounds no loop, so
//! the nested form is refused; once it is evaluated, the nested form computes
//! exactly what the same steps in one loop compute. Explicit Euler on
//! `x' = -x` with `h = 1/4` to `t = 1` takes four steps: `(3/4)^4`.

use rumoca::{Compiler, CompilerError};
use rumoca_sim::{SimOptions, eval_dae_at};

const MODELS: &str = r#"
function nestedSteps "Each repeat restarts the steps; the bound only caps them"
  input Real x0;
  input Real h;
  input Real tEnd;
  input Integer repeats;
  input Integer maxSteps = 10000000;
  output Real x;
protected
  Real t;
  Real state;
  Real total;
algorithm
  total := 0;
  for r in 1:repeats loop
    state := x0;
    t := 0;
    for k in 1:maxSteps loop
      if t >= tEnd then
        break;
      end if;
      state := state - h * state;
      t := t + h;
    end for;
    total := total + state;
  end for;
  x := total / repeats;
end nestedSteps;

function singleLoopSteps "The same repeats, as one loop over every step"
  input Real x0;
  input Real h;
  input Real tEnd;
  input Integer repeats;
  input Integer maxSteps = 10000000;
  output Real x;
protected
  Real t;
  Real state;
  Real total;
  Integer done;
algorithm
  total := 0;
  done := 0;
  state := x0;
  t := 0;
  for k in 1:maxSteps loop
    if t >= tEnd then
      total := total + state;
      done := done + 1;
      if done >= repeats then
        break;
      end if;
      state := x0;
      t := 0;
    end if;
    state := state - h * state;
    t := t + h;
  end for;
  x := total / repeats;
end singleLoopSteps;

model Nested
  parameter Integer repeats = 3 annotation(Evaluate = true);
  output Real x;
equation
  x = nestedSteps(1, 0.25, 1, repeats);
end Nested;

model SingleLoop
  parameter Integer repeats = 3 annotation(Evaluate = true);
  output Real x;
equation
  x = singleLoopSteps(1, 0.25, 1, repeats);
end SingleLoop;

model NestedTunable
  parameter Integer repeats = 3;
  output Real x;
equation
  x = nestedSteps(1, 0.25, 1, repeats);
end NestedTunable;
"#;

fn value(model: &str) -> f64 {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(MODELS, "BoundedStepLoops.mo")
        .unwrap_or_else(|error| panic!("{model} should compile: {error}"));
    let probe = eval_dae_at(&compiled.dae, &SimOptions::default(), &[], 0.0)
        .unwrap_or_else(|error| panic!("{model} should evaluate: {error}"));
    assert!(probe.report.error.is_none(), "{:?}", probe.report.error);
    probe
        .report
        .solver_y
        .iter()
        .find(|slot| slot.name == "x")
        .unwrap_or_else(|| panic!("{model} has no x"))
        .value
}

#[test]
fn an_evaluated_repeat_count_nests_the_step_loop_as_one_loop_computes_it() {
    let nested = value("Nested");
    assert_eq!(nested.to_bits(), value("SingleLoop").to_bits());
    assert_eq!(nested, 0.316_406_25);
}

#[test]
fn a_settable_repeat_count_bounds_no_loop() {
    let error = Compiler::new()
        .model("NestedTunable")
        .compile_str(MODELS, "BoundedStepLoops.mo")
        .expect_err("a settable parameter bounds no loop (MLS 11.2.2)");
    let CompilerError::CompileDiagnosticsError { failures, .. } = &error else {
        panic!("expected checked source diagnostics: {error}");
    };
    let failure = failures
        .iter()
        .find(|failure| failure.model_name == "NestedTunable")
        .unwrap_or_else(|| panic!("NestedTunable is refused: {error}"));
    assert!(
        failure
            .error_code
            .as_deref()
            .is_some_and(|code| code.ends_with("ED019")),
        "{error}"
    );
    assert!(
        failure.error.contains("loop range reads a value"),
        "{error}"
    );
}
