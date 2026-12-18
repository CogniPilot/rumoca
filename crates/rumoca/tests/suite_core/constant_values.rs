//! Constant pure calls fold to literals at construction, a declaration bound
//! to a literal is read as that literal, and a product whose factor is proven
//! zero is omitted from matching and from the executed programs (SPEC_0043 §4,
//! SPEC_0032). A slider loop whose base orientation comes from a zero-argument
//! record call therefore tears into a two-angle block whose sweep settles on
//! every call, with the slide solved alone.

use rumoca::Compiler;
use rumoca_sim::{
    SimOptions, SimSolverMode, lower_dae_for_simulation, simulate_dae_with_diagnostics,
};

const CONSTANT_CALLS: &str = "
model ConstantCalls
  record Orientation
    Real T[3, 3];
    Real w[3];
  end Orientation;
  function unitOrientation
    output Orientation R;
  algorithm
    R := Orientation(T = identity(3), w = zeros(3));
  end unitOrientation;
  function scaled
    input Real k;
    output Real y[3];
  algorithm
    y := {k, 2*k, 0};
  end scaled;
  Orientation R;
  Real v[3];
  Real u[3];
  Real s;
  Real a(start = 1, fixed = true);
  Real b;
equation
  R = unitOrientation();
  v = scaled(2.0);
  u = scaled(time);
  a = R.T[1, 1]*s + 1;
  b = R.T[1, 2]*s + R.T[2, 2]*a;
  der(a) = -b + v[1] + u[1];
end ConstantCalls;";

const FAILING_CALL: &str = "
model FailingCall
  function negative
    input Real k;
    output Real y;
  algorithm
    assert(k < 0, \"k must be negative\");
    y := k;
  end negative;
  Real z;
  Real x(start = 0, fixed = true);
equation
  z = negative(1.0);
  der(x) = z;
end FailingCall;";

/// A slider loop: a driven crank ends at `pb`; a link of two revolute angles
/// `a1` (about z) and `a2` (about y) reaches back to a slide `s` along x whose
/// base orientation is a zero-argument record call.
const SLIDER_LOOP: &str = "
model SliderLoop
  record Orientation
    Real T[3, 3];
    Real w[3];
  end Orientation;
  function unitOrientation
    output Orientation R;
  algorithm
    R := Orientation(T = identity(3), w = zeros(3));
  end unitOrientation;
  function planarRotation
    input Real e[3];
    input Real angle;
    output Real T[3, 3];
  algorithm
    T := outerProduct(e, e) + (identity(3) - outerProduct(e, e))*cos(angle) - skew(e)*sin(angle);
    annotation(Inline = true);
  end planarRotation;
  function resolve1
    input Real T[3, 3];
    input Real v[3];
    output Real v1[3];
  algorithm
    v1 := transpose(T)*v;
    annotation(Inline = true);
  end resolve1;
  final parameter Real ex[3] = {1, 0, 0};
  final parameter Real ey[3] = {0, 1, 0};
  final parameter Real ez[3] = {0, 0, 1};
  parameter Real r1[3] = {0, 0.5, 0.1};
  parameter Real r2[3] = {0, 0.2, 0};
  parameter Real r3[3] = {-1, 0.3, 0.1};
  parameter Real base[3] = {1.2, 0, 0};
  Orientation world;
  Real phi(start = 0, fixed = true);
  Real T1[3, 3];
  Real Ta[3, 3];
  Real Tb[3, 3];
  Real T3[3, 3];
  Real pb[3];
  Real prev[3];
  Real a1(start = 0);
  Real a2(start = 0);
  Real s(start = -0.2);
equation
  world = unitOrientation();
  der(phi) = 0.5;
  T1 = planarRotation(ex, phi);
  pb = resolve1(T1, r1);
  Ta = planarRotation(ey, a2)*world.T;
  Tb = planarRotation(ez, a1);
  T3 = Tb*Ta;
  prev = base + resolve1(world.T, ex*s) + resolve1(world.T, r2);
  pb = prev + resolve1(T3, r3);
end SliderLoop;";

fn lowered(model: &str, source: &str) -> rumoca_ir_solve::SolveModel {
    let compiled = match Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
    {
        Ok(compiled) => compiled,
        Err(error) => panic!("compile {model}: {error:#}"),
    };
    match lower_dae_for_simulation(&compiled.dae, &SimOptions::default()) {
        Ok(lowered) => lowered,
        Err(error) => panic!("lower {model}: {error:#}"),
    }
}

/// Pure-call operations the continuous residual programs execute.
fn pure_calls(model: &rumoca_ir_solve::SolveModel) -> usize {
    serde_json::to_string(&model.problem.continuous.implicit_rhs)
        .expect("the residual programs serialize")
        .matches("\"PureCall\"")
        .count()
}

fn slot(model: &rumoca_ir_solve::SolveModel, name: &str) -> usize {
    let names = model
        .problem
        .solver_named_report(0..model.solver_scalar_count())
        .unwrap();
    let Some(slot) = names.iter().position(|candidate| candidate == name) else {
        panic!("`{name}` has a solver slot");
    };
    slot
}

#[test]
fn constant_calls_fold_and_literal_bindings_are_read_as_literals() {
    let model = lowered("ConstantCalls", CONSTANT_CALLS);
    // The zero-argument record call and the all-literal call fold; the call
    // reading `time` stays a call.
    assert!(pure_calls(&model) > 0, "`scaled(time)` is not a constant");
    let without_time = CONSTANT_CALLS.replace("u = scaled(time);", "u = zeros(3);");
    assert_eq!(pure_calls(&lowered("ConstantCalls", &without_time)), 0);
    // `R.T[1, 2]` is bound to the literal 0, so `b` does not read `s`: `s` is
    // solved alone from the row of `a`, and `b` from its own row.
    let blocks = &model
        .problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks();
    for name in ["s", "b"] {
        let index = slot(&model, name);
        let Some(block) = blocks.iter().find(|block| block.y_indices.contains(&index)) else {
            panic!("`{name}` is projected");
        };
        assert_eq!(block.y_indices, [index], "`{name}` is a singleton block");
    }
}

const TUNABLE_BINDING: &str = "
model TunableBinding
  function bases
    input Integer m;
    output Integer n;
  algorithm
    n := if m > 2 and mod(m, 2) == 0 then 2*bases(div(m, 2)) else 1;
  end bases;
  parameter Integer m = 12 annotation(Evaluate = true);
  parameter Real gain = 0.5;
  parameter Real rate = bases(m)*gain;
  Real x(start = 0, fixed = true);
equation
  der(x) = rate;
end TunableBinding;";

#[test]
fn a_constant_call_in_a_tunable_parameter_binding_folds_and_keeps_the_binding_settable() {
    let compiled = Compiler::new()
        .model("TunableBinding")
        .compile_str(TUNABLE_BINDING, "TunableBinding.mo")
        .expect("the model is well formed");
    // `bases(12)` is a recursive constant call: it folds to 4, so the update
    // row of `rate` reads only `gain`, which stays settable.
    for (gain, expected) in [(None, 2.0), (Some(2.0), 8.0)] {
        let options = SimOptions {
            t_end: 1.0,
            param_overrides: gain
                .map(|gain| vec![("gain".to_string(), gain)])
                .unwrap_or_default(),
            ..SimOptions::default()
        };
        let result =
            simulate_dae_with_diagnostics(&compiled.dae, &options).expect("the binding simulates");
        let x = result
            .names
            .iter()
            .position(|name| name == "x")
            .expect("x is recorded");
        let last = *result.data[x].last().expect("a sample");
        assert!(
            (last - expected).abs() < 1e-6,
            "gain {gain:?}: x(1) = {last}"
        );
    }
}

#[test]
fn a_constant_call_that_fails_is_a_compile_error_naming_the_call() {
    let compiled = Compiler::new()
        .model("FailingCall")
        .compile_str(FAILING_CALL, "FailingCall.mo")
        .expect("the model is well formed");
    let error = lower_dae_for_simulation(&compiled.dae, &SimOptions::default())
        .expect_err("the call fails whenever it runs");
    let message = format!("{error:#}");
    assert!(
        message.contains("constant call of `") && message.contains("negative"),
        "{message}"
    );
}

#[test]
fn a_slider_loop_tears_into_two_angles_and_settles_without_dense_fallback() {
    let model = lowered("SliderLoop", SLIDER_LOOP);
    let blocks = &model
        .problem
        .continuous
        .algebraic_projection_plan
        .blocks
        .scalar_blocks();
    let (a1, a2, s) = (slot(&model, "a1"), slot(&model, "a2"), slot(&model, "s"));
    let coupled = blocks
        .iter()
        .find(|block| block.y_indices.contains(&a1))
        .expect("the link angles are projected");
    let tearing = coupled.tearing.as_ref().expect("the loop block is torn");
    assert!(coupled.y_indices.contains(&a2));
    assert!(!coupled.y_indices.contains(&s), "the slide leaves the loop");
    assert_eq!(tearing.tear_y_indices.len(), 2);
    assert_eq!(tearing.residual_rows.len(), 2);
    let slide = blocks
        .iter()
        .find(|block| block.y_indices.contains(&s))
        .expect("the slide is projected");
    assert_eq!(slide.y_indices, [s], "the slide is solved alone");
    assert!(crate::proven_tearing::assert_every_step_is_proven(&model) > 0);

    let compiled = Compiler::new()
        .model("SliderLoop")
        .compile_str(SLIDER_LOOP, "SliderLoop.mo")
        .unwrap();
    rumoca_solver::runtime::hotpath_stats::reset_torn_declines();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            solver_mode: SimSolverMode::Bdf,
            t_end: 1.0,
            dt: Some(0.05),
            ..Default::default()
        },
    )
    .expect("the slider loop simulates");
    assert_eq!(
        rumoca_solver::runtime::hotpath_stats::torn_declines(),
        0,
        "every torn sweep settles the loop"
    );
    let column = |name: &str| {
        let index = result.names.iter().position(|n| n == name).unwrap();
        &result.data[index]
    };
    // The crank end stays on the link: |pb - prev| equals |r3|.
    let r3 = (1.0_f64 + 0.09 + 0.01).sqrt();
    for step in 0..result.times.len() {
        let gap = (1..=3)
            .map(|axis| {
                let d =
                    column(&format!("pb[{axis}]"))[step] - column(&format!("prev[{axis}]"))[step];
                d * d
            })
            .sum::<f64>()
            .sqrt();
        assert!((gap - r3).abs() < 1e-6, "loop closure {gap} at step {step}");
    }
}

/// The `Modelica.Media` `BaseProperties` mass-fraction assertion: its message
/// names the substance through a constant String array indexed by the
/// expanded loop index, so the selected element is a literal of the message.
const INDEXED_STRING_CONSTANT_MESSAGE: &str = r#"
package IndexedNames
  constant String substanceNames[2] = {"air", "water"};
  constant String mediumName = "moist air";
  model Fractions
    Real X[2](start = {1.0, 0.5}, each fixed = true);
  equation
    for i in 1:2 loop
      der(X[i]) = -X[i];
      assert(X[i] >= 0.4, "X[" + String(i) + "] of " + substanceNames[i] + " in " + mediumName);
    end for;
  end Fractions;
end IndexedNames;
model IndexedStringMessage
  IndexedNames.Fractions fractions;
end IndexedStringMessage;
"#;

#[test]
fn a_constant_string_array_element_renders_in_an_assertion_message() {
    let compiled = Compiler::new()
        .model("IndexedStringMessage")
        .compile_str(INDEXED_STRING_CONSTANT_MESSAGE, "IndexedStringMessage.mo")
        .expect("IndexedStringMessage compiles");
    // X[2] = 0.5*exp(-t) falls below 0.4 at t = ln(1.25) < 1; X[1] never does.
    let error = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect_err("X[2] crosses its bound");
    let message = error.to_string();
    assert!(
        message.contains("X[2] of water in moist air"),
        "the message selects the second substance name: {message}"
    );
}

const FUNCTION_BODY_CONSTANT_CALL: &str = "
model FunctionBodyConstantCall
  function table
    input Real k;
    output Real y[3];
  algorithm
    y := {k, 2*k, 3*k};
  end table;
  function gain
    input Real u;
    output Real y;
  algorithm
    y := u*table(2.0)[2];
  end gain;
  Real y;
equation
  y = gain(time);
end FunctionBodyConstantCall;";

/// Typed pure-call operations the function bodies of a lowered model hold.
fn body_calls(model: &rumoca_ir_solve::SolveModel) -> usize {
    serde_json::to_string(&model.pure_calls)
        .expect("the pure-call table serializes")
        .matches("\"operation\":\"call\"")
        .count()
}

#[test]
fn a_constant_call_in_a_function_body_folds_once_instead_of_running_per_invocation() {
    let model = lowered("FunctionBodyConstantCall", FUNCTION_BODY_CONSTANT_CALL);
    assert_eq!(
        body_calls(&model),
        0,
        "`table(2.0)` is the same in every invocation of `gain`"
    );
    let compiled = Compiler::new()
        .model("FunctionBodyConstantCall")
        .compile_str(FUNCTION_BODY_CONSTANT_CALL, "FunctionBodyConstantCall.mo")
        .expect("the model is well formed");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("the model simulates");
    let y = result.names.iter().position(|n| n == "y").expect("y");
    let last = *result.data[y].last().expect("a sample");
    assert!((last - 4.0).abs() < 1e-9, "y(1) = 2*2*1: {last}");
}

const CONDITIONAL_DISCRETE_CALL: &str = r#"
model ConditionalDiscreteCall
  function table
    input Integer first;
    output Integer values[3];
  algorithm
    assert(first > 0, "The table must start above zero", CHECK_LEVEL);
    for i in 1:3 loop
      values[i] := first + i;
    end for;
  end table;
  function useTable
    input Real u;
    output Real value;
  algorithm
    if u > 0.5 then
      value := table(TABLE_START)[2];
    else
      value := u;
    end if;
  end useTable;
  Real value;
equation
  value = useTable(time);
end ConditionalDiscreteCall;
"#;

#[test]
fn closed_integer_tables_fold_inside_runtime_branches() {
    let model = "ConditionalDiscreteCall";
    let source = CONDITIONAL_DISCRETE_CALL
        .replace("CHECK_LEVEL", "AssertionLevel.error")
        .replace("TABLE_START", "4");
    assert_eq!(body_calls(&lowered(model, &source)), 0);

    let compiled = Compiler::new()
        .model(model)
        .compile_str(&source, "ConditionalDiscreteCall.mo")
        .expect("the model is well formed");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..Default::default()
        },
    )
    .expect("the selected branch evaluates its table");
    let value = result
        .names
        .iter()
        .position(|name| name == "value")
        .unwrap();
    assert_eq!(result.data[value].last(), Some(&6.0));
}

#[test]
fn failing_assertions_and_warnings_keep_their_conditional_call() {
    for level in ["AssertionLevel.error", "AssertionLevel.warning"] {
        let source = CONDITIONAL_DISCRETE_CALL
            .replace("CHECK_LEVEL", level)
            .replace("TABLE_START", "0");
        assert!(
            body_calls(&lowered("ConditionalDiscreteCall", &source)) > 0,
            "{level}"
        );
    }
}

#[test]
fn an_invariant_array_guard_exposes_the_pressure_constraint_at_initialization() {
    let source = r#"
model ConstantPortMode
  Real p1(start=1,fixed=true);
  Real p2(start=1,fixed=false);
  Real m;
  Real height[1];
  Boolean regular[1];
equation
  height=zeros(1);
  for i in 1:1 loop
    regular[i]=0>=height[i];
  end for;
  der(p1)=-m;
  der(p2)=m;
  if regular[1] then
    p1=p2;
  else
    m=0;
  end if;
end ConstantPortMode;
"#;
    let compiled = Compiler::new()
        .model("ConstantPortMode")
        .compile_str(source, "ConstantPortMode.mo")
        .expect("balanced conditional constraint");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.0,
            ..Default::default()
        },
    )
    .expect("the active pressure constraint determines zero flow");
    for (name, expected) in [("p1", 1.0), ("p2", 1.0), ("m", 0.0)] {
        let column = result.names.iter().position(|n| n == name).unwrap();
        assert_eq!(result.data[column][0], expected, "{name}");
    }
}

#[test]
fn array_guards_keep_their_element_and_runtime_values() {
    let source = r#"
model ArrayGuards
  Boolean enabled[2];
  Boolean running[1];
  parameter Real threshold = 2;
  Boolean positive[1];
  Real parameterOutput;
  Real fixedOutput;
  Real switchedOutput;
equation
  for i in 1:2 loop
    enabled[i] = i == 1;
  end for;
  running[1] = time >= 0.5;
  positive[1] = threshold > 0;
  parameterOutput = if positive[1] then 7 else 9;
  fixedOutput = (if enabled[1] then 10 else 20) + (if enabled[2] then 1 else 2);
  switchedOutput = if running[1] then 5 else 3;
end ArrayGuards;
"#;
    let compiled = Compiler::new()
        .model("ArrayGuards")
        .compile_str(source, "ArrayGuards.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            param_overrides: vec![("threshold".to_string(), -2.0)],
            ..Default::default()
        },
    )
    .unwrap();
    let samples = |name| &result.data[result.names.iter().position(|n| n == name).unwrap()];
    assert!(samples("fixedOutput").iter().all(|&value| value == 12.0));
    assert_eq!(samples("parameterOutput").first(), Some(&9.0));
    assert_eq!(samples("switchedOutput").first(), Some(&3.0));
    assert_eq!(samples("switchedOutput").last(), Some(&5.0));
}

/// An LU factorization written with scalar element writes, as a numerics
/// library would, called with a constant size: constant folding evaluates it
/// at compile time. Loops run over full ranges behind guards, since a range
/// that starts at a loop variable is not accepted here.
const CONSTANT_LU: &str = "
model ConstantLu
  function factorResidual
    input Integer n;
    output Real residual;
  protected
    Real A[n, n];
    Real work[n, n];
    Real x[n];
    Real factor;
    Real s;
  algorithm
    for i in 1:n loop
      for j in 1:n loop
        A[i, j] := if i == j then 4.0 + i * 1.0e-3 else 1.0 / (1.0 + abs(i - j));
      end for;
    end for;
    work := A;
    x := fill(1.0, n);
    for column in 1:n loop
      for row in 1:n loop
        if row > column then
          factor := work[row, column] / work[column, column];
          for j in 1:n loop
            if j > column then
              work[row, j] := work[row, j] - factor * work[column, j];
            end if;
          end for;
          x[row] := x[row] - factor * x[column];
        end if;
      end for;
    end for;
    for k in 1:n loop
      s := x[n - k + 1];
      for j in 1:n loop
        if j > n - k + 1 then
          s := s - work[n - k + 1, j] * x[j];
        end if;
      end for;
      x[n - k + 1] := s / work[n - k + 1, n - k + 1];
    end for;
    residual := max(abs(A * x - fill(1.0, n)));
  end factorResidual;
  Real r = factorResidual(20);
end ConstantLu;";

/// Constant folding of a call whose body writes array elements in loops does
/// work proportional to the elements written, not to the elements written
/// times the size of the array: a write is checked where it lands, the rest of
/// the array was checked when it was produced. Counted, not timed: an n = 20
/// elimination writes about n^3 / 3 elements, and the bound is 20 n^3 cells.
#[test]
fn a_constant_elimination_checks_the_elements_it_writes_not_the_whole_array() {
    let compiled = Compiler::new()
        .model("ConstantLu")
        .compile_str(CONSTANT_LU, "ConstantLu.mo")
        .expect("the constant elimination compiles");
    let (residual, work) = compiled.dae.inspect(|view| {
        let calls = (0..view.expression_count())
            .map(|index| view.expression_id(index).unwrap())
            .filter(|id| {
                let expression = view.expression(*id).unwrap();
                expression.function_scope().is_none()
                    && matches!(
                        expression.operation(),
                        rumoca_ir_dae::ExpressionOperation::Call { .. }
                    )
            })
            .collect::<Vec<_>>();
        assert_eq!(calls.len(), 1, "one model-level call");
        let mut evaluator = rumoca_eval_dae::NumericEvaluator::new(view);
        let residual = evaluator
            .expression(calls[0])
            .expect("the constant elimination evaluates");
        (residual, evaluator.work())
    });
    assert_eq!(residual.len(), 1);
    assert!(
        residual[0] < 1.0e-12,
        "the elimination solves A x = 1: {residual:?}"
    );
    let n: u64 = 20;
    eprintln!(
        "constant evaluation checked {} cells for n = {n}",
        work.cells_checked
    );
    assert!(
        work.cells_checked <= 20 * n * n * n,
        "constant evaluation checked {} cells for an n = {n} elimination; \
         an element write must not check the whole array",
        work.cells_checked
    );
    eprintln!(
        "constant evaluation scanned {} cells for absence for n = {n}",
        work.cells_scanned_for_absence
    );
    assert!(
        work.cells_scanned_for_absence <= 20 * n * n * n,
        "constant evaluation scanned {} cells for absence for an n = {n} elimination; \
         an element write must not scan the whole array",
        work.cells_scanned_for_absence
    );
}

const UNASSIGNED_CELLS: &str = "
model UnassignedCells
  function filledOneByOne \"an unassigned local array, filled element by element\"
    input Integer n;
    output Real y;
  protected
    Real a[n];
  algorithm
    for i in 1:n loop
      a[i] := i;
    end for;
    y := sum(a);
  end filledOneByOne;
  Real filled = filledOneByOne(4);
end UnassignedCells;";

/// The count of unassigned cells a value carries follows each write: an
/// array filled element by element is fully assigned when the last element
/// is written. (Writing an unassigned value into an element is refused at
/// translation, so evaluation never sees it.)
#[test]
fn an_array_update_keeps_its_count_of_unassigned_cells() {
    let compiled = Compiler::new()
        .model("UnassignedCells")
        .compile_str(UNASSIGNED_CELLS, "UnassignedCells.mo")
        .expect("the unassigned-cell model compiles");
    let filled = compiled.dae.inspect(|view| {
        let calls = (0..view.expression_count())
            .map(|index| view.expression_id(index).unwrap())
            .filter(|id| {
                let expression = view.expression(*id).unwrap();
                expression.function_scope().is_none()
                    && matches!(
                        expression.operation(),
                        rumoca_ir_dae::ExpressionOperation::Call { .. }
                    )
            })
            .collect::<Vec<_>>();
        assert_eq!(calls.len(), 1, "one model-level call");
        rumoca_eval_dae::NumericEvaluator::new(view)
            .expression(calls[0])
            .map_err(|error| error.to_string())
    });
    assert_eq!(
        filled,
        Ok(vec![10.0]),
        "an array filled element by element is fully assigned"
    );
}
