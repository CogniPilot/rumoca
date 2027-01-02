use rumoca::Compiler;
use rumoca_ir_solve::SolveOperation;
use std::{fs, process::Command};

fn native_rhs(source: &str, x: f64) -> Result<f64, String> {
    let compiled = Compiler::new()
        .model("Probe")
        .compile_str(source, "Probe.mo")
        .expect("the public compiler accepts the function");
    let probe = rumoca_sim::eval_dae_at(
        &compiled.dae,
        &rumoca_sim::SimOptions::default(),
        &[("x".to_owned(), x)],
        0.0,
    )
    .expect("the canonical runtime prepares the model");
    if let Some(error) = probe.report.error {
        return Err(error);
    }
    assert_eq!(probe.report.derivatives.len(), 1);
    Ok(probe.report.derivatives[0].value)
}

fn run_rhs(source: &str, probes: &str) {
    let compiled = Compiler::new()
        .model("Probe")
        .compile_str(source, "Probe.mo")
        .expect("the public compiler accepts the function");
    let files = rumoca::render_target_files(&compiled, "Probe", "c-ode", None)
        .expect("the scalar target preserves the function");
    let content = |path: &str| {
        files
            .iter()
            .find(|file| file.path == path)
            .unwrap()
            .content
            .as_str()
    };
    let header = content("Probe_ode.h");
    let implementation = content("Probe_ode.c").replace("#include \"Probe_ode.h\"", "");
    let driver = format!("{header}\n{implementation}\nint main(void) {{\n{probes}\n}}\n");
    let work = tempfile::tempdir().unwrap();
    let input = work.path().join("probe.c");
    let binary = work.path().join("probe");
    fs::write(&input, driver).unwrap();
    let compilation = Command::new("cc")
        .args(["-std=c99", "-Wall", "-Wextra", "-Wpedantic", "-Werror"])
        .arg(&input)
        .arg("-lm")
        .arg("-o")
        .arg(&binary)
        .output()
        .unwrap();
    assert!(
        compilation.status.success(),
        "{}",
        String::from_utf8_lossy(&compilation.stderr)
    );
    let execution = Command::new(binary).output().unwrap();
    assert!(
        execution.status.success(),
        "RHS semantic probe returned {:?}",
        execution.status.code()
    );
}

#[test]
fn exact_integer_arithmetic_survives_a_runtime_real_call() {
    run_rhs(
        r#"
function exactOffset
  input Real u;
  output Real y;
protected
  Integer k;
algorithm
  k := 9007199254740993;
  y := u + mod(k, 7);
end exactOffset;
model Probe
  Real x(start = 1, fixed = true);
equation
  der(x) = exactOffset(x);
end Probe;
"#,
        r#"
double y[RUMOCA_PROBE_Y_LEN] = {1.0};
double out[RUMOCA_PROBE_DERIVATIVE_LEN] = {0};
if (Probe_derivative_rhs(0.0, y, NULL, out) != 0) return 1;
return out[0] == 6.0 ? 0 : 2;
"#,
    );
}

#[test]
fn a_guarded_invalid_array_write_cannot_become_a_successful_rhs() {
    let source = r#"
function guardedWrite
  input Real u;
  output Real y;
protected
  Real a[1];
algorithm
  a[1] := u;
  for i in 1:2 loop
    if i == 1 or u > 0 then
      a[i] := u + 1;
    end if;
  end for;
  y := a[1];
end guardedWrite;
model Probe
  Real x(start = -1, fixed = true);
equation
  der(x) = guardedWrite(x);
end Probe;
"#;
    assert_eq!(native_rhs(source, -1.0).unwrap(), 0.0);
    assert!(
        native_rhs(source, 1.0).is_err(),
        "the active write must fault"
    );
    let compiled = Compiler::new()
        .model("Probe")
        .compile_str(source, "Probe.mo")
        .expect("the compiler retains the runtime-guarded write");
    for target in [
        "c-ode",
        "rust-ode",
        "rust-fixed-ode",
        "jax-ode",
        "casadi-ode",
    ] {
        let error = rumoca::render_target_files(&compiled, "Probe", target, None)
            .expect_err("scalar expansion cannot erase the active out-of-range write");
        assert!(
            error.to_string().contains("unsupported-feature:"),
            "{target}: {error:#}"
        );
    }
    assert_cuda_keeps_checked_call(&compiled);
}

#[test]
fn runtime_integer_conversions_retain_the_checked_domain_failure() {
    let source = r#"
function checkedInteger
  input Real u;
  output Real y;
protected
  Integer k;
algorithm
  k := integer(u);
  y := k;
end checkedInteger;
model Probe
  Real x(start = 1, fixed = true);
equation
  der(x) = checkedInteger(x);
end Probe;
"#;
    assert_eq!(native_rhs(source, -1.3).unwrap(), -2.0);
    assert!(
        native_rhs(source, 1.0e20).is_err(),
        "the i64 domain remains checked"
    );
    let compiled = Compiler::new()
        .model("Probe")
        .compile_str(source, "Probe.mo")
        .expect("the compiler represents the checked conversion");
    // Fixed Rust retains a typed call. Prove its checked floor conversion
    // and unchanged caller buffer on fault, then verify recovery.
    super::backend_template_runtime_regression::run_fixed_rust_ode_harness(
        &compiled,
        "Probe",
        r#"
        let p = generated::DEFAULT_P;
        for x in [-1.3, 1.0e20, -1.0e20, f64::NAN, f64::INFINITY, 2.8] {
            let mut out = [77.0];
            let status = generated::derivative_rhs_into(0.0, &[x], &p, &mut out);
            if x == -1.3 || x == 2.8 {
                assert_eq!(status, Ok(()));
                assert_eq!(out, [x.floor()]);
            } else {
                assert_eq!(status, Err(generated::SolveError));
                assert_eq!(out, [77.0]);
            }
        }
        "#,
        "fixed Rust checked integer conversion",
    );
    for target in ["c-ode", "rust-ode", "jax-ode", "casadi-ode"] {
        let error = rumoca::render_target_files(&compiled, "Probe", target, None)
            .expect_err("a scalar target cannot turn a checked conversion into an unbounded Real");
        assert!(
            error.to_string().contains("unsupported-feature:"),
            "{target}: {error:#}"
        );
    }
    assert_cuda_keeps_checked_call(&compiled);
}

#[test]
fn a_statically_inactive_invalid_write_is_not_expanded() {
    run_rhs(
        r#"
function staticGuard
  input Real u;
  output Real y;
protected
  Real a[1];
algorithm
  a[1] := u;
  for i in 1:2 loop
    if i == 1 then
      a[i] := u + 1;
    end if;
  end for;
  y := a[1];
end staticGuard;
model Probe
  Real x(start = -1, fixed = true);
equation
  der(x) = staticGuard(x);
end Probe;
"#,
        r#"
double y[RUMOCA_PROBE_Y_LEN] = {-1.0};
double out[RUMOCA_PROBE_DERIVATIVE_LEN] = {123.0};
if (Probe_derivative_rhs(0.0, y, NULL, out) != 0) return 1;
if (out[0] != 0.0) return 2;
y[0] = 1.0;
if (Probe_derivative_rhs(0.0, y, NULL, out) != 0) return 3;
return out[0] == 2.0 ? 0 : 4;
"#,
    );
}

#[test]
fn constant_only_function_loops_are_bounded_before_scalar_expansion() {
    let source = r#"
function constantLoop
  input Real u;
  output Real y;
protected
  Integer n;
algorithm
  n := 0;
  for i in 1:4000001 loop
    n := n + 1;
  end for;
  y := u + n;
end constantLoop;
model Probe
  Real x(start = 1, fixed = true);
equation
  der(x) = constantLoop(x);
end Probe;
"#;
    let compiled = Compiler::new()
        .model("Probe")
        .compile_str(source, "Probe.mo")
        .expect("canonical typed function loops remain compact");
    let error = rumoca::render_target_files(&compiled, "Probe", "c-ode", None)
        .expect_err("constant work must obey the scalar expansion budget");
    assert!(
        error.to_string().contains("unsupported-feature:"),
        "{error:#}"
    );
}

#[test]
fn vector_concatenation_stays_compact_across_extents() {
    let mut operation_counts = Vec::new();
    for n in [3, 170] {
        let source = format!(
            r#"
function stacked
  input Real x;
  output Real y;
protected
  Real a[{n}];
  Real b[{n}];
  Real v[2*{n}];
algorithm
  a := fill(x, {n});
  b := fill(x + 1.0, {n});
  v := cat(1, a, fill(0.0, 0), b);
  y := v[{n}] + 2*v[{n}+1];
end stacked;
model Probe
  Real x(start = 1, fixed = true);
equation
  der(x) = stacked(x);
end Probe;
"#
        );
        let compiled = Compiler::new()
            .model("Probe")
            .compile_str(&source, "Probe.mo")
            .unwrap();
        let lowered = rumoca_sim::lower_dae_for_simulation(&compiled.dae, &Default::default())
            .expect("the empty operand contributes no register");
        let owner =
            lowered
                .pure_calls
                .owners()
                .iter()
                .find(|owner| {
                    owner.body().operations().iter().any(|op| {
                        matches!(op.operation(), SolveOperation::Concatenate { axis: 0, .. })
                    })
                })
                .expect("one compact vector concatenation");
        assert!(owner.reverse().is_some());
        operation_counts.push(owner.body().operations().len());
        assert_eq!(native_rhs(&source, 2.0).unwrap(), 8.0);
    }
    assert_eq!(operation_counts[0], operation_counts[1]);
}

#[test]
fn tensor_call_views_and_products_preserve_row_major_values() {
    let source = r#"
function tensorViews
  input Real u;
  output Real y;
protected
  Real t[3,2];
  Real p[3];
  Real c[3];
  Real v[6];
  Real w[3];
  Real d[3,3];
  Real e[3,3];
algorithm
  t := transpose({{u,2,3},{4,5,6}});
  p := t*{1,2};
  c := cross({u,2,3},{4,5,6});
  v := cat(1,p,c);
  w := t[:,2];
  d := diagonal({u,2,3});
  e := identity(3);
  y := sum(v) + sum(w) + sum(d*{1,2,3}) + sum(e*{u,2,3});
end tensorViews;
model Probe
  Real x(start = 1, fixed = true);
equation
  der(x) = tensorViews(x);
end Probe;
"#;
    // Independently: sum(p)=u+35, sum(c)=1-u, sum(w)=15,
    // sum(d*{1,2,3})=u+13, sum(e*{u,2,3})=u+5.
    assert_eq!(native_rhs(source, 1.0).unwrap(), 71.0);
    assert_eq!(native_rhs(source, -2.0).unwrap(), 65.0);
    run_rhs(
        source,
        r#"
double y[RUMOCA_PROBE_Y_LEN] = {1.0};
double out[RUMOCA_PROBE_DERIVATIVE_LEN] = {0};
if (Probe_derivative_rhs(0.0, y, NULL, out) != 0) return 1;
if (out[0] != 71.0) return 2;
y[0] = -2.0;
if (Probe_derivative_rhs(0.0, y, NULL, out) != 0) return 3;
return out[0] == 65.0 ? 0 : 4;
"#,
    );
}

#[test]
fn finite_fold_break_and_runtime_branch_keep_the_carried_values() {
    let source = r#"
function boundedSum
  input Real u;
  output Real y;
protected
  Real a[5];
  Real s;
algorithm
  for i in 1:5 loop
    a[i] := u + i;
  end for;
  s := 0;
  for i in 1:5 loop
    if i == 4 then
      break;
    end if;
    s := s + a[i];
  end for;
  if u > 0 then
    y := s;
  else
    y := -s;
  end if;
end boundedSum;
model Probe
  Real x(start = 1, fixed = true);
equation
  der(x) = boundedSum(x);
end Probe;
"#;
    // Only indices 1,2,3 contribute, so s=3*u+6. The branch is strict.
    assert_eq!(native_rhs(source, 1.0).unwrap(), 9.0);
    assert_eq!(native_rhs(source, -3.0).unwrap(), 3.0);
    assert_eq!(native_rhs(source, 0.0).unwrap(), -6.0);
    run_rhs(
        source,
        r#"
double y[RUMOCA_PROBE_Y_LEN] = {1.0};
double out[RUMOCA_PROBE_DERIVATIVE_LEN] = {0};
if (Probe_derivative_rhs(0.0, y, NULL, out) != 0) return 1;
if (out[0] != 9.0) return 2;
y[0] = -3.0;
if (Probe_derivative_rhs(0.0, y, NULL, out) != 0) return 3;
if (out[0] != 3.0) return 4;
y[0] = 0.0;
if (Probe_derivative_rhs(0.0, y, NULL, out) != 0) return 5;
return out[0] == -6.0 ? 0 : 6;
"#,
    );
}

#[test]
fn a_map_can_call_a_loop_whose_break_preserves_local_definitions() {
    let source = r#"
function scanLane
  input Real u;
  input Integer lane;
  input Integer active;
  output Real total;
protected
  Integer row;
  Real value;
  Real values[4];
algorithm
  total := 0;
  values := {u, 2*u, 3*u, 4*u};
  for batch in 0:1 loop
    row := lane + 2*batch;
    if row > active then
      break;
    end if;
    value := values[row];
    total := total + value;
    total := total + value*value;
  end for;
end scanLane;

function sumLanes
  input Real u;
  output Real result;
protected
  Real totals[2];
  Integer active;
algorithm
  active := integer(u);
  for lane in 1:2 loop
    totals[lane] := scanLane(u, lane, active);
  end for;
  result := sum(totals);
end sumLanes;

model Probe
  Real x(start = 0, fixed = true);
equation
  der(x) = sumLanes(x);
end Probe;
"#;
    for (value, expected) in [(0.0, 0.0), (1.0, 2.0), (3.0, 144.0), (4.0, 520.0)] {
        assert_eq!(native_rhs(source, value).unwrap(), expected);
    }
    #[cfg(feature = "fmi")]
    {
        let compiled = Compiler::new()
            .model("Probe")
            .compile_str(source, "Probe.mo")
            .expect("the mapped call owns a checked loop");
        let files = rumoca::render_target_files(&compiled, "Probe", "fmi3", None)
            .expect("FMI emits the compact mapped call");
        let functions = files
            .iter()
            .find(|file| file.path.ends_with("/rmc_functions.c"))
            .expect("FMI emits the typed functions");
        assert!(functions.content.contains("size_t map_point"));
    }
}

/// cuda-ode keeps the checked body as a typed device function: the failing
/// call leaves NaN derivatives, which the lane status counts, instead of
/// being expanded away.
fn assert_cuda_keeps_checked_call(compiled: &rumoca::CompilationResult) {
    let files = rumoca::render_target_files(compiled, "Probe", "cuda-ode", None)
        .expect("cuda-ode renders the checked body as a device function");
    let kernel = &files[0].content;
    assert!(
        kernel.contains("rumoca_scalar_pure_") && kernel.contains("failures += !isfinite("),
        "cuda-ode must call the checked device function and report its failure"
    );
}

/// A generic step that takes its right-hand side, by
/// position and by name, gives one answer natively and in compiled C.
#[test]
fn a_generic_step_calls_the_function_it_is_given() {
    let source = r#"
package Generic
  partial function Rhs
    input Real x;
    output Real dx;
  end Rhs;
  function square
    extends Rhs;
  algorithm
    dx := x * x;
  end square;
  function negate
    extends Rhs;
  algorithm
    dx := -x;
  end negate;
  function step
    input Rhs f;
    input Real x;
    input Real h;
    output Real y;
  algorithm
    y := x + h * f(x);
  end step;
end Generic;
model Probe
  import Generic.*;
  Real x(start = 1, fixed = true);
equation
  der(x) = step(square, x, 0.5) + step(f = negate, x = x, h = 0.25);
end Probe;
"#;
    // x + x^2/2 + x - x/4
    assert_eq!(native_rhs(source, 2.0).unwrap(), 5.5);
    run_rhs(
        source,
        r#"
double y[RUMOCA_PROBE_Y_LEN] = {2.0};
double out[RUMOCA_PROBE_DERIVATIVE_LEN] = {0};
if (Probe_derivative_rhs(0.0, y, NULL, out) != 0) return 1;
return out[0] == 5.5 ? 0 : 2;
"#,
    );
}

/// A parameter bound to an array-valued call (#963) is assigned by one
/// update that evaluates the call once: after `init_params`, g = {2, 4}, so
/// der(x) at x = 2 is -g[1]*2 - g[2] = -8 (the elements swapped would give -10).
#[test]
fn an_array_valued_parameter_call_is_initialized_by_init_params() {
    run_rhs(
        r#"
function doubled
  input Real a[:];
  output Real b[size(a, 1)];
algorithm
  b := 2*a;
end doubled;
model Probe
  parameter Real k[2] = {1, 2};
  final parameter Real g[2] = doubled(k);
  Real x(start = 1, fixed = true);
equation
  der(x) = -g[1]*x - g[2];
end Probe;
"#,
        r#"
double p[RUMOCA_PROBE_P_LEN];
for (int i = 0; i < RUMOCA_PROBE_P_LEN; ++i) p[i] = Probe_default_p[i];
if (Probe_init_params(p) != 0) return 1;
double y[RUMOCA_PROBE_Y_LEN] = {2.0};
double out[RUMOCA_PROBE_DERIVATIVE_LEN] = {0};
if (Probe_derivative_rhs(0.0, y, p, out) != 0) return 2;
return out[0] == -8.0 ? 0 : 3;
"#,
    );
}

/// #1017: a multi-output call in a run-time if-equation branch makes the
/// branch condition an event, which the scalar ODE targets declare
/// unsupported. They refuse the model rather than evaluate an inactive
/// branch; the event-capable FMI targets run it (cli_target_fmi) and the
/// native runtime simulates it (suite_core).
#[test]
fn scalar_ode_targets_refuse_a_multi_output_call_behind_a_runtime_condition() {
    let source = r#"
function guarded
  input Real x;
  output Real a, b;
algorithm
  assert(x > 0, "the inactive branch's call was evaluated");
  a := 1 / x;
  b := 2 / x;
end guarded;
model Probe
  Real x(start = 1, fixed = true);
  Real a, b;
equation
  if x > 0 then
    (a, b) = guarded(x);
  else
    a = 0;
    b = 0;
  end if;
  der(x) = a + b;
end Probe;
"#;
    let compiled = Compiler::new()
        .model("Probe")
        .compile_str(source, "Probe.mo")
        .expect("the compiler accepts the balanced branches");
    for target in ["c-ode", "rust-ode"] {
        let error = rumoca::render_target_files(&compiled, "Probe", target, None)
            .expect_err("a scalar ODE target has no event support");
        assert!(
            error.to_string().contains("unsupported-feature:events"),
            "{target}: {error:#}"
        );
    }
}
