//! Only `cuda-ode` renders the per-lane view: a custom Solve target that
//! declares `initialization` keeps the generic renderer and its gate.

use rumoca::Compiler;
use std::fs;

#[test]
fn a_custom_target_declaring_initialization_keeps_the_residual_gate() {
    let compiled = Compiler::new()
        .model("Coupled")
        .compile_str(
            r#"
model Coupled
  Real x(start = 1, fixed = true);
  Real a(start = 1);
equation
  der(x) = -a;
  a + a * a * a = x;
end Coupled;
"#,
            "Coupled.mo",
        )
        .expect("the compiler accepts the model");
    let directory = tempfile::tempdir().expect("temporary target directory");
    let target = directory.path().join("lane-probe");
    fs::create_dir_all(&target).expect("create target directory");
    // The template renders the exact assignments alone; `cuda-ode`'s lane
    // gate would admit the coupled block it cannot render.
    fs::write(
        target.join("probe.txt.jinja"),
        "{{ solve_blocks.continuous.algebraic_assignments is none }}\n",
    )
    .expect("write probe template");
    fs::write(
        target.join("target.toml"),
        r#"version = 1
ir = "solve"
reads = ["solve"]
name = "lane-probe"
description = "Solve target that declares initialization"

[capabilities]
continuous_states = true
residual_equations = false
exact_algebraic_assignments = true
parameter_initialization = true
scalar_fallback = true
external_functions = false
external_tables = false
random = false
initialization = true
events = true
runtime_events = true
clocks = false
dynamic_ranges = false
dynamic_derivative_subscripts = false
forward_ad = false
reverse_ad = false
dynamic_control_flow = false
host_callbacks = false

[capabilities.tensor]
matmul = "scalar"
linsolve = "unsupported"
elementwise = "scalar"
stencil = "scalar"
reductions = "scalar"
layout = "row-major"
supports_dynamic_shapes = false
sparse = false
dtypes = ["f64"]

[[files]]
path = "probe.txt"
template = "probe.txt.jinja"
"#,
    )
    .expect("write target manifest");
    let error = rumoca::render_target_files(
        &compiled,
        "Coupled",
        target.to_str().expect("utf-8 target path"),
        None,
    )
    .expect_err("the generic gate refuses a coupled algebraic block");
    assert!(
        error
            .to_string()
            .contains("unsupported-feature:residual_equations"),
        "unexpected refusal: {error:#}"
    );
}
