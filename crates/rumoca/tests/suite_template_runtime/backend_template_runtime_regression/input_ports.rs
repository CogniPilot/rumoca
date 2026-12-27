// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::{Compiler, rendered_model_target, run_python};

const MODEL: &str = r#"
model Ports
  parameter Real p = 2;
  input Real a[2] = zeros(2);
  input Real b = 0;
  Real x(start=0, fixed=true);
equation
  der(x) = p*a[1] + 3*a[2] - b;
end Ports;
"#;

fn check_ports(target: &str, driver: &str) {
    let compiled = Compiler::new()
        .model("Ports")
        .compile_str(MODEL, "Ports.mo")
        .expect("compile vector followed by scalar port");
    let (directory, files) = rendered_model_target(&compiled, "Ports", target);
    let module = files.iter().find(|f| f.path.ends_with(".py")).unwrap();
    let setup = r#"
import runpy, sys
m = runpy.run_path(sys.argv[1])
assert m["N_U"] == 3
assert m["INPUT_NAMES"] == ["a[1]", "a[2]", "b"]
rhs = m["rhs"]
"#;
    run_python(
        &directory.path().join(&module.path),
        &format!("{setup}{driver}"),
    );
}

#[test]
fn jax_vector_ports_preserve_scalar_positions_and_derivatives() {
    check_ports(
        "jax-ode",
        r#"
import jax
import jax.numpy as jnp
f = lambda u: rhs(0., jnp.zeros(1), u, jnp.array([2.]))[0]
u = jnp.array([4., 5., 6.])
assert float(jax.jit(f)(u)) == 17.
assert jax.grad(f)(u).tolist() == [2., 3., -1.]
"#,
    );
}

#[test]
fn casadi_vector_ports_preserve_scalar_positions_and_derivatives() {
    check_ports(
        "casadi-ode",
        r#"
import casadi as ca
u = ca.SX.sym("u", 3)
v = rhs(0., ca.SX.zeros(1), u, ca.DM([2.]))
run = ca.Function("run", [u], [v, ca.jacobian(v, u)])
value, derivative = run(ca.DM([4., 5., 6.]))
assert float(value) == 17.
assert derivative.full().tolist() == [[2., 3., -1.]]
"#,
    );
}
