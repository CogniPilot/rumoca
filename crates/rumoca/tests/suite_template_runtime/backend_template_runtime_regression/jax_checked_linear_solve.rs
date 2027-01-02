//! The symbolic target carries the checked LinearSolve failure to the host.

use super::*;

const SOURCE: &str = r#"
model StatusSolve
  parameter Real a=0.0;
  Real x(start=0,fixed=true);
  Real y(start=0,fixed=true);
equation
  der(x)+a*der(y)=1;
  a*der(x)+der(y)=2;
end StatusSolve;
"#;

#[test]
fn jax_linear_solve_requires_consuming_status_in_eager_jit_and_ad() {
    let mut controls = Vec::new();
    for a in [0.0, 0.999999, 1.0] {
        let compiled = Compiler::new()
            .model("StatusSolve")
            .compile_str(
                &SOURCE.replace("a=0.0", &format!("a={a}")),
                "StatusSolve.mo",
            )
            .expect("compile coupled derivative system");
        let native = rumoca_sim::eval_dae_at(&compiled.dae, &Default::default(), &[], 0.0)
            .expect("native evaluator prepares")
            .report;
        if a == 1.0 {
            assert!(
                native
                    .error
                    .as_ref()
                    .is_some_and(|error| format!("{error:?}").contains("singular")),
                "{:?}",
                native.error
            );
        } else {
            assert!(native.error.is_none(), "{:?}", native.error);
            controls.push((
                a,
                native
                    .derivatives
                    .iter()
                    .map(|entry| entry.value)
                    .collect::<Vec<_>>(),
            ));
        }
    }
    let compiled = Compiler::new()
        .model("StatusSolve")
        .compile_str(SOURCE, "StatusSolve.mo")
        .expect("compile export fixture");
    let files = rumoca::render_target_files(&compiled, "StatusSolve", "jax-ode", None)
        .expect("render checked JAX status");
    let receipt = files
        .iter()
        .find(|file| file.path.ends_with("_jax_abi.json"))
        .expect("declared ABI receipt");
    let receipt: serde_json::Value =
        serde_json::from_str(&receipt.content).expect("valid ABI receipt");
    assert_eq!(receipt["rhs_abi"], "checked-status-v1");
    assert_eq!(receipt["requires_error_consumption"], true);
    let module = files
        .iter()
        .find(|file| file.path.ends_with(".py"))
        .unwrap();
    let work = tempfile::tempdir().unwrap();
    let path = work.path().join(&module.path);
    fs::write(&path, &module.content).unwrap();
    let driver = format!(
        "controls = {}
{DRIVER}",
        serde_json::to_string(&controls).unwrap()
    );
    let output = Command::new("python")
        .args(["-c", &driver])
        .arg(&path)
        .output()
        .expect("start generated JAX linear solve");
    println!("{}", String::from_utf8_lossy(&output.stdout));
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

const DRIVER: &str = r#"
import importlib.util, sys, numpy as np
import jax, jax.numpy as jnp
from jax.experimental import checkify
spec = importlib.util.spec_from_file_location('generated',sys.argv[1])
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)
assert m.RHS_REQUIRES_STATUS and m.RHS_ABI == "checked-status-v1"
args = lambda a: (0., jnp.zeros(2), jnp.zeros(0), jnp.asarray([a], dtype=jnp.float64))
for call in [m.rhs, jax.jit(m.rhs), m.rhs_checked, jax.jit(m.rhs_checked)]:
    for a, expected in controls:
        error, value = call(*args(a))
        error.throw()
        assert np.allclose(value, expected, rtol=1e-9, atol=1e-12), (a,value,expected)
    error, value = call(*args(1.0))
    assert error.get() is not None, ('singular system silently published',value)
for transform in [jax.jacfwd,jax.jacrev]:
    checked = checkify.checkify(transform(m.rhs_unchecked_math,argnums=3))
    for call in [checked,jax.jit(checked)]:
        error, value = call(*args(0.0))
        error.throw()
        assert np.allclose(value,[[-2.],[-1.]])
        error, value = call(*args(1.0))
        assert error.get() is not None
try:
    m.rhs_eager(*args(1.0))
except Exception as error:
    assert 'singular' in str(error)
else:
    raise AssertionError('host wrapper must consume the failure')
"#;

#[test]
fn casadi_linear_solve_checks_numeric_and_serialized_graphs() {
    let compiled = Compiler::new()
        .model("StatusSolve")
        .compile_str(SOURCE, "StatusSolve.mo")
        .expect("compile coupled derivative system");
    let (directory, _) = rendered_model_target(&compiled, "StatusSolve", "casadi-ode");
    run_python(
        &directory.path().join("StatusSolve_casadi_ode.py"),
        include_str!("casadi_checked_linear_solve.py"),
    );
}
