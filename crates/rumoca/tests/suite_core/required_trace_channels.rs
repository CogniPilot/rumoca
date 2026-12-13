//! The channels a simulation trace of a model must record (#1002): every
//! scalar of each source state and output, by the model's own scalar naming.
//! Algebraic variables, parameters and generated variables are not required.

use rumoca::Compiler;

#[test]
fn a_model_requires_its_source_states_and_outputs_scalar_by_scalar() {
    let source = r#"model M
  parameter Real k = 2;
  Real x(start = 1, fixed = true);
  Real v[2](each start = 0, each fixed = true);
  Real z;
  output Real y;
equation
  der(x) = -k * x;
  der(v) = {x, -x};
  z = 2 * x;
  y = z + v[1];
end M;
"#;
    let compiled = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .expect("compiles");
    let mut required = compiled.dae.inspect(|view| view.required_trace_channels());
    required.sort();
    assert_eq!(required, ["v[1]", "v[2]", "x", "y"]);
}
