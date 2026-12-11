//! A parameter bound to an array-valued function call is initialized by one
//! program that evaluates the call once and stores every element (#963).
//! The Solve ODE targets assign it in their parameter initialization, as for a
//! binding of one element per program.

use rumoca::Compiler;

const SOURCE: &str = r#"
package ArrayParameterCall
  function doubled
    input Real a[:];
    output Real b[size(a, 1)];
  algorithm
    b := 2*a;
  end doubled;

  model Whole "binds the parameter to the array-valued call"
    parameter Real k[2] = {1, 2};
    final parameter Real g[2] = doubled(k);
    Real x(start = 1, fixed = true);
  equation
    der(x) = -g[1]*x - g[2];
  end Whole;

  model PerElement "binds each element to a subscript of the call"
    parameter Real k[2] = {1, 2};
    final parameter Real g[2] = {(doubled(k))[i] for i in 1:2};
    Real x(start = 1, fixed = true);
  equation
    der(x) = -g[1]*x - g[2];
  end PerElement;
end ArrayParameterCall;
"#;

const TARGETS: [&str; 5] = [
    "jax-ode",
    "casadi-ode",
    "c-ode",
    "rust-ode",
    "rust-fixed-ode",
];

fn compiled(model: &str) -> rumoca::CompilationResult {
    Compiler::new()
        .model(model)
        .compile_str(SOURCE, "ArrayParameterCall.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
}

#[test]
fn the_solve_ode_targets_initialize_a_parameter_bound_to_an_array_valued_call() {
    for model in ["ArrayParameterCall.Whole", "ArrayParameterCall.PerElement"] {
        let compiled = compiled(model);
        for target in TARGETS {
            rumoca::render_target_files(&compiled, model, target, None)
                .unwrap_or_else(|error| panic!("{model} on {target}: {error:#}"));
        }
    }
}

/// The binding stays one program with two outputs, so the call runs once.
#[test]
fn the_whole_binding_is_one_update_with_both_elements() {
    let compiled = compiled("ArrayParameterCall.Whole");
    let package = rumoca_phase_solve::lower_solve_package(&compiled.dae).expect("Whole lowers");
    let assignments = package
        .problem
        .initialization
        .update_assignments()
        .expect("the update and its targets agree");
    let widths: Vec<usize> = assignments.iter().map(|a| a.targets.len()).collect();
    assert!(
        widths.contains(&2),
        "one update assigns both elements of g: {widths:?}"
    );
}
