//! c-ode prints an algebraic refresh either as scalar exact assignments or as
//! the shared refresh kernel's blocks. A refresh with neither once rendered an
//! empty `refresh_algebraics`, leaving every output at zero with no error; it
//! is refused instead, at the assignment whose scalar lowering was refused.

use rumoca::Compiler;
use rumoca_compile::codegen::targets::RenderedTargetFile;

const SOURCE: &str = r#"
package UnprintedRefresh
  function pick
    input Integer n;
    input Real a;
    output Real s;
  protected
    Real v[3];
  algorithm
    for i in 1:3 loop
      v[i] := a * i;
    end for;
    s := v[min(n, 3)];
  end pick;

  model RunTimeInteger "The Integer argument is a parameter the function is not expanded for"
    parameter Integer n = 2;
    input Real u = 1;
    output Real y;
  equation
    y = pick(n, u);
  end RunTimeInteger;

  model StatesOnly "No algebraic or output slot: nothing to refresh"
    Real x(start = 1, fixed = true);
    Real v(start = 0, fixed = true);
  equation
    der(x) = v;
    der(v) = -x;
  end StatesOnly;

  model EvaluatedInteger "The same call with an evaluated Integer argument"
    parameter Integer n = 2 annotation(Evaluate = true);
    input Real u = 1;
    output Real y;
  equation
    y = pick(n, u);
  end EvaluatedInteger;
end UnprintedRefresh;
"#;

fn render_for(target: &str, model: &str) -> Result<Vec<RenderedTargetFile>, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "UnprintedRefresh.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    rumoca::render_target_files(&compiled, model, target, None)
        .map_err(|error| format!("{error:#}"))
}

fn render(model: &str) -> Result<Vec<RenderedTargetFile>, String> {
    render_for("c-ode", model)
}

#[test]
fn a_refresh_c_ode_cannot_print_is_refused_at_its_equation() {
    let error = render("UnprintedRefresh.RunTimeInteger").expect_err("nothing prints the refresh");
    assert!(
        error.contains("unsupported-feature:exact_algebraic_assignments")
            && error.contains("Integer argument 1"),
        "{error}"
    );
}

#[test]
fn the_same_call_with_an_evaluated_integer_prints_its_refresh() {
    let files = render("UnprintedRefresh.EvaluatedInteger").expect("the refresh prints");
    let source = files
        .iter()
        .find(|file| file.path.ends_with("_ode.c"))
        .expect("a C unit");
    let refresh = source
        .content
        .split("_refresh_algebraics(double time")
        .nth(1)
        .expect("a refresh function");
    let body = &refresh[..refresh.find("\n}\n").expect("the refresh ends")];
    assert!(body.contains("__out[0]"), "the refresh assigns y:\n{body}");
}

/// cuda-ode prints the same refresh as a staged lane step that calls the
/// function. The model has an output slot and no algebraic slot; the step once
/// printed only for a model with an algebraic slot, leaving `y` unassigned.
#[test]
fn a_lane_refresh_assigns_an_output_of_a_model_without_algebraic_slots() {
    let files =
        render_for("cuda-ode", "UnprintedRefresh.RunTimeInteger").expect("the refresh prints");
    let source = files
        .iter()
        .find(|file| file.path.ends_with("_ode.cu"))
        .expect("a CUDA unit");
    let refresh = source
        .content
        .split("_refresh(double time, double *batch_y, const double *batch_p)\n")
        .nth(1)
        .expect("a refresh function");
    let body = &refresh[..refresh.find("\n}\n").expect("the refresh ends")];
    assert!(
        body.contains("batch_y[0] = "),
        "the refresh assigns y:\n{body}"
    );
}

/// A model with only states has no refresh, so the cuda-ode derivative kernel
/// reads the lane's slots in place: no per-lane copy, no refresh call.
#[test]
fn a_lane_derivative_of_a_model_with_only_states_reads_its_slots_in_place() {
    let files = render_for("cuda-ode", "UnprintedRefresh.StatesOnly").expect("the model prints");
    let source = files
        .iter()
        .find(|file| file.path.ends_with("_ode.cu"))
        .expect("a CUDA unit");
    assert!(
        source
            .content
            .contains("const double *batch_y = batch_y_in;"),
        "the derivative kernel copies the lane before an empty refresh"
    );
}
