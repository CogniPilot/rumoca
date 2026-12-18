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

  model EvaluatedInteger "The same call with an evaluated Integer argument"
    parameter Integer n = 2 annotation(Evaluate = true);
    input Real u = 1;
    output Real y;
  equation
    y = pick(n, u);
  end EvaluatedInteger;
end UnprintedRefresh;
"#;

fn render(model: &str) -> Result<Vec<RenderedTargetFile>, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "UnprintedRefresh.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    rumoca::render_target_files(&compiled, model, "c-ode", None)
        .map_err(|error| format!("{error:#}"))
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
