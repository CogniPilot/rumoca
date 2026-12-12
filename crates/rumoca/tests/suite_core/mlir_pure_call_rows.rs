//! The MLIR target prints scalar operations only. A function call reaches it
//! inlined by the shared scalar lowering when the model's call owners come
//! with the problem, and is refused by name when they do not.

use rumoca::Compiler;
use rumoca_ir_solve::{ComputeBlock, ComputeNode, LinearOp};

const SOURCE: &str = r#"
function sumsq
  input Real v[:];
  output Real y;
algorithm
  y := sum(v[i] * v[i] for i in 1:size(v, 1)) + 0.5;
end sumsq;
model Probe
  Real x(start = 1, fixed = true);
  parameter Real k = 2;
equation
  der(x) = -k * sumsq({x, 2 * x});
end Probe;
"#;

fn compiled() -> rumoca::CompilationResult {
    Compiler::new()
        .model("Probe")
        .compile_str(SOURCE, "MlirPureCall.mo")
        .unwrap_or_else(|error| panic!("Probe compiles: {error:?}"))
}

fn pure_calls_in(block: &ComputeBlock) -> usize {
    block
        .nodes
        .iter()
        .filter_map(|node| match node {
            ComputeNode::ScalarPrograms(programs) => Some(programs),
            _ => None,
        })
        .flat_map(|programs| programs.programs().iter().flatten())
        .filter(|op| matches!(op, LinearOp::PureCall { .. }))
        .count()
}

#[test]
fn mlir_prints_a_function_call_inlined_from_the_models_call_owners() {
    let compiled = compiled();
    let package = rumoca_phase_solve::lower_solve_package(&compiled.dae).expect("Probe lowers");
    // The row this test is about: Solve IR keeps `sumsq` as a call (a
    // reduction body is not inlined during Solve lowering).
    assert_eq!(pure_calls_in(&package.problem.continuous.derivative_rhs), 1);

    let files = rumoca::render_target_files(&compiled, "Probe", "mlir", None)
        .expect("the MLIR target inlines the call through the shared scalar lowering");
    let [file] = files.as_slice() else {
        panic!("one MLIR file, got {}", files.len());
    };
    let derivative = file
        .content
        .split("func.func @eval_derivative(")
        .nth(1)
        .and_then(|body| body.split("func.return").next())
        .expect("the derivative entry is printed");
    // sumsq's body, the products and the + 0.5, printed in the derivative row.
    assert!(derivative.contains("arith.mulf"), "{derivative}");
    assert!(derivative.contains("arith.constant 0.5"), "{derivative}");

    // Without the call owners the same row is refused by name, before the
    // template sees an operation it cannot print.
    let artifacts = rumoca_sim::lower_solve_artifacts(&package.problem).expect("artifacts");
    let template = rumoca_phase_codegen::templates::builtin_target("mlir")
        .and_then(|target| target.template_source("mlir.mlir.jinja"))
        .expect("the built-in MLIR template");
    let error = rumoca_phase_codegen::render_solve_template_with_name(
        &package.problem,
        &artifacts,
        template,
        "Probe",
    )
    .expect_err("a call without its owner cannot be inlined")
    .to_string();
    assert!(
        error.contains("unsupported-feature:mlir.unlowerable-row") && error.contains("PureCall"),
        "{error}"
    );
}

/// Solve lowering issues this function's branch as a `FunctionConditional`
/// directly in the derivative row, and the scalar lowering keeps it there with
/// its arms lowered. The MLIR template prints no selected region yet, so the
/// model is refused by the name of that operation, not printed without its
/// branch. (The body holds no assigned state.) Printing the region turns this
/// into a printed row.
#[test]
fn an_in_row_function_conditional_is_refused_by_name() {
    // The relation is inside the function body, so it generates no event.
    const CLIPPED: &str = r#"
function clip
  input Real u;
  output Real y;
algorithm
  y := u;
  if u > 1 then
    y := 1;
  end if;
end clip;
model Clipped
  Real x(start = 2, fixed = true);
equation
  der(x) = -clip(x);
end Clipped;
"#;
    let compiled = Compiler::new()
        .model("Clipped")
        .compile_str(CLIPPED, "MlirClipped.mo")
        .unwrap_or_else(|error| panic!("Clipped compiles: {error:?}"));
    let error = rumoca::render_target_files(&compiled, "Clipped", "mlir", None)
        .expect_err("the MLIR template does not yet print a selected region");
    let message = format!("{error:#}");
    assert!(
        message.contains("unsupported-feature:mlir.op.FunctionConditional"),
        "{message}"
    );
}

/// A function is expanded for the values of its Integer arguments. One that
/// the model sets at run time (here an input) cannot be expanded, and the
/// refusal says which argument, at the equation that makes the call.
#[test]
fn a_run_time_integer_argument_is_refused_by_name() {
    const PICKED: &str = r#"
function pick
  input Real v[3];
  input Integer i;
  output Real y;
algorithm
  y := v[i];
end pick;
model Picked
  input Integer which = 1;
  Real x(start = 1, fixed = true);
equation
  der(x) = -pick({x, 2 * x, 3 * x}, which);
end Picked;
"#;
    let compiled = Compiler::new()
        .model("Picked")
        .compile_str(PICKED, "MlirPicked.mo")
        .unwrap_or_else(|error| panic!("Picked compiles: {error:?}"));
    let error = rumoca::render_target_files(&compiled, "Picked", "mlir", None)
        .expect_err("a function cannot be expanded for an Integer known only at run time");
    let message = format!("{error:#}");
    assert!(
        message.contains("unsupported-feature:scalar.derivative_rhs")
            && message.contains("Integer argument 2 of a function call is not a constant"),
        "{message}"
    );
    // The refusal is located at the equation that makes the call.
    let located = error
        .chain()
        .find_map(
            |cause| match cause.downcast_ref::<rumoca::CompilerError>() {
                Some(rumoca::CompilerError::TemplateError(
                    rumoca_phase_codegen::CodegenError::SolveScalarizationFailed { span, .. },
                )) => *span,
                _ => None,
            },
        )
        .expect("the refusal carries a source span");
    let source = &PICKED[located.start.0..located.end.0];
    assert!(
        source.contains("pick({x, 2 * x, 3 * x}, which)"),
        "{source}"
    );
}
