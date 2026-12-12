//! The MLIR text of a Solve problem: the one render path every compile uses.

use crate::error::MlirError;
use rumoca_ir_solve::{SolveArtifacts, SolveProblem, SolvePureCallTable};
use rumoca_phase_codegen::{SolveTemplateRenderer, templates};

/// Render the built-in MLIR template for `solve`.
///
/// The template prints scalar operations only, so its rows reach it through
/// the shared scalar lowering, which inlines each `PureCall` from
/// `pure_calls`. Without the model's table, a row holding a call is refused
/// by name (`unsupported-feature:mlir.unlowerable-row`).
pub(crate) fn render_mlir_text(
    solve: &SolveProblem,
    artifacts: &SolveArtifacts,
    pure_calls: Option<&SolvePureCallTable>,
    model_name: &str,
) -> Result<String, MlirError> {
    let template = mlir_template()?;
    let renderer = match pure_calls {
        Some(pure_calls) => SolveTemplateRenderer::new_owned_with_calls(
            solve.clone(),
            artifacts.clone(),
            pure_calls.clone(),
            model_name,
        ),
        None => SolveTemplateRenderer::new(solve, artifacts, model_name),
    };
    renderer
        .and_then(|renderer| renderer.render(template))
        .map_err(|e| MlirError::Template(e.to_string()))
}

fn mlir_template() -> Result<&'static str, MlirError> {
    templates::builtin_target("mlir")
        .and_then(|target| target.template_source("mlir.mlir.jinja"))
        .ok_or(MlirError::MissingBuiltinTemplate {
            target: "mlir",
            template: "mlir.mlir.jinja",
        })
}
