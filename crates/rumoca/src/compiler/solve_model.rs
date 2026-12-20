//! The renderer over the complete lowered model (`solve_model`).

use std::sync::Arc;

use rumoca_compile::codegen::SolveTemplateRenderer;
use rumoca_compile::compile::Dae;

use crate::error::CompilerError;

/// A renderer over the complete lowered model: the same checked problem a
/// solve target renders, plus the model's start values (`solve_model`).
pub(crate) fn build_solve_model_template_renderer(
    model: Arc<rumoca_ir_solve::SolveModel>,
    prepared: Option<&Dae>,
) -> Result<SolveTemplateRenderer, CompilerError> {
    // A refresh made of exact assignments and an initialization made of
    // bindings need no projection kernel; one that retains a projection
    // stage, initialization residual rows or a state manifold is rendered with
    // the ME refresh view, from which the target compiles the shared kernel
    // per lane.
    let initial_rows = model
        .problem
        .initialization
        .residual()
        .len()
        .is_ok_and(|rows| rows > 0);
    let manifold = !model.problem.continuous.manifold_projection_plan.is_empty();
    if rumoca_phase_codegen::lane_refresh_admissible(&model.problem) && !initial_rows && !manifold {
        SolveTemplateRenderer::new_owned_model(model, prepared)
    } else {
        SolveTemplateRenderer::new_owned_model_with_me_projection(model, prepared, None)
    }
    .map_err(CompilerError::TemplateError)
}
