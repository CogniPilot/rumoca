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
    initializes_cuda_lanes: bool,
    target: Option<&rumoca_ir_solve::SolveTargetProfile>,
    cuda_packed_calls: bool,
    cuda_maps: Option<&rumoca_phase_codegen::CudaMapLaunch>,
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
    let default_profile = rumoca_ir_solve::SolveTargetProfile::current_dense_host();
    let maps = cuda_maps
        .filter(|launch| launch.min_points != 0)
        .map(|launch| (target.unwrap_or(&default_profile), launch));
    let packed = target.filter(|_| cuda_packed_calls);
    let renderer = if !rumoca_phase_codegen::lane_refresh_admissible(&model.problem)
        || initial_rows
        || manifold
    {
        SolveTemplateRenderer::new_owned_model_with_projection_and_maps(
            model, prepared, None, packed, maps,
        )
    } else if initializes_cuda_lanes {
        SolveTemplateRenderer::new_owned_model_with_lane_maps(model, prepared, packed, maps)
    } else {
        SolveTemplateRenderer::new_owned_model(model, prepared)
    }
    .map_err(CompilerError::TemplateError)?;
    let integers = target
        .unwrap_or(&default_profile)
        .select()
        .integer_deployment();
    Ok(renderer.with_integer_deployment(integers))
}
