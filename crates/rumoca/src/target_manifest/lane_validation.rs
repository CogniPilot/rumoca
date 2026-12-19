//! Capability gate of `cuda-ode`, which initializes its own lanes.

use anyhow::Result;
use rumoca_compile::codegen::targets::{
    TargetCapabilities, TargetManifest, TargetTemplateIr,
    validate_solve_target_capabilities_with_calls,
};

use crate::{CompilationResult, CompilerError};

/// Only CUDA applies the lane capability override.
pub(super) fn initializes_lanes(manifest: &TargetManifest) -> bool {
    manifest.ir == TargetTemplateIr::Solve && manifest.name.as_deref() == Some("cuda-ode")
}

/// `cuda-ode` renders the per-scalar refresh owners of the scalar simulation
/// profile. Validate the model the shared renderer receives.
pub(super) fn validate(
    result: &CompilationResult,
    model: &rumoca_ir_solve::SolveModel,
    manifest: &TargetManifest,
    capabilities: &TargetCapabilities,
) -> Result<()> {
    // The lane kernels run a staged refresh made of exact-assignment stages
    // themselves (`solve_blocks.lanes.refresh`) and one that retains
    // projection stages with the shared ME projection kernel, built per lane
    // (SPEC_0044 ME-PROJ-001), so neither needs residual export. That kernel
    // also projects the lane's states onto a retained state manifold.
    let problem = &model.problem;
    // A lane kernel prints each function body itself, so a function holding
    // an operation its printer has no form for is refused at its own source
    // before anything is printed.
    if let Some((name, span)) =
        rumoca_phase_codegen::first_unprintable_cuda_operation(&model.pure_calls)
    {
        let message = format!(
            "unsupported-feature:lane.op.{name}: Target 'cuda-ode' cannot execute this call: the function's \
             body holds a {name} operation, which only the typed evaluator carries out"
        );
        return Err(CompilerError::SourceDiagnosticsError {
            summary: "Target 'cuda-ode' refused the model before any output".to_string(),
            diagnostics: vec![rumoca_core::Diagnostic::error(
                // The code every lane refusal carries (`CodegenError::DaePreparationFailed`).
                "EC006",
                message,
                rumoca_core::PrimaryLabel::new(span).with_message("this call"),
            )],
            source_map: Box::new(result.resolved.inner().source_map.clone()),
        }
        .into());
    }
    // A device-arithmetic operation runs only under the arithmetic the target
    // selects for it (SPEC_0057); the lane printer has a form for each.
    let device = manifest.specialization.as_ref().map_or(
        rumoca_ir_solve::SolveDeviceArithmetic::Portable,
        |profile| profile.device_arithmetic(),
    );
    if let Some(span) = model.pure_calls.first_unadmitted_ptx_arithmetic(device) {
        return Err(CompilerError::SourceDiagnosticsError {
            summary: "Target 'cuda-ode' refused the model before any output".to_string(),
            diagnostics: vec![rumoca_core::Diagnostic::error(
                "EC006",
                "unsupported-feature:ptx-arithmetic: select Binary32 calls and nvptx-f32 device arithmetic"
                    .to_string(),
                rumoca_core::PrimaryLabel::new(span).with_message("this operation"),
            )],
            source_map: Box::new(result.resolved.inner().source_map.clone()),
        }
        .into());
    }
    // A lane refreshes on the primary chart alone: no lane kernel switches
    // among the executable alternate charts of a reduced chart set (SPEC_0040
    // STRUCT-T07), so such a model is refused rather than integrated on one.
    if problem
        .continuous
        .reduced_chart_set
        .charts
        .iter()
        .any(|chart| chart.plan.is_some())
    {
        anyhow::bail!(
            "unsupported-feature:reduced_charts: a lane cannot switch among the alternate charts of a reduced chart set"
        );
    }
    let mut capabilities = capabilities.clone();
    if capabilities.exact_algebraic_assignments == Some(true)
        && (rumoca_phase_codegen::lane_refresh_admissible(problem)
            || rumoca_phase_codegen::me_refresh_admissible_with_state_manifold(problem))
    {
        capabilities.residual_equations = Some(true);
    }
    validate_solve_target_capabilities_with_calls(
        problem,
        Some(&model.pure_calls),
        manifest,
        &capabilities,
    )?;
    Ok(())
}
